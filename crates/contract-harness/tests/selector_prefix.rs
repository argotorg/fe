use fe_contract_harness::{ExecutionOptions, FeContractHarness, HarnessError};

const SOURCE: &str = r#"
msg Select {
    #[selector = 0x11223344]
    Full -> u256,
    #[selector = 0x11223300]
    Padded -> u256,
    #[selector = 0x00000000]
    Zero -> u256,
}

pub contract OnlyFull {
    recv {
        Select::Full {} -> u256 { 1 }
        _ {}
    }
}

pub contract Mixed {
    recv {
        Select::Full {} -> u256 { 1 }
        Select::Padded {} -> u256 { 2 }
        Select::Zero {} -> u256 { 3 }
        _ {}
    }
}

pub contract NoDefault {
    recv {
        Select::Full {} -> u256 { 1 }
    }
}
"#;

#[test]
fn short_selector_prefixes_take_the_default() {
    let options = ExecutionOptions::default();
    for contract in ["OnlyFull", "Mixed", "NoDefault"] {
        let mut instance = FeContractHarness::compile(contract, SOURCE)
            .unwrap()
            .deploy_with_init()
            .unwrap();
        let full = [0x11, 0x22, 0x33, 0x44];
        for len in 0..4 {
            let result = instance.call_raw(&full[..len], options);
            if contract == "NoDefault" {
                assert!(matches!(result, Err(HarnessError::Revert(data)) if data.0.is_empty()));
            } else {
                assert!(result.unwrap().return_data.is_empty());
            }
        }
        assert_eq!(
            instance.call_raw(&full, options).unwrap().return_data[31],
            1
        );
        if contract == "Mixed" {
            for len in 0..4 {
                let result = instance.call_raw(&[0; 4][..len], options).unwrap();
                assert!(result.return_data.is_empty());
            }
            assert_eq!(
                instance.call_raw(&[0; 4], options).unwrap().return_data[31],
                3
            );
            let padded = [0x11, 0x22, 0x33, 0];
            assert_eq!(
                instance.call_raw(&padded, options).unwrap().return_data[31],
                2
            );
        }
    }
}
