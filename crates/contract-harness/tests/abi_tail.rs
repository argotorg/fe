use ethers_core::abi::{Token, encode};
use ethers_core::utils::id;
use fe_contract_harness::{ExecutionOptions, FeContractHarness, HarnessError, RuntimeInstance};

const SOURCE: &str = r#"
use std::abi::{sol, Bytes}

msg Probe {
    #[selector = sol("echo(bytes)")]
    Echo { data: Bytes } -> Bytes,
    #[selector = sol("text(string)")]
    EchoText { data: Text } -> Text,
}

pub contract Tail {
    recv Probe {
        Echo { data } -> Bytes { data }
        EchoText { data } -> Text { data }
    }
}
"#;

fn deploy() -> RuntimeInstance {
    FeContractHarness::compile("Tail", SOURCE)
        .unwrap()
        .deploy_with_init()
        .unwrap()
}

fn check_tails(instance: &mut RuntimeInstance, signature: &str) {
    let options = ExecutionOptions::default();
    let selector = id(signature);
    let call = |offset: u8, length: u8, bytes: &[u8]| {
        let mut input = selector.to_vec();
        input.extend(encode(&[Token::Uint(offset.into())]));
        input.resize(4 + usize::from(offset), 0);
        input.extend(encode(&[Token::Uint(length.into())]));
        input.extend(bytes);
        input
    };
    // Gaps, unaligned tails, absent padding and extra bytes are all accepted.
    for offset in [32, 33, 64] {
        for n in [0, 1, 31, 32, 33] {
            let bytes = vec![0x52; n as usize];
            let mut input = call(offset, n, &bytes);
            let expected = encode(&[Token::Bytes(bytes)]);
            for _ in 0..2 {
                let result = instance.call_raw(&input, options).unwrap();
                assert_eq!(result.return_data, expected);
                input.extend([0xff; 32]);
            }
        }
    }

    let mut bad = call(32, 0, &[]);
    bad[4..36].fill(0xff);
    let mut huge_len = call(32, 0, &[]);
    huge_len[36..].fill(0xff);
    let empty = call(32, 0, &[]);
    for input in [
        &empty[..35],
        &empty[..36],
        &empty[..67],
        &bad,
        &huge_len,
        &call(32, 2, &[1]),
        &call(64, 1, &[]),
    ] {
        assert!(
            matches!(
                instance.call_raw(input, options),
                Err(HarnessError::Revert(data)) if data.0.is_empty()
            ),
            "{input:x?}"
        );
    }
}

#[test]
fn dynamic_tail_bounds() {
    let mut instance = deploy();
    check_tails(&mut instance, "echo(bytes)");
    check_tails(&mut instance, "text(string)");
}
