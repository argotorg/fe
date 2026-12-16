use ethers_core::abi::{Token, encode};
use ethers_core::utils::id;
use fe_contract_harness::{ExecutionOptions, FeContractHarness, HarnessError};

const SOURCE: &str = r#"
use std::abi::{Bytes, sol}

msg Probe {
    #[selector = sol("read(bytes)")]
    Read { data: Bytes } -> u256,
    #[selector = sol("skip(bool,bytes,bytes)")]
    Skip { flag: bool, data: Bytes, tail: Bytes } -> u256,
    #[selector = sol("sink(bytes)")]
    Sink { data: Bytes },
}

pub contract Reader {
    recv Probe {
        Read { ref data } -> u256 {
            if data.is_empty() { 0 } else { data.word_at(0) }
        }
        Skip { ref data, .. } -> u256 { data.len() as u256 }
        #[payable]
        Sink { ref data } { assert!(data.len() == 1) }
    }
}
"#;

#[test]
fn borrowed_bytes_read_only_their_payload() {
    let mut instance = FeContractHarness::compile("Reader", SOURCE)
        .unwrap()
        .deploy_with_init()
        .unwrap();
    let options = ExecutionOptions::default();
    let call = |offset: u8, length: u32, bytes: &[u8]| {
        let mut input = id("read(bytes)").to_vec();
        input.extend(encode(&[Token::Uint(offset.into())]));
        input.resize(4 + usize::from(offset), 0);
        input.extend(encode(&[Token::Uint(length.into())]));
        input.extend(bytes);
        input
    };

    for offset in [32, 33, 96] {
        for len in [0, 1, 31, 32, 33] {
            let bytes = vec![0x42; len];
            let mut input = call(offset, len as u32, &bytes);
            let mut expected = [0; 32];
            expected[..len.min(32)].fill(0x42);
            for _ in 0..2 {
                let result = instance.call_raw(&input, options).unwrap();
                assert_eq!(result.return_data, expected);
                input.extend([0xff; 32]);
            }
        }
    }

    // Trace the runtime, excluding transaction calldata gas. Reading the
    // first word costs the same regardless of the rest of the payload.
    let cost = |len| {
        instance
            .call_raw_gas_profile(&call(32, len, &vec![1; len as usize]), options)
            .total_step_gas
    };
    assert_eq!(cost(32), cost(8192));

    let empty = call(32, 0, &[]);
    let mut bad_offset = empty.clone();
    bad_offset[4..36].fill(0xff);
    let mut bad_len = empty.clone();
    bad_len[36..].fill(0xff);
    for input in [
        &empty[..35],
        &empty[..67],
        &bad_offset,
        &bad_len,
        &call(33, 2, &[1]),
    ] {
        assert!(matches!(
            instance.call_raw(input, options),
            Err(HarnessError::Revert(_))
        ));
    }
}

#[test]
fn mixed_receivers_validate_ignored_fields_and_unit_arms() {
    let mut instance = FeContractHarness::compile("Reader", SOURCE)
        .unwrap()
        .deploy_with_init()
        .unwrap();
    let options = ExecutionOptions::default();
    let mut input = id("skip(bool,bytes,bytes)").to_vec();
    input.extend(encode(&[
        Token::Bool(true),
        Token::Bytes(vec![7; 4]),
        Token::Bytes(vec![9; 32]),
    ]));
    assert_eq!(
        instance.call_raw(&input, options).unwrap().return_data[31],
        4
    );
    input[35] = 2;
    assert!(matches!(
        instance.call_raw(&input, options),
        Err(HarnessError::Revert(_))
    ));
    input[35] = 1;
    input.pop();
    assert!(matches!(
        instance.call_raw(&input, options),
        Err(HarnessError::Revert(_))
    ));

    let mut sink = id("sink(bytes)").to_vec();
    sink.extend(encode(&[Token::Bytes(vec![1])]));
    assert!(
        instance
            .call_raw(&sink, options)
            .unwrap()
            .return_data
            .is_empty()
    );
}

#[test]
fn custom_view_checks_static_head_before_the_handler() {
    let source = include_str!("../../fe/tests/fixtures/fe_test/abi_recv_view.fe");
    let mut instance = FeContractHarness::compile("Custom", source)
        .unwrap()
        .deploy_with_init()
        .unwrap();
    let options = ExecutionOptions::default();
    let mut input = vec![0x12, 0x34, 0x56, 0x78];
    input.extend(encode(&[
        Token::Bool(true),
        Token::Uint(7.into()),
        Token::Bool(false),
        Token::Bytes(vec![0; 3]),
    ]));
    assert_eq!(
        instance.call_raw(&input, options).unwrap().return_data[31],
        10
    );

    // The empty marker view must resume after the handler returns.
    input[99] = 1;
    assert!(matches!(
        instance.call_raw(&input, options),
        Err(HarnessError::Revert(data)) if !data.0.is_empty()
    ));

    input[99] = 0;
    input[35] = 2;
    assert!(matches!(
        instance.call_raw(&input, options),
        Err(HarnessError::Revert(data)) if data.0.is_empty()
    ));
}

fn assert_rejecting_projection(body: &str) {
    let source = r#"
use core::abi::{Abi, DecodeView}
use std::abi::Sol
use std::evm::CallData

#[abi]
pub struct Flag { pub value: bool }

#[view]
pub struct Checked {}

impl DecodeView<Sol, CallData> for Flag {
    type View = Checked

    fn decode_view_from_prechecked_head(
        _ input: CallData, _ pos: u256, _ input_len: u256,
    ) -> ref Checked {
        BODY
    }
}

msg Checks {
    #[selector = 0x12345678]
    Read { flag: Flag } -> u256,
}

pub contract Reader {
    recv Checks {
        Read { ref flag } -> u256 { 42 }
    }
}
"#
    .replace("BODY", body);
    let mut instance = FeContractHarness::compile("Reader", &source)
        .unwrap()
        .deploy_with_init()
        .unwrap();
    let mut input = vec![0x12, 0x34, 0x56, 0x78];
    input.extend(encode(&[Token::Bool(true)]));
    assert!(matches!(
        instance.call_raw(&input, ExecutionOptions::default()),
        Err(HarnessError::Revert(data)) if data.0.is_empty()
    ));
}

#[test]
fn projection_always_rejects_before_the_handler() {
    assert_rejecting_projection("Sol::decode_error()");
}

#[test]
fn projection_always_rejects_during_cleanup() {
    assert_rejecting_projection(
        r#"
        let checked = Checked {}
        yield ref checked
        Sol::decode_error()
        "#,
    );
}
