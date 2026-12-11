use ethers_core::{
    abi::{Address as AbiAddress, Token, encode},
    types::U256 as AbiU256,
    utils::keccak256,
};
use fe_contract_harness::{
    ExecutionOptions, FeContractHarness, HarnessError, RevertData, RuntimeInstance, bytes_to_u256,
};
use revm::primitives::{Address, U256};

const SCALAR_INIT_SOURCE: &str = r#"
use std::abi::sol

msg ScalarMsg {
    #[selector = sol("get()")]
    Get -> u256,
}

pub contract ScalarInit {
    mut value: u256,

    init(initial: u256) uses (mut value) {
        value = initial
    }

    recv ScalarMsg {
        Get -> u256 uses (value) {
            value
        }
    }
}
"#;

const MULTI_STATIC_INIT_SOURCE: &str = r#"
use std::abi::sol
use std::evm::Address

msg MultiMsg {
    #[selector = sol("getA()")]
    GetA -> u256,
    #[selector = sol("getOwner()")]
    GetOwner -> Address,
    #[selector = sol("getFlag()")]
    GetFlag -> bool,
    #[selector = sol("getSmall()")]
    GetSmall -> u8,
}

pub contract MultiStaticInit {
    mut a: u256,
    mut owner: Address,
    mut flag: bool,
    mut small: u8,

    init(init_a: u256, init_owner: Address, init_flag: bool, init_small: u8)
        uses (mut a, mut owner, mut flag, mut small)
    {
        a = init_a
        owner = init_owner
        flag = init_flag
        small = init_small
    }

    recv MultiMsg {
        GetA -> u256 uses (a) { a }
        GetOwner -> Address uses (owner) { owner }
        GetFlag -> bool uses (flag) { flag }
        GetSmall -> u8 uses (small) { small }
    }
}
"#;

const DYNAMIC_INIT_SOURCE: &str = r#"
use std::abi::{sol, Bytes, DynString}
use std::evm::keccak256

msg DynamicMsg {
    #[selector = sol("dataHash()")]
    DataHash -> u256,
    #[selector = sol("dataLen()")]
    DataLen -> u256,
    #[selector = sol("labelHash()")]
    LabelHash -> u256,
    #[selector = sol("labelLen()")]
    LabelLen -> u256,
    #[selector = sol("count()")]
    Count -> u64,
}

pub contract DynamicInit {
    mut data_hash: u256,
    mut data_len: u256,
    mut label_hash: u256,
    mut label_len: u256,
    mut count: u64,

    init(init_data: Bytes, init_label: DynString, init_count: u64)
        uses (mut data_hash, mut data_len, mut label_hash, mut label_len, mut count)
    {
        data_hash = keccak256(init_data.span())
        data_len = init_data.len() as u256
        label_hash = keccak256(init_label.span())
        label_len = init_label.len() as u256
        count = init_count
    }

    recv DynamicMsg {
        DataHash -> u256 uses (data_hash) { data_hash }
        DataLen -> u256 uses (data_len) { data_len }
        LabelHash -> u256 uses (label_hash) { label_hash }
        LabelLen -> u256 uses (label_len) { label_len }
        Count -> u64 uses (count) { count }
    }
}
"#;

fn assert_empty_revert<T>(label: &str, result: Result<T, HarnessError>) {
    match result {
        Err(HarnessError::Revert(RevertData(data))) => {
            assert!(
                data.is_empty(),
                "{label}: expected empty revert, got 0x{}",
                hex::encode(data)
            );
        }
        Err(err) => panic!("{label}: expected empty revert, got {err:?}"),
        Ok(_) => panic!("{label}: expected empty revert, got deployment success"),
    }
}

#[test]
fn constructor_decodes_scalar_arg_from_code() {
    let harness = FeContractHarness::compile("ScalarInit", SCALAR_INIT_SOURCE)
        .expect("ScalarInit should compile");
    let expected = U256::from(0xdead_beef_cafe_babe_u64);
    let mut instance = harness
        .deploy_with_init_args(&[Token::Uint(AbiU256::from(0xdead_beef_cafe_babe_u64))])
        .expect("ScalarInit should deploy");
    let res = instance
        .call_function("get()", &[], ExecutionOptions::default())
        .expect("get() should succeed");
    assert_eq!(bytes_to_u256(&res.return_data).unwrap(), expected);
}

#[test]
fn constructor_decodes_multiple_static_args_from_code() {
    let harness = FeContractHarness::compile("MultiStaticInit", MULTI_STATIC_INIT_SOURCE)
        .expect("MultiStaticInit should compile");
    let owner_bytes = [0x42u8; 20];
    let mut instance = harness
        .deploy_with_init_args(&[
            Token::Uint(AbiU256::from(123_456_789_u64)),
            Token::Address(AbiAddress::from(owner_bytes)),
            Token::Bool(true),
            Token::Uint(AbiU256::from(0xab_u64)),
        ])
        .expect("MultiStaticInit should deploy");

    let a = instance
        .call_function("getA()", &[], ExecutionOptions::default())
        .expect("getA() should succeed");
    assert_eq!(bytes_to_u256(&a.return_data).unwrap(), U256::from(123_456_789_u64));

    let owner = instance
        .call_function("getOwner()", &[], ExecutionOptions::default())
        .expect("getOwner() should succeed");
    assert_eq!(Address::from_slice(&owner.return_data[12..]), Address::from(owner_bytes));

    let flag = instance
        .call_function("getFlag()", &[], ExecutionOptions::default())
        .expect("getFlag() should succeed");
    assert_eq!(bytes_to_u256(&flag.return_data).unwrap(), U256::from(1u64));

    let small = instance
        .call_function("getSmall()", &[], ExecutionOptions::default())
        .expect("getSmall() should succeed");
    assert_eq!(bytes_to_u256(&small.return_data).unwrap(), U256::from(0xab_u64));
}

#[test]
fn constructor_decodes_dynamic_bytes_and_string_args_from_code() {
    let harness = FeContractHarness::compile("DynamicInit", DYNAMIC_INIT_SOURCE)
        .expect("DynamicInit should compile");
    // Exercise >32-byte payloads so CodeArgs::copy_to_memory / copy_to_memory_unchecked
    // and multi-word code loads are both covered.
    let payload: Vec<u8> = (0u8..45).map(|i| i.wrapping_mul(7).wrapping_add(3)).collect();
    let label = "constructor-code-args-long-label-0123456789".to_string();
    let count = 99u64;

    let mut instance = harness
        .deploy_with_init_args(&[
            Token::Bytes(payload.clone()),
            Token::String(label.clone()),
            Token::Uint(AbiU256::from(count)),
        ])
        .expect("DynamicInit should deploy");

    let hash_res = instance
        .call_function("dataHash()", &[], ExecutionOptions::default())
        .expect("dataHash() should succeed");
    assert_eq!(hash_res.return_data, keccak256(&payload));

    let len_res = instance
        .call_function("dataLen()", &[], ExecutionOptions::default())
        .expect("dataLen() should succeed");
    assert_eq!(bytes_to_u256(&len_res.return_data).unwrap(), U256::from(payload.len()));

    let label_hash_res = instance
        .call_function("labelHash()", &[], ExecutionOptions::default())
        .expect("labelHash() should succeed");
    assert_eq!(label_hash_res.return_data, keccak256(label.as_bytes()));

    let label_len_res = instance
        .call_function("labelLen()", &[], ExecutionOptions::default())
        .expect("labelLen() should succeed");
    assert_eq!(bytes_to_u256(&label_len_res.return_data).unwrap(), U256::from(label.len()));

    let count_res = instance
        .call_function("count()", &[], ExecutionOptions::default())
        .expect("count() should succeed");
    assert_eq!(bytes_to_u256(&count_res.return_data).unwrap(), U256::from(count));
}

#[test]
fn constructor_reverts_when_init_tail_is_truncated() {
    let scalar = FeContractHarness::compile("ScalarInit", SCALAR_INIT_SOURCE)
        .expect("ScalarInit should compile");
    assert_empty_revert(
        "scalar empty tail",
        RuntimeInstance::deploy_with_constructor_args(scalar.init_bytecode(), &[]),
    );
    assert_empty_revert(
        "scalar 31-byte tail",
        RuntimeInstance::deploy_with_constructor_args(scalar.init_bytecode(), &[0u8; 31]),
    );

    let multi = FeContractHarness::compile("MultiStaticInit", MULTI_STATIC_INIT_SOURCE)
        .expect("MultiStaticInit should compile");
    let full_multi = encode(&[
        Token::Uint(AbiU256::from(1u64)),
        Token::Address(AbiAddress::from([0x11u8; 20])),
        Token::Bool(true),
        Token::Uint(AbiU256::from(7u64)),
    ]);
    assert_empty_revert(
        "multi static truncated by 1 byte",
        RuntimeInstance::deploy_with_constructor_args(
            multi.init_bytecode(),
            &full_multi[..full_multi.len() - 1],
        ),
    );

    let dynamic = FeContractHarness::compile("DynamicInit", DYNAMIC_INIT_SOURCE)
        .expect("DynamicInit should compile");
    let exact_word_label = "hello-code-args-0123456789abcdef";
    assert_eq!(exact_word_label.len(), 32);
    let full_dynamic = encode(&[
        Token::Bytes(vec![0xaa; 40]),
        Token::String(exact_word_label.to_string()),
        Token::Uint(AbiU256::from(5u64)),
    ]);
    // Truncated inside the head section (after the first 32 bytes).
    assert_empty_revert(
        "dynamic head truncated at 32 bytes",
        RuntimeInstance::deploy_with_constructor_args(dynamic.init_bytecode(), &full_dynamic[..32]),
    );
    // Truncated 1 byte short of the second dynamic payload's end.
    assert_empty_revert(
        "dynamic tail truncated by 1 byte",
        RuntimeInstance::deploy_with_constructor_args(
            dynamic.init_bytecode(),
            &full_dynamic[..full_dynamic.len() - 1],
        ),
    );
}
