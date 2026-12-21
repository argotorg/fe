use codegen::{OptLevel, emit_module_sonatina_bytecode};
use common::InputDb;
use driver::DriverDataBase;
use ethers_core::abi::{Token, decode, encode};
use ethers_core::utils::id;
use fe_contract_harness::{ExecutionOptions, HarnessError, RuntimeInstance};
use std::path::{Path, PathBuf};
use tempfile::TempDir;
use url::Url;

fn workspace_ingots_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(|p| p.parent())
        .expect("workspace root")
        .join("ingots")
}

fn pathdiff_from(base: &Path, target: &Path) -> String {
    let base_comps: Vec<_> = base.components().collect();
    let target_comps: Vec<_> = target.components().collect();
    let mut common = 0;
    while common < base_comps.len()
        && common < target_comps.len()
        && base_comps[common] == target_comps[common]
    {
        common += 1;
    }
    let mut out = PathBuf::new();
    for _ in common..base_comps.len() {
        out.push("..");
    }
    for comp in &target_comps[common..] {
        out.push(comp.as_os_str());
    }
    out.to_string_lossy().into_owned()
}

fn compile_actor_contracts() -> (RuntimeInstance, RuntimeInstance) {
    let tmp = TempDir::new().expect("create temp ingot dir");
    let tmp_dir = tmp.path();
    std::fs::create_dir_all(tmp_dir.join("src")).expect("create temp src dir");

    let actor_path = workspace_ingots_dir().join("actor");
    let rel_actor = pathdiff_from(tmp_dir, &actor_path);
    let fe_toml = format!(
        "[ingot]\nname = \"actor_sol_entry_test\"\nversion = \"0.1.0\"\n\n[dependencies]\nactor = {{ path = \"{rel_actor}\" }}\n"
    );
    std::fs::write(tmp_dir.join("fe.toml"), fe_toml).expect("write fe.toml");

    let source = r#"use actor::{Fallback, Inert, Outcome, ProtocolItems, SolEntry, SolEntryItems, respond}
use core::abi::{ByteInput, encode_return_alloc}
use core::actor::Handles
use std::abi::{Sol, sol}
use std::evm::{CallData, RawOps}

pub msg TokenMsg {
    #[selector = sol("transfer(uint256,uint256)")]
    Transfer { to: u256, amount: u256 } -> bool,
    #[selector = sol("balanceOf(uint256)")]
    BalanceOf { account: u256 } -> u256,
}

pub enum TokenCalls {
    Transfer(TokenMsg::Transfer),
    BalanceOf(TokenMsg::BalanceOf),
}

pub struct TokenStore {
    pub bal_0: u256,
    pub bal_1: u256,
    pub fallback_hits: u256,
}

pub struct TokenActor {}

impl Handles<TokenMsg::Transfer> for TokenActor {
    uses E = (store: mut TokenStore)

    fn handle(mut self, _ m: own TokenMsg::Transfer) -> bool uses E {
        if m.to == 0 {
            store.bal_0 = store.bal_0 + m.amount
        } else {
            store.bal_1 = store.bal_1 + m.amount
        }
        true
    }
}

impl Handles<TokenMsg::BalanceOf> for TokenActor {
    uses E = (store: TokenStore)

    fn handle(mut self, _ m: own TokenMsg::BalanceOf) -> u256 uses E {
        if m.account == 0 {
            store.bal_0
        } else {
            store.bal_1
        }
    }
}

pub struct TokenFallback {}

impl Fallback<TokenActor> for TokenFallback {
    uses E = (store: mut TokenStore)

    fn fallback<I: ByteInput + Copy>(
        mut self,
        _ target: mut TokenActor,
        _ input: I,
    ) -> Outcome uses E {
        let _ = target
        let _ = input
        store.fallback_hits = store.fallback_hits + 1
        Outcome::Replied(encode_return_alloc<Sol, u256>(store.fallback_hits))
    }
}

pub mod token_proto with (ProtocolItems<TokenCalls>)
impl SolEntry<TokenActor, TokenFallback> for TokenCalls with (SolEntryItems)
impl SolEntry<TokenActor, Inert> for TokenCalls with (SolEntryItems)

pub contract ActorToken {
    mut store: TokenStore,

    recv {
        _ uses (mut store, ops: RawOps) {
            var target = TokenActor {}
            var fb = TokenFallback {}
            let outcome = with (TokenStore = store) {
                <TokenCalls as SolEntry<TokenActor, TokenFallback>>::enter(
                    mut target,
                    mut fb,
                    CallData::new(),
                )
            }
            respond(outcome)
        }
    }
}

pub contract ActorTokenInert {
    mut store: TokenStore,

    recv {
        _ uses (mut store, ops: RawOps) {
            var target = TokenActor {}
            var fb = Inert {}
            let outcome = with (TokenStore = store) {
                <TokenCalls as SolEntry<TokenActor, Inert>>::enter(
                    mut target,
                    mut fb,
                    CallData::new(),
                )
            }
            respond(outcome)
        }
    }
}
"#;
    std::fs::write(tmp_dir.join("src/lib.fe"), source).expect("write src/lib.fe");

    let mut db = DriverDataBase::default();
    let url = Url::from_directory_path(tmp_dir).expect("ingot url");
    assert!(!driver::init_ingot(&mut db, &url), "init_ingot failed");
    let ingot = db.workspace().containing_ingot(&db, url).expect("ingot");
    let diags = db.run_on_ingot(ingot);
    assert!(
        diags.is_empty(),
        "compile errors:\n{}",
        diags.format_diags(&db)
    );
    let root_file = ingot.root_file(&db).expect("root file");
    let top_mod = db.top_mod(root_file);
    let bytecodes = emit_module_sonatina_bytecode(&db, top_mod, OptLevel::default(), None)
        .expect("emit Sonatina bytecode");
    let token_hex = hex::encode(&bytecodes.get("ActorToken").expect("ActorToken").deploy);
    let inert_hex = hex::encode(
        &bytecodes
            .get("ActorTokenInert")
            .expect("ActorTokenInert")
            .deploy,
    );

    (
        RuntimeInstance::deploy(&token_hex).expect("deploy ActorToken"),
        RuntimeInstance::deploy(&inert_hex).expect("deploy ActorTokenInert"),
    )
}

#[test]
fn actor_sol_entry_deployed_contract() {
    let (mut instance, mut inert_instance) = compile_actor_contracts();
    let opts = ExecutionOptions::default();

    // 1. transfer(1, 500) -> true
    let mut transfer_call = id("transfer(uint256,uint256)").to_vec();
    transfer_call.extend(encode(&[
        Token::Uint(1u64.into()),
        Token::Uint(500u64.into()),
    ]));
    let res = instance
        .call_raw(&transfer_call, opts)
        .expect("transfer call");
    let decoded = decode(&[ethers_core::abi::ParamType::Bool], &res.return_data).unwrap();
    assert_eq!(decoded, vec![Token::Bool(true)]);

    // 2. balanceOf(1) -> 500 (shared storage key with transfer)
    let mut bal_call = id("balanceOf(uint256)").to_vec();
    bal_call.extend(encode(&[Token::Uint(1u64.into())]));
    let res = instance.call_raw(&bal_call, opts).expect("balanceOf call");
    let decoded = decode(&[ethers_core::abi::ParamType::Uint(256)], &res.return_data).unwrap();
    assert_eq!(decoded, vec![Token::Uint(500u64.into())]);

    // 3. balanceOf(1) with trailing bytes -> still returns 500 (Sol framing allows trailing bytes)
    let mut bal_trailing = bal_call.clone();
    bal_trailing.extend([0xff; 32]);
    let res = instance
        .call_raw(&bal_trailing, opts)
        .expect("balanceOf with trailing bytes");
    let decoded = decode(&[ethers_core::abi::ParamType::Uint(256)], &res.return_data).unwrap();
    assert_eq!(decoded, vec![Token::Uint(500u64.into())]);

    // 4. truncated/malformed calldata for a known selector reverts without invoking TokenFallback
    let truncated_transfer = id("transfer(uint256,uint256)").to_vec();
    assert!(
        matches!(
            instance.call_raw(&truncated_transfer, opts),
            Err(HarnessError::Revert(_))
        ),
        "truncated transfer payload must revert"
    );

    // 5. unknown selector -> hits TokenFallback, returns 1 (proving step 4 did not hit fallback)
    let res = instance
        .call_raw(&[0xde, 0xad, 0xbe, 0xef], opts)
        .expect("unknown selector fallback");
    let decoded = decode(&[ethers_core::abi::ParamType::Uint(256)], &res.return_data).unwrap();
    assert_eq!(decoded, vec![Token::Uint(1u64.into())]);

    // 6. short calldata (< 4 bytes) -> hits TokenFallback, returns 2
    let res = instance
        .call_raw(&[0xaa], opts)
        .expect("short calldata fallback");
    let decoded = decode(&[ethers_core::abi::ParamType::Uint(256)], &res.return_data).unwrap();
    assert_eq!(decoded, vec![Token::Uint(2u64.into())]);

    // 7. 0-byte calldata on Inert fallback reverts cleanly
    assert!(
        matches!(
            inert_instance.call_raw(&[], opts),
            Err(HarnessError::Revert(_))
        ),
        "0-byte calldata with Inert fallback must revert"
    );
}
