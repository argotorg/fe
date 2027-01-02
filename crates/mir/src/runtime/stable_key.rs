use common::ingot::{Ingot, IngotKind};
use hir::{
    analysis::{
        HirAnalysisDb,
        semantic::{EffectProviderSubst, GenericSubst, ImplEnv, SemanticInstance},
        ty::{
            RootProviderScope,
            trait_def::{TraitInstId, TraitRefId},
            ty_check::{BodyOwner, EffectParamSite},
            ty_def::{BorrowKind, ClosureDef, ClosureTy, TyBase, TyData, TyId},
        },
    },
    hir_def::{
        CallableDef, Func, ItemKind, TopLevelMod, params::FuncParamMode, scope_graph::ScopeId,
    },
    semantic::{ProviderBinding, ProviderSource},
};

/// Selects how much detail an identity rendering includes.
///
/// `Sort` is the complete stable identity. `Symbol` deliberately omits detail
/// already represented by generic suffixes or disambiguation hashes and
/// filters incidental internal effect-provider constraints.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IdentityMode {
    Sort,
    Symbol,
}

pub fn semantic_instance_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    semantic: SemanticInstance<'db>,
) -> String {
    semantic_instance_identity_in_mode(db, semantic, IdentityMode::Sort)
}

pub fn semantic_instance_symbol_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    semantic: SemanticInstance<'db>,
) -> String {
    semantic_instance_identity_in_mode(db, semantic, IdentityMode::Symbol)
}

pub fn semantic_instance_identity_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    semantic: SemanticInstance<'db>,
    mode: IdentityMode,
) -> String {
    let key = semantic.key(db);
    format!(
        "{}$subst${}$effects${}$impl${}",
        body_owner_identity(db, key.owner(db)),
        generic_subst_identity(db, key.subst(db)),
        effect_provider_subst_identity(db, key.effect_providers(db), mode),
        impl_env_identity(db, key.impl_env(db), mode)
    )
}

/// A `mut?` function's bodies, one per mode, are distinct.
fn mode_identity(mode: Option<BorrowKind>) -> &'static str {
    match mode {
        None => "",
        Some(BorrowKind::Ref) => "$ref",
        Some(BorrowKind::Mut) => "$mut",
    }
}

/// The mode of `func` as a body of its name in its impl: `mut` for the `mut`
/// body of a method with one body per mode, which shares its name with the
/// `ref` body.
fn mode_body<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> Option<BorrowKind> {
    func.is_mut_body(db).then_some(BorrowKind::Mut)
}

fn body_owner_identity<'db>(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> String {
    match owner {
        BodyOwner::Func(func, mode) => {
            let owner_context = semantic_owner_context_identity(db, owner).unwrap_or_default();
            format!(
                "func${}${owner_context}{}",
                item_identity(db, func.into()),
                mode_identity(mode.or(mode_body(db, func)))
            )
        }
        BodyOwner::Const(const_) => format!("const${}", item_identity(db, const_.into())),
        BodyOwner::ModGenerate { mod_, .. } => {
            format!("mod_gen${}", item_identity(db, mod_.into()))
        }
        BodyOwner::AnonConstBody { body, expected } => format!(
            "anon_const${}${}",
            module_path_components_for_scope(db, body.scope()).join("$"),
            type_identity(db, expected)
        ),
        BodyOwner::ContractInit { contract } => {
            format!("contract_init${}", item_identity(db, contract.into()))
        }
        BodyOwner::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => format!(
            "contract_recv${}${recv_idx}${arm_idx}",
            item_identity(db, contract.into())
        ),
        BodyOwner::Closure { ty, receiver, .. } => format!(
            "closure_body${}${receiver:?}",
            type_identity(db, TyId::closure(db, ty))
        ),
    }
}

pub fn semantic_owner_context_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> Option<String> {
    let BodyOwner::Func(func, _) = owner else {
        return None;
    };
    if let Some(trait_) = func.containing_trait(db) {
        return Some(format!("trait${}", item_name_component(db, trait_.into())));
    }
    if let Some(impl_trait) = func.containing_impl_trait(db) {
        let trait_identity = impl_trait
            .trait_inst(db)
            .map(|trait_inst| trait_identity(db, trait_inst))
            .unwrap_or_else(|| {
                impl_trait
                    .hir_trait_ref(db)
                    .to_opt()
                    .map(|trait_ref| trait_ref.pretty_print(db))
                    .unwrap_or_else(|| "trait".to_string())
            });
        let impl_identity = format!("{trait_identity}${}", type_identity(db, impl_trait.ty(db)));
        return Some(format!(
            "impl_trait${}",
            stable_identity_fingerprint(&impl_identity)
        ));
    }
    func.containing_impl(db).map(|impl_| {
        format!(
            "impl${}",
            stable_identity_fingerprint(&type_identity(db, impl_.ty(db)))
        )
    })
}

/// Trace-facing variant of [`semantic_owner_context_identity`]: spells the
/// impl context out textually instead of compressing it to a 64-bit
/// fingerprint. HIR body identity on the trace wire must not rest on a hash
/// whose collision would merge two different bodies' facts.
pub fn semantic_owner_context_trace_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> Option<String> {
    let BodyOwner::Func(func, _) = owner else {
        return None;
    };
    if let Some(trait_) = func.containing_trait(db) {
        return Some(format!("trait${}", item_name_component(db, trait_.into())));
    }
    if let Some(impl_trait) = func.containing_impl_trait(db) {
        let trait_identity = impl_trait
            .trait_inst(db)
            .map(|trait_inst| trait_identity(db, trait_inst))
            .unwrap_or_else(|| {
                impl_trait
                    .hir_trait_ref(db)
                    .to_opt()
                    .map(|trait_ref| trait_ref.pretty_print(db))
                    .unwrap_or_else(|| "trait".to_string())
            });
        return Some(format!(
            "impl_trait${trait_identity}${}",
            type_identity(db, impl_trait.ty(db))
        ));
    }
    func.containing_impl(db)
        .map(|impl_| format!("impl${}", type_identity(db, impl_.ty(db))))
}

/// Generics-free identity of the HIR body itself: no substitution, effect, or
/// impl-environment components, and textual (fingerprint-free) impl context.
/// Every instantiation of the same body maps to the same identity.
pub fn body_owner_trace_identity<'db>(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> String {
    if let BodyOwner::Func(func, _) = owner {
        let owner_context = semantic_owner_context_trace_identity(db, owner).unwrap_or_default();
        format!(
            "func${}${owner_context}{}",
            item_identity(db, func.into()),
            mode_identity(mode_body(db, func))
        )
    } else {
        body_owner_identity(db, owner)
    }
}

fn generic_subst_identity<'db>(db: &'db dyn HirAnalysisDb, subst: GenericSubst<'db>) -> String {
    generic_args_identity(db, subst.generic_args(db))
}

pub fn generic_args_identity<'db>(db: &'db dyn HirAnalysisDb, args: &[TyId<'db>]) -> String {
    args.iter()
        .map(|ty| type_identity(db, *ty))
        .collect::<Vec<_>>()
        .join("$")
}

fn effect_provider_subst_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    subst: EffectProviderSubst<'db>,
    mode: IdentityMode,
) -> String {
    subst
        .providers(db)
        .iter()
        .map(|provider| provider_binding_identity(db, provider, mode))
        .collect::<Vec<_>>()
        .join("$")
}

fn provider_binding_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    binding: &ProviderBinding<'db>,
    mode: IdentityMode,
) -> String {
    let ty = match mode {
        IdentityMode::Sort => format!("$ty${}", type_identity(db, binding.provider_ty)),
        IdentityMode::Symbol => String::new(),
    };
    format!(
        "idx${}{ty}$mut${}$source${}$semantics${}",
        binding.provider_idx,
        binding.is_mut,
        provider_source_identity(db, &binding.source, mode),
        provider_semantics_identity(db, &binding.semantics, mode)
    )
}

fn provider_source_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    source: &ProviderSource<'db>,
    mode: IdentityMode,
) -> String {
    match source {
        ProviderSource::UsesParam {
            site,
            requirement_idx,
        } => format!(
            "uses_param${}${requirement_idx}",
            effect_param_site_identity(db, *site)
        ),
        ProviderSource::ContractField { field } => format!(
            "contract_field${}${}",
            item_identity(db, field.contract.into()),
            field.index
        ),
        ProviderSource::RootProvider {
            scope,
            registration,
        } => {
            let ty = match mode {
                IdentityMode::Sort => {
                    format!("$ty${}", type_identity(db, registration.provider_ty))
                }
                IdentityMode::Symbol => String::new(),
            };
            format!(
                "root_provider${}$idx${}$kind${:?}{ty}",
                root_provider_scope_identity(db, *scope),
                registration.idx,
                registration.site_kind
            )
        }
    }
}

fn provider_semantics_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    semantics: &hir::analysis::ty::ProviderSemantics<'db>,
    mode: IdentityMode,
) -> String {
    let target = semantics
        .target_ty
        .map(|ty| type_identity(db, ty))
        .unwrap_or_default();
    let ty = match mode {
        IdentityMode::Sort => format!("ty${}$", type_identity(db, semantics.provider_ty)),
        IdentityMode::Symbol => String::new(),
    };
    format!(
        "{ty}kind${:?}$space${:?}$target${target}",
        semantics.kind, semantics.address_space
    )
}

fn impl_env_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    env: ImplEnv<'db>,
    mode: IdentityMode,
) -> String {
    let assumptions = trait_list_identity(db, env.assumptions(db).list(db).iter().copied(), mode);
    let witnesses = trait_list_identity(db, env.witnesses(db).iter().copied(), mode);
    // Callees normalize at an ingot root, and every ingot's root module has
    // the same name, so the scope must name its ingot.
    let scope = env.normalization_scope(db);
    format!(
        "scope${}${}$assumptions${assumptions}$witnesses${witnesses}",
        ingot_identity_for_top_mod(db, scope.top_mod(db)),
        module_path_components_for_scope(db, scope).join("$")
    )
}

fn trait_list_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    insts: impl Iterator<Item = TraitInstId<'db>>,
    mode: IdentityMode,
) -> String {
    match mode {
        IdentityMode::Sort => insts
            .map(|inst| trait_identity(db, inst))
            .collect::<Vec<_>>()
            .join("$"),
        IdentityMode::Symbol => {
            let mut identities = insts
                .filter(|inst| !trait_inst_mentions_effect_provider_param(db, *inst))
                .map(|inst| trait_identity(db, inst))
                .collect::<Vec<_>>();
            identities.sort();
            identities.join("$")
        }
    }
}

fn trait_inst_mentions_effect_provider_param<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_inst: TraitInstId<'db>,
) -> bool {
    trait_ref_mentions_effect_provider_param(db, trait_inst.trait_ref(db))
        || trait_inst
            .assoc_type_bindings(db)
            .iter()
            .any(|(_, ty)| ty_mentions_effect_provider_param(db, *ty))
}

fn trait_ref_mentions_effect_provider_param<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_ref: TraitRefId<'db>,
) -> bool {
    trait_ref
        .args(db)
        .iter()
        .any(|ty| ty_mentions_effect_provider_param(db, *ty))
}

fn ty_mentions_effect_provider_param<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    if matches!(ty.data(db), TyData::TyApp(..)) {
        return ty_mentions_effect_provider_param(db, ty.base_ty(db))
            || ty
                .generic_args(db)
                .iter()
                .any(|arg| ty_mentions_effect_provider_param(db, *arg));
    }

    match ty.data(db) {
        TyData::TyParam(param) => param.is_effect_provider(),
        TyData::AssocTy(assoc) => trait_ref_mentions_effect_provider_param(db, assoc.trait_),
        TyData::TypeEval(_) => false,
        TyData::QualifiedTy(trait_inst) => {
            trait_inst_mentions_effect_provider_param(db, *trait_inst)
        }
        TyData::TyVar(_)
        | TyData::TyBase(_)
        | TyData::ConstTy(_)
        | TyData::Never
        | TyData::Invalid(_) => false,
        TyData::TyApp(..) => unreachable!("TyApp handled before data match"),
    }
}

fn root_provider_scope_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: RootProviderScope<'db>,
) -> String {
    match scope {
        RootProviderScope::Func(func) => format!("func${}", item_identity(db, func.into())),
        RootProviderScope::Const(const_) => format!("const${}", item_identity(db, const_.into())),
        RootProviderScope::ModGenerate(mod_) => {
            format!("mod_gen${}", item_identity(db, mod_.into()))
        }
        RootProviderScope::Contract(contract) => {
            format!("contract${}", item_identity(db, contract.into()))
        }
    }
}

fn effect_param_site_identity<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> String {
    match site {
        EffectParamSite::Func(func, mode) => format!(
            "func${}{}",
            item_identity(db, func.into()),
            mode_identity(mode.or(mode_body(db, func)))
        ),
        EffectParamSite::Const(const_) => format!("const${}", item_identity(db, const_.into())),
        EffectParamSite::ModGenerate(mod_) => {
            format!("mod_gen${}", item_identity(db, mod_.into()))
        }
        EffectParamSite::Contract(contract) => {
            format!("contract${}", item_identity(db, contract.into()))
        }
        EffectParamSite::ContractInit { contract } => {
            format!("contract_init${}", item_identity(db, contract.into()))
        }
        EffectParamSite::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => format!(
            "contract_recv${}${recv_idx}${arm_idx}",
            item_identity(db, contract.into())
        ),
        EffectParamSite::Closure(def) => format!(
            "closure${}${}",
            closure_owner_identity(db, def),
            def.expr.as_u32()
        ),
    }
}

/// The owner of the body a closure is in: closures are nameless.
fn closure_owner_identity<'db>(db: &'db dyn HirAnalysisDb, def: ClosureDef<'db>) -> String {
    BodyOwner::closure_parent(db, def).map_or_else(
        || module_path_components_for_scope(db, def.body.scope()).join("$"),
        |owner| body_owner_identity(db, owner),
    )
}

pub fn type_identity<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> String {
    if matches!(ty.data(db), TyData::TyApp(..)) {
        let base = type_identity(db, ty.base_ty(db));
        let args = ty
            .generic_args(db)
            .iter()
            .map(|arg| type_identity(db, *arg))
            .collect::<Vec<_>>()
            .join("$");
        return format!("app${base}${args}");
    }

    match ty.data(db) {
        TyData::TyBase(base) => match base {
            TyBase::Prim(prim) => format!("prim${prim:?}"),
            TyBase::Shape(con) => format!("shape${con:?}"),
            TyBase::Adt(adt) => format!("adt${}", item_identity(db, adt.adt_ref(db).as_item())),
            TyBase::Contract(contract) => {
                format!("contract${}", item_identity(db, (*contract).into()))
            }
            TyBase::Func(callable) => match callable {
                CallableDef::Func(func) => format!("func${}", item_identity(db, (*func).into())),
                CallableDef::VariantCtor(variant) => format!(
                    "variant_ctor${}${}",
                    item_identity(db, variant.enum_.into()),
                    variant.name(db).unwrap_or("variant")
                ),
                CallableDef::StructCtor(struct_) => {
                    format!("struct_ctor${}", item_identity(db, (*struct_).into()))
                }
            },
            TyBase::Closure(closure) => {
                // Closures are nameless: the owner of the body defining one
                // and its position there identify it.
                let def = closure.def(db);
                let owner = closure_owner_identity(db, def);
                let leaves: Vec<_> = closure
                    .params(db)
                    .iter()
                    .flat_map(|param| param.leaves(db))
                    .collect();
                let tys = closure
                    .parent_args(db)
                    .iter()
                    .chain(closure.captures(db))
                    .copied()
                    .chain(leaves.iter().map(|&(_, ty)| ty))
                    .chain([closure.ret_ty(db)])
                    .map(|ty| type_identity(db, ty))
                    .collect::<Vec<_>>()
                    .join("$");
                let shapes: Vec<_> = closure
                    .params(db)
                    .iter()
                    .map(|param| param.pretty_print_product(db))
                    .collect();
                format!("closure${owner}${}${shapes:?}${tys}", def.expr.as_u32(),)
            }
            TyBase::TraitFamily(family) => {
                let bindings = family
                    .bindings(db)
                    .iter()
                    .map(|binding| binding.pretty_print(db))
                    .collect::<Vec<_>>()
                    .join(",");
                format!(
                    "trait_family${}${}${bindings}",
                    item_identity(db, family.trait_(db).into()),
                    family.written(db)
                )
            }
            TyBase::TypeVal(kind_id) => format!("type_val${}", kind_id.kind(db).pretty_print(db)),
        },
        TyData::TyParam(param) => {
            format!(
                "param${}${}",
                item_identity(db, param.owner.item()),
                param.idx
            )
        }
        TyData::AssocTy(assoc) => format!(
            "assoc${}${}${:?}",
            trait_ref_identity(db, assoc.trait_),
            assoc.name.data(db),
            assoc.mode
        ),
        TyData::QualifiedTy(trait_inst) => format!("qualified${}", trait_identity(db, *trait_inst)),
        TyData::ConstTy(const_ty) => {
            format!(
                "const_ty${}",
                stable_identity_fingerprint(&const_ty.pretty_print_concrete(db))
            )
        }
        TyData::TypeEval(_) => format!(
            "type_eval${}",
            stable_identity_fingerprint(ty.pretty_print(db))
        ),
        TyData::Never => "never".to_string(),
        TyData::TyVar(_) => format!("var${}", stable_identity_fingerprint(ty.pretty_print(db))),
        TyData::Invalid(cause) => {
            format!(
                "invalid${}",
                stable_identity_fingerprint(&cause.pretty_print(db))
            )
        }
        TyData::TyApp(..) => unreachable!("TyApp handled before data match"),
    }
}

fn trait_identity<'db>(db: &'db dyn HirAnalysisDb, trait_inst: TraitInstId<'db>) -> String {
    let trait_ref = trait_ref_identity(db, trait_inst.trait_ref(db));
    let assoc_types = trait_inst
        .assoc_type_bindings(db)
        .iter()
        .map(|(binding, ty)| format!("{}${}", binding.pretty_print(db), type_identity(db, *ty)))
        .collect::<Vec<_>>()
        .join("$");
    format!("{trait_ref}$assoc${assoc_types}")
}

fn trait_ref_identity<'db>(db: &'db dyn HirAnalysisDb, trait_ref: TraitRefId<'db>) -> String {
    let args = trait_ref
        .args(db)
        .iter()
        .map(|arg| type_identity(db, *arg))
        .collect::<Vec<_>>()
        .join("$");
    format!(
        "{}$args${args}",
        item_identity(db, trait_ref.def(db).into())
    )
}

pub fn item_identity<'db>(db: &'db dyn HirAnalysisDb, item: ItemKind<'db>) -> String {
    let top_mod = item.top_mod(db);
    format!(
        "{}${}${}${}",
        ingot_identity_for_top_mod(db, top_mod),
        module_path_components_for_scope(db, item.scope()).join("$"),
        item.kind_name(),
        item_name_component(db, item)
    )
}

fn item_name_component<'db>(db: &'db dyn HirAnalysisDb, item: ItemKind<'db>) -> String {
    item.name(db)
        .map(|name| name.data(db).to_string())
        .unwrap_or_else(|| item.kind_name().replace(' ', "_"))
}

pub fn module_path_components_for_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Vec<String> {
    let mut modules = Vec::new();
    let mut current = scope.parent_module(db);
    while let Some(module_scope) = current {
        match module_scope.item() {
            ItemKind::TopMod(top_mod) => modules.push(top_mod.name(db).data(db).to_string()),
            ItemKind::Mod(module) => modules.push(
                module
                    .name(db)
                    .to_opt()
                    .map(|name| name.data(db).to_string())
                    .unwrap_or_else(|| "mod".to_string()),
            ),
            _ => {}
        }
        current = module_scope.parent_module(db);
    }
    if modules.is_empty() {
        modules.push(scope.top_mod(db).name(db).data(db).to_string());
    }
    modules.reverse();
    modules
}

pub fn ingot_component_for_scope<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> String {
    let top_mod = scope.top_mod(db);
    ingot_logical_name(db, top_mod.ingot(db), top_mod)
}

fn ingot_identity_for_top_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> String {
    let ingot = top_mod.ingot(db);
    format!(
        "{:?}${}",
        ingot.kind(db),
        ingot_logical_name(db, ingot, top_mod)
    )
}

fn ingot_logical_name<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    top_mod: TopLevelMod<'db>,
) -> String {
    ingot
        .config(db)
        .clone()
        .and_then(|config| config.metadata.name.map(|name| name.to_string()))
        .unwrap_or_else(|| match ingot.kind(db) {
            IngotKind::Core => "core".to_string(),
            IngotKind::Std => "std".to_string(),
            IngotKind::StandAlone => format!("standalone${}", top_mod.name(db).data(db)),
            IngotKind::Local => format!("local${}", top_mod.name(db).data(db)),
            IngotKind::External => format!("external${}", top_mod.name(db).data(db)),
        })
}

/// The symbol name of a closure's body called with `receiver`.
pub fn closure_symbol_component<'db>(
    db: &'db dyn HirAnalysisDb,
    closure: ClosureTy<'db>,
    receiver: FuncParamMode,
) -> String {
    let kind = match receiver {
        FuncParamMode::Mut => "closure_mut",
        FuncParamMode::View | FuncParamMode::Own => "closure",
    };
    format!(
        "__{kind}_{}",
        stable_identity_fingerprint(&type_identity(db, TyId::closure(db, closure)))
    )
}

pub fn stable_identity_fingerprint(value: &str) -> String {
    let mut fingerprint = 0xcbf29ce484222325u64;
    for byte in value.bytes() {
        fingerprint ^= u64::from(byte);
        fingerprint = fingerprint.wrapping_mul(0x100000001b3);
    }
    format!("{fingerprint:016x}")
}
