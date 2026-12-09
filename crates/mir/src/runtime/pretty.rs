use hir::analysis::ty::AddressSpace;
use std::fmt::Write;

use cranelift_entity::EntityRef;
use hir::analysis::{semantic::FieldIndex, ty::ty_def::TyId};
use hir::projection::IndexSource;

use crate::{
    db::MirDb,
    instance::RuntimeInstance,
    runtime::{
        ConstScalar, Layout, LayoutId, PlaceElem, PlaceRoot, RBlockId, RExpr, RLocalId, RStmt,
        RTerminator, RValueId, RawPointeeId, RefKind, RefView, RuntimeBody, RuntimeBuiltin,
        RuntimeCarrier, RuntimeClass, RuntimeCodeRegion, RuntimeFunction, RuntimeLinkage,
        RuntimeLocalRoot, RuntimeObject, RuntimePackage, RuntimePlace, RuntimeSection,
        RuntimeSectionName, RuntimeSectionRef, ScalarClass, ScalarRepr, ScalarRole, VariantId,
    },
    verify::{RuntimeVerifyFailure, RuntimeVerifySite},
};

pub fn format_runtime_verify_failure<'db>(
    db: &'db dyn MirDb,
    body: &RuntimeBody<'db>,
    failure: &RuntimeVerifyFailure<'db>,
) -> String {
    let mut out = String::new();
    let _ = writeln!(out, "error: {:?}", failure.error);
    let _ = writeln!(out, "site: {}", format_verify_site(db, body, &failure.site));
    if let Some(local) = failure.error.local() {
        let _ = writeln!(out, "local: {}", format_local_line(db, body, local));
    }
    let _ = writeln!(out);
    out.push_str(&format_runtime_body(db, body));
    out
}

pub fn format_runtime_body<'db>(db: &'db dyn MirDb, body: &RuntimeBody<'db>) -> String {
    let mut out = String::new();
    let _ = writeln!(out, "fn {}(", format_runtime_instance(db, body.owner));
    for (idx, param) in body.signature.params.iter().enumerate() {
        let suffix = if idx + 1 == body.signature.params.len() {
            ""
        } else {
            ","
        };
        let _ = writeln!(
            out,
            "  {}: {}{}",
            format_local_id(param.local),
            format_class(db, &param.class),
            suffix
        );
    }
    let _ = writeln!(
        out,
        ") -> {} {{",
        body.signature
            .ret
            .as_ref()
            .map(|class| format_class(db, class))
            .unwrap_or_else(|| "()".to_string())
    );
    if !body.provider_bindings.is_empty() {
        let _ = writeln!(out, "  providers:");
        for (idx, binding) in body.provider_bindings.iter().enumerate() {
            let _ = writeln!(
                out,
                "    @{} => value={}, provider={}, place={}",
                idx,
                format_local_id(binding.value),
                format_class(db, &binding.provider_class),
                format_class(db, &binding.place_class)
            );
        }
    }
    if !body.locals.is_empty() {
        let _ = writeln!(out, "  locals:");
        for (idx, local) in body.locals.iter().enumerate() {
            let _ = writeln!(
                out,
                "    {}",
                format_local_decl(db, body, RLocalId::from_u32(idx as u32), local.semantic_ty)
            );
        }
    }
    for (block_idx, block) in body.blocks.iter().enumerate() {
        let block_id = RBlockId::from_u32(block_idx as u32);
        let _ = writeln!(out, "  bb{block_idx}:");
        for (stmt_idx, stmt) in block.stmts.iter().enumerate() {
            let _ = writeln!(out, "    [{}] {};", stmt_idx, format_stmt(db, stmt));
        }
        let _ = writeln!(out, "    -> {}", format_terminator(db, &block.terminator));
        if block_id.index() + 1 != body.blocks.len() {
            let _ = writeln!(out);
        }
    }
    out.push('}');
    out
}

pub fn format_runtime_body_excerpt<'db>(
    db: &'db dyn MirDb,
    body: &RuntimeBody<'db>,
    block: RBlockId,
    stmt: Option<usize>,
) -> String {
    let mut out = String::new();
    let _ = writeln!(out, "fn {} {{", format_runtime_instance(db, body.owner));
    match body.block(block) {
        Some(block_data) => {
            let center = stmt.unwrap_or(block_data.stmts.len());
            let start = center.saturating_sub(3);
            let end = if stmt.is_some() {
                (center + 4).min(block_data.stmts.len())
            } else {
                block_data.stmts.len()
            };
            let _ = writeln!(out, "  bb{}:", block.index());
            for (idx, stmt_data) in block_data.stmts.iter().enumerate().take(end).skip(start) {
                let marker = if Some(idx) == stmt { ">>" } else { "  " };
                let _ = writeln!(out, "  {marker} [{idx}] {};", format_stmt(db, stmt_data));
            }
            let term_marker = if stmt.is_none() { ">>" } else { "  " };
            let _ = writeln!(
                out,
                "  {term_marker} -> {}",
                format_terminator(db, &block_data.terminator)
            );
        }
        None => {
            let _ = writeln!(out, "  <missing block {}>", block.index());
        }
    }
    out.push('}');
    out
}

pub fn format_runtime_package<'db>(db: &'db dyn MirDb, package: &RuntimePackage<'db>) -> String {
    let mut out = String::new();
    let _ = writeln!(out, "package {:?} {{", package.top_mod(db).name(db));
    if let Some(primary) = package.primary_object(db) {
        let _ = writeln!(out, "  primary_object: {}", primary.name(db));
    }
    if !package.root_objects(db).is_empty() {
        let names = package
            .root_objects(db)
            .iter()
            .map(|object| object.name(db).as_str())
            .collect::<Vec<_>>()
            .join(", ");
        let _ = writeln!(out, "  root_objects: [{names}]");
    }
    if !package.objects(db).is_empty() {
        let _ = writeln!(out, "  objects:");
        for &object in package.objects(db) {
            write_object_summary(db, &mut out, object);
        }
    }
    if !package.code_regions(db).is_empty() {
        let _ = writeln!(out, "  code_regions:");
        for code_region in package.code_regions(db) {
            let _ = writeln!(
                out,
                "    {} -> {} @ {} root={}",
                code_region.symbol(db),
                format_code_region(db, code_region.region(db)),
                format_section_ref(code_region.source(db)),
                code_region.root(db).symbol(db)
            );
        }
    }
    if !package.const_regions(db).is_empty() {
        let _ = writeln!(out, "  const_regions:");
        for const_region in package.const_regions(db) {
            let data = const_region.data(db);
            let _ = writeln!(
                out,
                "    {:?}: layout={}, node={:?}",
                const_region,
                format_layout_id(db, data.layout),
                data.value
            );
        }
    }
    if !package.functions(db).is_empty() {
        let _ = writeln!(out, "  functions:");
        for function in package.functions(db) {
            write_function_summary(db, &mut out, *function);
        }
    }
    out.push('}');
    out
}

fn write_object_summary<'db>(db: &'db dyn MirDb, out: &mut String, object: RuntimeObject<'db>) {
    let _ = writeln!(out, "    object {}:", object.name(db));
    for section in object.sections(db) {
        write_section_summary(db, out, section);
    }
}

fn write_section_summary<'db>(db: &'db dyn MirDb, out: &mut String, section: &RuntimeSection<'db>) {
    let _ = writeln!(
        out,
        "      {} entry={}",
        format_section_name(&section.name),
        section.entry.symbol(db)
    );
    for embed in &section.embeds {
        let _ = writeln!(
            out,
            "        embed {} as {}",
            format_section_ref(&embed.source),
            embed.as_symbol
        );
    }
}

fn write_function_summary<'db>(
    db: &'db dyn MirDb,
    out: &mut String,
    function: RuntimeFunction<'db>,
) {
    let linkage = match function.linkage(db) {
        RuntimeLinkage::Private => "private",
        RuntimeLinkage::Internal => "internal",
        RuntimeLinkage::External => "external",
    };
    let _ = writeln!(
        out,
        "    {} ({linkage}, inline={:?}{}, owner={:?})",
        function.symbol(db),
        function.inline_hint(db),
        if function.cold(db) { ", cold" } else { "" },
        function.owner(db)
    );
    if !function.referenced_const_regions(db).is_empty() {
        let refs = function
            .referenced_const_regions(db)
            .iter()
            .map(|region| format!("{region:?}"))
            .collect::<Vec<_>>()
            .join(", ");
        let _ = writeln!(out, "      const_refs: [{refs}]");
    }
    if function.linkage(db) == RuntimeLinkage::External {
        let signature = function.instance(db).interface_signature(db);
        let args = signature
            .params
            .iter()
            .map(|param| format_class(db, &param.class))
            .collect::<Vec<_>>()
            .join(", ");
        let ret = signature
            .ret
            .as_ref()
            .map(|class| format_class(db, class))
            .unwrap_or_else(|| "()".to_string());
        let _ = writeln!(out, "      declare ({args}) -> {ret}");
        return;
    }
    let body = function.instance(db).body(db);
    for line in format_runtime_body(db, body).lines() {
        let _ = writeln!(out, "      {line}");
    }
}

fn format_verify_site<'db>(
    db: &'db dyn MirDb,
    body: &RuntimeBody<'db>,
    site: &RuntimeVerifySite,
) -> String {
    match site {
        RuntimeVerifySite::SignatureParam(index) => format!("signature param {index}"),
        RuntimeVerifySite::LocalRoot(local) => {
            format!("local root {}", format_local_line(db, body, *local))
        }
        RuntimeVerifySite::LocalCarrier(local) => {
            format!("local carrier {}", format_local_line(db, body, *local))
        }
        RuntimeVerifySite::Stmt { block, stmt } => {
            let rendered = body
                .block(*block)
                .and_then(|block_data| block_data.stmts.get(*stmt))
                .map(|stmt| format_stmt(db, stmt))
                .unwrap_or_else(|| "<missing stmt>".to_string());
            format!("bb{}[{}]: {rendered}", block.index(), stmt)
        }
        RuntimeVerifySite::Terminator { block } => {
            let rendered = body
                .block(*block)
                .map(|block_data| format_terminator(db, &block_data.terminator))
                .unwrap_or_else(|| "<missing terminator>".to_string());
            format!("bb{}.term: {rendered}", block.index())
        }
        RuntimeVerifySite::Body => "body".to_string(),
    }
}

fn format_local_decl<'db>(
    db: &'db dyn MirDb,
    body: &RuntimeBody<'db>,
    local: RLocalId,
    semantic_ty: TyId<'db>,
) -> String {
    format!(
        "{}: ty={}, carrier={}, root={}",
        format_local_id(local),
        semantic_ty.pretty_print(db),
        body.local(local)
            .map(|local| format_carrier(db, &local.carrier))
            .unwrap_or_else(|| "<missing>".to_string()),
        body.local(local)
            .map(|local| format_local_root(db, &local.root))
            .unwrap_or_else(|| "<missing>".to_string())
    )
}

fn format_local_line<'db>(db: &'db dyn MirDb, body: &RuntimeBody<'db>, local: RLocalId) -> String {
    body.local(local)
        .map(|local_data| format_local_decl(db, body, local, local_data.semantic_ty))
        .unwrap_or_else(|| format!("{}: <missing>", format_local_id(local)))
}

fn format_carrier<'db>(db: &'db dyn MirDb, carrier: &RuntimeCarrier<'db>) -> String {
    match carrier {
        RuntimeCarrier::Erased => "erased".to_string(),
        RuntimeCarrier::Value(class) => format_class(db, class),
    }
}

fn format_local_root<'db>(db: &'db dyn MirDb, root: &RuntimeLocalRoot<'db>) -> String {
    match root {
        RuntimeLocalRoot::None => "none".to_string(),
        RuntimeLocalRoot::Slot(class) => format!("slot {}", format_class(db, class)),
        RuntimeLocalRoot::Ref(class) => format!("ref {}", format_class(db, class)),
        RuntimeLocalRoot::Ptr { space, class } => {
            format!("ptr {} {}", format_space(*space), format_class(db, class))
        }
    }
}

fn format_layout_id<'db>(db: &'db dyn MirDb, layout: LayoutId<'db>) -> String {
    format!("{layout:?} {}", format_layout(db, layout))
}

fn format_section_name(name: &RuntimeSectionName) -> String {
    match name {
        RuntimeSectionName::Init => "init".to_string(),
        RuntimeSectionName::Runtime => "runtime".to_string(),
        RuntimeSectionName::Main => "main".to_string(),
        RuntimeSectionName::Test(name) => format!("test({name})"),
        RuntimeSectionName::TestSuite => "test_suite".to_string(),
        RuntimeSectionName::Export(symbol) => format!("export({symbol})"),
    }
}

fn format_section_ref(section: &RuntimeSectionRef) -> String {
    match section {
        RuntimeSectionRef::Local { object, section } => {
            format!("local {}::{}", object, format_section_name(section))
        }
        RuntimeSectionRef::External { object, section } => {
            format!("external {}::{}", object, format_section_name(section))
        }
    }
}

fn format_code_region<'db>(db: &'db dyn MirDb, region: RuntimeCodeRegion<'db>) -> String {
    match region.key(db) {
        crate::runtime::RuntimeCodeRegionKey::ContractInit { contract } => {
            format!("contract_init({:?})", contract.name(db))
        }
        crate::runtime::RuntimeCodeRegionKey::ContractRuntime { contract } => {
            format!("contract_runtime({:?})", contract.name(db))
        }
        crate::runtime::RuntimeCodeRegionKey::ManualContractRoot { func } => {
            format!("manual_contract_root({:?})", func.name(db))
        }
    }
}

fn format_stmt<'db>(db: &'db dyn MirDb, stmt: &RStmt<'db>) -> String {
    match stmt {
        RStmt::Assign { dst, expr } => {
            format!("{} = {}", format_local_id(*dst), format_expr(db, expr))
        }
        RStmt::AssertIndexInBounds { index, len } => format!(
            "assert_index_in_bounds {} < {len}",
            format_value_index_source(index)
        ),
        RStmt::EnumAssertVariant { value, variant } => format!(
            "enum_assert_variant {} := {}",
            format_local_id(*value),
            format_variant(db, *variant)
        ),
        RStmt::Store { dst, src } => {
            format!("store {} <- {}", format_place(dst), format_local_id(*src))
        }
        RStmt::CopyInto { dst, src } => {
            format!(
                "copy_into {} <- {}",
                format_place(dst),
                format_local_id(*src)
            )
        }
        RStmt::EnumSetTag { root, variant } => {
            format!(
                "enum_set_tag {} := {}",
                format_local_id(*root),
                format_variant(db, *variant)
            )
        }
        RStmt::End { session } => format!("end {}", format_local_id(*session)),
        RStmt::HoldLane { copy, flush } => {
            let flush = flush
                .iter()
                .map(|stmt| format_stmt(db, stmt))
                .collect::<Vec<_>>()
                .join("; ");
            format!("hold_lane {} {{ {flush} }}", format_local_id(*copy))
        }
        RStmt::ReleaseLane { copy } => format!("release_lane {}", format_local_id(*copy)),
        RStmt::EnumWriteVariant {
            root,
            variant,
            fields,
        } => {
            let fields = fields
                .iter()
                .map(|value| format_local_id(*value))
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "enum_write_variant {} := {}({fields})",
                format_local_id(*root),
                format_variant(db, *variant)
            )
        }
    }
}

fn format_value_index_source(index: &IndexSource<RValueId>) -> String {
    match index {
        IndexSource::Constant(index) => index.to_string(),
        IndexSource::Dynamic(index) => format_local_id(*index),
        IndexSource::Any => "*".to_string(),
    }
}

fn format_expr<'db>(db: &'db dyn MirDb, expr: &RExpr<'db>) -> String {
    match expr {
        RExpr::Use(value) => format!("use {}", format_local_id(*value)),
        RExpr::ConstScalar(value) => format_const_scalar(value),
        RExpr::Placeholder { class } => format!("placeholder {}", format_class(db, class)),
        RExpr::Builtin(builtin) => format_builtin(db, builtin),
        RExpr::Unary { op, value } => format!("{op:?} {}", format_local_id(*value)),
        RExpr::Binary { op, lhs, rhs } => {
            format!(
                "{op:?} {}, {}",
                format_local_id(*lhs),
                format_local_id(*rhs)
            )
        }
        RExpr::Cast { value, to } => {
            format!(
                "cast {} as {}",
                format_local_id(*value),
                format_scalar_class(db, to)
            )
        }
        RExpr::ConstRef { region, layout } => {
            format!("const_ref @{:?}:{}", region, format_layout(db, *layout))
        }
        RExpr::AllocObject { layout } => format!("alloc {}", format_layout(db, *layout)),
        RExpr::MaterializeToObject { src } => {
            format!("materialize_to_object {}", format_local_id(*src))
        }
        RExpr::MaterializePlaceToObject { place } => {
            format!("materialize_place_to_object {}", format_place(place))
        }
        RExpr::ProviderRefFromRaw {
            raw,
            provider_ty,
            space,
        } => format!(
            "provider_ref_from_raw {} {} {}",
            format_local_id(*raw),
            provider_ty.pretty_print(db),
            format_space(*space),
        ),
        RExpr::ObjectFromRaw { raw } => format!("object_from_raw {}", format_local_id(*raw)),
        RExpr::WordToRawAddr { value, space } => format!(
            "word_to_raw {} {}",
            format_local_id(*value),
            format_space(*space),
        ),
        RExpr::ProviderRefToRaw { value } => {
            format!("provider_ref_to_raw {}", format_local_id(*value))
        }
        RExpr::NativeRef { value } => format!("native_ref {}", format_local_id(*value)),
        RExpr::RetagRef { value } => format!("retag_ref {}", format_local_id(*value)),
        RExpr::AddrOf { place } => format!("addr_of {}", format_place(place)),
        RExpr::Load { place } => format!("load {}", format_place(place)),
        RExpr::AggregateExtract { value, index } => {
            format!("extract_value {}, {}", format_local_id(*value), index)
        }
        RExpr::AggregateMake { layout, fields } => {
            let fields = fields
                .iter()
                .map(|value| format_local_id(*value))
                .collect::<Vec<_>>()
                .join(", ");
            format!("aggregate_make {}({fields})", format_layout(db, *layout))
        }
        RExpr::ZeroAggregate { layout } => {
            format!("zero_aggregate {}", format_layout(db, *layout))
        }
        RExpr::Call { callee, args } => {
            let args = args
                .iter()
                .map(|value| format_local_id(*value))
                .collect::<Vec<_>>()
                .join(", ");
            format!("call {}({args})", format_runtime_instance(db, *callee))
        }
        RExpr::EnumMake {
            layout,
            variant,
            fields,
        } => {
            let fields = fields
                .iter()
                .map(|value| format_local_id(*value))
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "enum_make {}::{}({fields})",
                format_layout(db, *layout),
                format_variant(db, *variant)
            )
        }
        RExpr::EnumTagOfValue { value } => format!("enum_tag_of {}", format_local_id(*value)),
        RExpr::EnumIsVariant { value, variant } => {
            format!(
                "enum_is_variant {}, {}",
                format_local_id(*value),
                format_variant(db, *variant)
            )
        }
        RExpr::EnumExtract {
            value,
            variant,
            field,
        } => format!(
            "enum_extract {}, {}.{}",
            format_local_id(*value),
            format_variant(db, *variant),
            field.0
        ),
        RExpr::EnumGetTag { place } => format!("enum_get_tag {}", format_place(place)),
        RExpr::EnumAssertVariantRef { root, variant } => format!(
            "enum_assert_variant_ref {}, {}",
            format_local_id(*root),
            format_variant(db, *variant)
        ),
    }
}

fn format_terminator<'db>(db: &'db dyn MirDb, term: &RTerminator<'db>) -> String {
    match term {
        RTerminator::Goto(block) => format!("goto bb{}", block.index()),
        RTerminator::Branch {
            cond,
            then_bb,
            else_bb,
        } => format!(
            "branch {} ? bb{} : bb{}",
            format_local_id(*cond),
            then_bb.index(),
            else_bb.index()
        ),
        RTerminator::SwitchScalar {
            discr,
            cases,
            default,
        } => {
            let cases = cases
                .iter()
                .map(|(value, block)| {
                    format!("{} => bb{}", format_const_scalar(value), block.index())
                })
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "switch {} [{}] else bb{}",
                format_local_id(*discr),
                cases,
                default.index()
            )
        }
        RTerminator::MatchEnumTag {
            tag,
            enum_layout,
            cases,
            default,
        } => {
            let cases = cases
                .iter()
                .map(|(variant, block)| {
                    format!("{} => bb{}", format_variant(db, *variant), block.index())
                })
                .collect::<Vec<_>>()
                .join(", ");
            let default = default
                .map(|block| format!(" else bb{}", block.index()))
                .unwrap_or_default();
            format!(
                "match_enum_tag {} : {} [{}]{}",
                format_local_id(*tag),
                format_layout(db, *enum_layout),
                cases,
                default
            )
        }
        RTerminator::TerminalCall { callee, args } => {
            let args = args
                .iter()
                .map(|value| format_local_id(*value))
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "terminal_call {}({args})",
                format_runtime_instance(db, *callee)
            )
        }
        RTerminator::ReturnData { offset, len } => format!(
            "return_data {}, {}",
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RTerminator::Approve {
            offset, len, scope, ..
        } => format!(
            "approve {}, {}, {}",
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*scope)
        ),
        RTerminator::ReturnCode { offset, len } => format!(
            "return_code {}, {}",
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RTerminator::Revert { offset, len } => format!(
            "revert {}, {}",
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RTerminator::RevertEmpty => "revert_empty".to_string(),
        RTerminator::Panic { code } => format!("panic {}", format_local_id(*code)),
        RTerminator::SelfDestruct { beneficiary } => {
            format!("selfdestruct {}", format_local_id(*beneficiary))
        }
        RTerminator::Trap(kind) => format!("trap({})", kind.as_str()),
        RTerminator::Return(value) => value
            .map(|value| format!("return {}", format_local_id(value)))
            .unwrap_or_else(|| "return".to_string()),
        RTerminator::Yield { value, resume } => format!(
            "yield {} resume bb{}",
            value.map_or_else(|| "()".to_string(), format_local_id),
            resume.index()
        ),
        RTerminator::Stop => "stop".to_string(),
    }
}

fn format_builtin<'db>(db: &'db dyn MirDb, builtin: &RuntimeBuiltin<'db>) -> String {
    match builtin {
        RuntimeBuiltin::Mload { addr } => format!("mload {}", format_local_id(*addr)),
        RuntimeBuiltin::Mstore { addr, value } => {
            format!(
                "mstore {}, {}",
                format_local_id(*addr),
                format_local_id(*value)
            )
        }
        RuntimeBuiltin::Mstore8 { addr, value } => {
            format!(
                "mstore8 {}, {}",
                format_local_id(*addr),
                format_local_id(*value)
            )
        }
        RuntimeBuiltin::Mcopy { dst, src, len } => format!(
            "mcopy {}, {}, {}",
            format_local_id(*dst),
            format_local_id(*src),
            format_local_id(*len)
        ),
        RuntimeBuiltin::ZeroMem { dst, len } => format!(
            "zero_mem {}, {}",
            format_local_id(*dst),
            format_local_id(*len)
        ),
        RuntimeBuiltin::ReadPaddedWord { ptr, len } => format!(
            "read_padded_word {}, {}",
            format_local_id(*ptr),
            format_local_id(*len)
        ),
        RuntimeBuiltin::StoreConstBytes { dst, bytes } => format!(
            "store_const_bytes {}, 0x{}",
            format_local_id(*dst),
            format_bytes(bytes)
        ),
        RuntimeBuiltin::Msize => "msize".to_string(),
        RuntimeBuiltin::Sload { slot } => format!("sload {}", format_local_id(*slot)),
        RuntimeBuiltin::Sstore { slot, value } => {
            format!(
                "sstore {}, {}",
                format_local_id(*slot),
                format_local_id(*value)
            )
        }
        RuntimeBuiltin::CallValue => "callvalue".to_string(),
        RuntimeBuiltin::ReturnDataSize => "returndatasize".to_string(),
        RuntimeBuiltin::ReturnDataCopy { dst, offset, len } => format!(
            "returndatacopy {}, {}, {}",
            format_local_id(*dst),
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::CallDataSize => "calldatasize".to_string(),
        RuntimeBuiltin::CallDataLoad { offset } => {
            format!("calldataload {}", format_local_id(*offset))
        }
        RuntimeBuiltin::CallDataCopy { dst, offset, len } => format!(
            "calldatacopy {}, {}, {}",
            format_local_id(*dst),
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::CodeSize => "codesize".to_string(),
        RuntimeBuiltin::CodeCopy { dst, offset, len } => format!(
            "codecopy {}, {}, {}",
            format_local_id(*dst),
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::ExtCodeSize { addr } => format!("extcodesize {}", format_local_id(*addr)),
        RuntimeBuiltin::ExtCodeCopy {
            addr,
            dst,
            offset,
            len,
        } => format!(
            "extcodecopy {}, {}, {}, {}",
            format_local_id(*addr),
            format_local_id(*dst),
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::ExtCodeHash { addr } => format!("extcodehash {}", format_local_id(*addr)),
        RuntimeBuiltin::Keccak256 { offset, len } => format!(
            "keccak256 {}, {}",
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::KeccakWords { words } => format!(
            "keccak_words {}",
            words
                .iter()
                .map(|word| format_local_id(*word))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        RuntimeBuiltin::Sha256Compress { state, block } => format!(
            "sha256_compress {}, {}",
            format_local_id(*state),
            format_local_id(*block)
        ),
        RuntimeBuiltin::AddMod { lhs, rhs, modulus } => format!(
            "addmod {}, {}, {}",
            format_local_id(*lhs),
            format_local_id(*rhs),
            format_local_id(*modulus)
        ),
        RuntimeBuiltin::MulMod { lhs, rhs, modulus } => format!(
            "mulmod {}, {}, {}",
            format_local_id(*lhs),
            format_local_id(*rhs),
            format_local_id(*modulus)
        ),
        RuntimeBuiltin::LeadingZeros { value } => {
            format!("leading_zeros {}", format_local_id(*value))
        }
        RuntimeBuiltin::TrailingZeros { value } => {
            format!("trailing_zeros {}", format_local_id(*value))
        }
        RuntimeBuiltin::SwapBytes { value } => {
            format!("swap_bytes {}", format_local_id(*value))
        }
        RuntimeBuiltin::BlackBox { value } => {
            format!("black_box {}", format_local_id(*value))
        }
        RuntimeBuiltin::Byte { pos, value } => format!(
            "byte {}, {}",
            format_local_id(*pos),
            format_local_id(*value)
        ),
        RuntimeBuiltin::SignExtend { byte, value } => format!(
            "signextend {}, {}",
            format_local_id(*byte),
            format_local_id(*value)
        ),
        RuntimeBuiltin::IntrinsicArith {
            op,
            checked,
            lhs,
            rhs,
            ..
        } => format!(
            "{}_{op:?} {}, {}",
            if *checked { "checked" } else { "unchecked" },
            format_local_id(*lhs),
            format_local_id(*rhs)
        ),
        RuntimeBuiltin::Saturating { op, lhs, rhs, .. } => format!(
            "saturating_{op:?} {}, {}",
            format_local_id(*lhs),
            format_local_id(*rhs)
        ),
        RuntimeBuiltin::Overflowing { op, lhs, rhs, .. } => format!(
            "overflowing_{op:?} {}, {}",
            format_local_id(*lhs),
            format_local_id(*rhs)
        ),
        RuntimeBuiltin::Address => "address".to_string(),
        RuntimeBuiltin::Caller => "caller".to_string(),
        RuntimeBuiltin::Origin => "origin".to_string(),
        RuntimeBuiltin::GasPrice => "gasprice".to_string(),
        RuntimeBuiltin::CoinBase => "coinbase".to_string(),
        RuntimeBuiltin::Balance { addr } => format!("balance {}", format_local_id(*addr)),
        RuntimeBuiltin::Timestamp => "timestamp".to_string(),
        RuntimeBuiltin::Number => "number".to_string(),
        RuntimeBuiltin::PrevRandao => "prevrandao".to_string(),
        RuntimeBuiltin::GasLimit => "gaslimit".to_string(),
        RuntimeBuiltin::ChainId => "chainid".to_string(),
        RuntimeBuiltin::BaseFee => "basefee".to_string(),
        RuntimeBuiltin::SelfBalance => "selfbalance".to_string(),
        RuntimeBuiltin::BlockHash { block } => format!("blockhash {}", format_local_id(*block)),
        RuntimeBuiltin::BlobHash { index } => format!("blobhash {}", format_local_id(*index)),
        RuntimeBuiltin::BlobBaseFee => "blobbasefee".to_string(),
        RuntimeBuiltin::TxParam { param } => format!("txparam {}", format_local_id(*param)),
        RuntimeBuiltin::FrameDataLoad {
            offset,
            frame_index,
        } => format!(
            "framedataload {}, {}",
            format_local_id(*offset),
            format_local_id(*frame_index)
        ),
        RuntimeBuiltin::FrameDataCopy {
            dst,
            offset,
            len,
            frame_index,
        } => format!(
            "framedatacopy {}, {}, {}, {}",
            format_local_id(*dst),
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*frame_index)
        ),
        RuntimeBuiltin::FrameParam { frame_index, param } => format!(
            "frameparam {}, {}",
            format_local_id(*frame_index),
            format_local_id(*param)
        ),
        RuntimeBuiltin::TxTrace { param, index } => format!(
            "txtrace {}, {}",
            format_local_id(*param),
            format_local_id(*index)
        ),
        RuntimeBuiltin::EventDataCopy {
            index,
            dst,
            offset,
            len,
        } => format!(
            "eventdatacopy {}, {}, {}, {}",
            format_local_id(*index),
            format_local_id(*dst),
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::HasClaim { verifier, key, msg } => format!(
            "hasclaim {}, {}, {}",
            format_local_id(*verifier),
            format_local_id(*key),
            format_local_id(*msg)
        ),
        RuntimeBuiltin::SetCodeFrom { source } => {
            format!("setcodefrom {}", format_local_id(*source))
        }
        RuntimeBuiltin::SetSelfDelegate { delegate } => {
            format!("setselfdelegate {}", format_local_id(*delegate))
        }
        RuntimeBuiltin::Gas => "gas".to_string(),
        RuntimeBuiltin::CurrentCodeRegionLen => "current_code_region_len".to_string(),
        RuntimeBuiltin::CodeRegionOffset { region } => format!("code_region_offset {region:?}"),
        RuntimeBuiltin::CodeRegionLen { region } => format!("code_region_len {region:?}"),
        RuntimeBuiltin::Malloc { size } => format!("malloc {}", format_local_id(*size)),
        RuntimeBuiltin::TryMalloc { size } => format!("try_malloc {}", format_local_id(*size)),
        RuntimeBuiltin::Free { ptr } => format!("free {}", format_local_id(*ptr)),
        RuntimeBuiltin::Realloc { ptr, used, size } => format!(
            "realloc {}, {}, {}",
            format_local_id(*ptr),
            format_local_id(*used),
            format_local_id(*size)
        ),
        RuntimeBuiltin::TryRealloc { ptr, used, size } => format!(
            "try_realloc {}, {}, {}",
            format_local_id(*ptr),
            format_local_id(*used),
            format_local_id(*size)
        ),
        RuntimeBuiltin::PtrOffsetBytes { ptr, offset } => format!(
            "ptr_offset_bytes {}, {}",
            format_local_id(*ptr),
            format_local_id(*offset)
        ),
        RuntimeBuiltin::BytesPtr { value, mutable } => {
            let name = if *mutable {
                "bytes_mut_ptr"
            } else {
                "bytes_ptr"
            };
            format!("{name} {}", format_local_id(*value))
        }
        RuntimeBuiltin::Call {
            gas,
            addr,
            value,
            args_offset,
            args_len,
            ret_offset,
            ret_len,
        } => format!(
            "call {}, {}, {}, {}, {}, {}, {}",
            format_local_id(*gas),
            format_local_id(*addr),
            format_local_id(*value),
            format_local_id(*args_offset),
            format_local_id(*args_len),
            format_local_id(*ret_offset),
            format_local_id(*ret_len)
        ),
        RuntimeBuiltin::StaticCall {
            gas,
            addr,
            args_offset,
            args_len,
            ret_offset,
            ret_len,
        } => format!(
            "staticcall {}, {}, {}, {}, {}, {}",
            format_local_id(*gas),
            format_local_id(*addr),
            format_local_id(*args_offset),
            format_local_id(*args_len),
            format_local_id(*ret_offset),
            format_local_id(*ret_len)
        ),
        RuntimeBuiltin::DelegateCall {
            gas,
            addr,
            args_offset,
            args_len,
            ret_offset,
            ret_len,
        } => format!(
            "delegatecall {}, {}, {}, {}, {}, {}",
            format_local_id(*gas),
            format_local_id(*addr),
            format_local_id(*args_offset),
            format_local_id(*args_len),
            format_local_id(*ret_offset),
            format_local_id(*ret_len)
        ),
        RuntimeBuiltin::Create { value, offset, len } => format!(
            "create {}, {}, {}",
            format_local_id(*value),
            format_local_id(*offset),
            format_local_id(*len)
        ),
        RuntimeBuiltin::Create2 {
            value,
            offset,
            len,
            salt,
        } => format!(
            "create2 {}, {}, {}, {}",
            format_local_id(*value),
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*salt)
        ),
        RuntimeBuiltin::Log0 { offset, len } => {
            format!(
                "log0 {}, {}",
                format_local_id(*offset),
                format_local_id(*len)
            )
        }
        RuntimeBuiltin::Log1 {
            offset,
            len,
            topic0,
        } => format!(
            "log1 {}, {}, {}",
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*topic0)
        ),
        RuntimeBuiltin::Log2 {
            offset,
            len,
            topic0,
            topic1,
        } => format!(
            "log2 {}, {}, {}, {}",
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*topic0),
            format_local_id(*topic1)
        ),
        RuntimeBuiltin::Log3 {
            offset,
            len,
            topic0,
            topic1,
            topic2,
        } => format!(
            "log3 {}, {}, {}, {}, {}",
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*topic0),
            format_local_id(*topic1),
            format_local_id(*topic2)
        ),
        RuntimeBuiltin::Log4 {
            offset,
            len,
            topic0,
            topic1,
            topic2,
            topic3,
        } => format!(
            "log4 {}, {}, {}, {}, {}, {}",
            format_local_id(*offset),
            format_local_id(*len),
            format_local_id(*topic0),
            format_local_id(*topic1),
            format_local_id(*topic2),
            format_local_id(*topic3)
        ),
        RuntimeBuiltin::CallDataSelector => "calldata_selector".to_string(),
        RuntimeBuiltin::MakeContractFieldRef { slot, class, kind } => format!(
            "make_contract_field_ref slot={slot} {} {}",
            format_class(db, class),
            format_ref_kind(db, kind)
        ),
    }
}

fn format_place<'db>(place: &RuntimePlace<'db>) -> String {
    let mut out = match &place.root {
        PlaceRoot::Slot(local) => format_local_id(*local),
        PlaceRoot::Ref(value) => format!("*{}", format_local_id(*value)),
        PlaceRoot::Provider(binding) => format!("@{}", binding.index()),
        PlaceRoot::Ptr { addr, space, .. } => {
            format!("ptr({} {})", format_space(*space), format_local_id(*addr))
        }
    };
    for elem in place.path.iter() {
        match elem {
            PlaceElem::Field(field) => {
                let _ = write!(out, ".{}", format_field(*field));
            }
            PlaceElem::Index(index) => {
                let _ = write!(out, "[{}]", format_index_source(*index));
            }
            PlaceElem::VariantField { variant, field } => {
                let _ = write!(out, ".variant{}.{}", variant.index, format_field(*field));
            }
            PlaceElem::Deref => {
                let _ = write!(out, ".*");
            }
        }
    }
    out
}

fn format_class<'db>(db: &'db dyn MirDb, class: &RuntimeClass<'db>) -> String {
    match class {
        RuntimeClass::Scalar(class) => format_scalar_class(db, class),
        RuntimeClass::AggregateValue { layout } => format!("agg {}", format_layout(db, *layout)),
        RuntimeClass::Ref {
            pointee,
            kind,
            view,
        } => format!(
            "ref {} {} {}",
            format_ref_kind(db, kind),
            format_ref_view(db, view),
            format_class(db, pointee)
        ),
        RuntimeClass::RawAddr { space, pointee } => format!(
            "raw {}{}",
            format_space(*space),
            pointee
                .map(|pointee| format!(" {}", format_raw_pointee(db, pointee)))
                .unwrap_or_default()
        ),
    }
}

fn format_raw_pointee<'db>(db: &'db dyn MirDb, pointee: RawPointeeId<'db>) -> String {
    format_class(db, pointee.target(db))
}

fn format_scalar_class<'db>(db: &'db dyn MirDb, class: &ScalarClass<'db>) -> String {
    let repr = match class.repr {
        ScalarRepr::Bool => "bool".to_string(),
        ScalarRepr::Int { bits, signed } => {
            format!("{}int{bits}", if signed { "" } else { "u" })
        }
        ScalarRepr::FixedBytes { len } => format!("bytes{len}"),
        ScalarRepr::Address { bits } => format!("address{bits}"),
    };
    match &class.role {
        ScalarRole::Plain => repr,
        ScalarRole::EnumTag { enum_layout } => {
            format!("{repr}<tag {}>", format_layout(db, *enum_layout))
        }
        ScalarRole::Pointer => format!("{repr}<ptr>"),
    }
}

fn format_ref_kind<'db>(db: &'db dyn MirDb, kind: &RefKind<'db>) -> String {
    match kind {
        RefKind::Native => "native".to_string(),
        RefKind::Const => "const".to_string(),
        RefKind::Object => "object".to_string(),
        RefKind::Provider { provider_ty, space } => {
            format!(
                "provider {} {}",
                provider_ty.pretty_print(db),
                format_space(*space)
            )
        }
    }
}

fn format_ref_view<'db>(db: &'db dyn MirDb, view: &RefView<'db>) -> String {
    match view {
        RefView::Whole => "whole".to_string(),
        RefView::EnumVariant(variant) => format!("variant {}", format_variant(db, *variant)),
        RefView::Lane(lane) => format!(
            "lane {}+{}{}",
            lane.byte_offset,
            lane.byte_width,
            if lane.shared { " shared" } else { "" }
        ),
    }
}

fn format_layout<'db>(db: &'db dyn MirDb, layout: LayoutId<'db>) -> String {
    match layout.data(db) {
        Layout::Struct(layout) => format!("struct/{}", layout.fields.len()),
        Layout::Array(layout) => format!("array/{}", layout.len),
        Layout::Enum(layout) => format!("enum/{}", layout.variants.len()),
    }
}

fn format_variant<'db>(db: &'db dyn MirDb, variant: VariantId<'db>) -> String {
    variant
        .layout(db)
        .and_then(|layout| {
            layout
                .variants
                .get(variant.index as usize)
                .map(|_| format!("variant_{}", variant.index))
        })
        .unwrap_or_else(|| format!("#{}", variant.index))
}

fn format_field(field: FieldIndex) -> String {
    format!("f{}", field.0)
}

fn format_index_source(index: IndexSource<RLocalId>) -> String {
    match index {
        IndexSource::Constant(value) => value.to_string(),
        IndexSource::Dynamic(local) => format_local_id(local),
        IndexSource::Any => "*".to_string(),
    }
}

fn format_const_scalar(value: &ConstScalar) -> String {
    match value {
        ConstScalar::Bool(value) => value.to_string(),
        ConstScalar::Int {
            bits,
            signed,
            words,
        } => format!(
            "{}int{bits}(0x{})",
            if *signed { "" } else { "u" },
            format_bytes(words)
        ),
        ConstScalar::FixedBytes(bytes) => format!("bytes(0x{})", format_bytes(bytes)),
        ConstScalar::Address { bits, bytes } => format!("address{bits}(0x{})", format_bytes(bytes)),
    }
}

fn format_runtime_instance<'db>(db: &'db dyn MirDb, instance: RuntimeInstance<'db>) -> String {
    let key = instance.key(db);
    match key.source(db) {
        crate::instance::RuntimeInstanceSource::Semantic(semantic) => {
            let owner = semantic.key(db).owner(db);
            let owner_summary = match owner {
                hir::analysis::ty::ty_check::BodyOwner::Func(func, _) => format!(
                    "func={} has_body={} trait={:?} impl_trait={:?} impl={:?} owner={owner:?}",
                    func.name(db)
                        .to_opt()
                        .map(|name| name.data(db).to_string())
                        .unwrap_or_else(|| "<unnamed>".to_string()),
                    func.body(db).is_some(),
                    func.containing_trait(db).and_then(|trait_| trait_
                        .name(db)
                        .to_opt()
                        .map(|name| name.data(db).to_string())),
                    func.containing_impl_trait(db)
                        .map(|impl_trait| impl_trait.ty(db).pretty_print(db).to_string()),
                    func.containing_impl(db)
                        .map(|impl_| impl_.ty(db).pretty_print(db).to_string()),
                ),
                _ => format!("{owner:?}"),
            };
            format!(
                "{key:?} [semantic {owner_summary} subst={:?}]",
                semantic.key(db).subst(db).generic_args(db),
            )
        }
        crate::instance::RuntimeInstanceSource::Synthetic(synthetic) => {
            format!("{key:?} [synthetic spec={:?}]", synthetic.spec(db))
        }
    }
}

fn format_space(space: AddressSpace) -> &'static str {
    match space {
        AddressSpace::Memory => "mem",
        AddressSpace::Storage => "storage",
        AddressSpace::Transient => "transient",
        AddressSpace::Calldata => "calldata",
        AddressSpace::Code => "code",
    }
}

fn format_local_id(local: RLocalId) -> String {
    format!("%{}", local.index())
}

fn format_bytes(bytes: &[u8]) -> String {
    let mut out = String::with_capacity(bytes.len() * 2);
    for byte in bytes {
        let _ = write!(out, "{byte:02x}");
    }
    out
}
