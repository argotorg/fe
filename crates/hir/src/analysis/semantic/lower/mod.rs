mod body;
mod drops;
mod effects;
mod elaborate;
mod local_facts;
mod pattern;
mod place;

pub use body::lower_to_smir;
pub(crate) use body::{
    BindingRoleMode, assumptions_for_lowering_mode, entry_bindings, lower_to_smir_with_call_sites,
    resolve_code_region_target,
};
pub use effects::{
    effect_param_site, effect_param_site_with_db, owner_effect_bindings, same_owner_effect_binding,
};
pub(crate) use local_facts::layout_backing_source_path_is_prefix;
pub(crate) use pattern::enum_tag_ty;
