use fe_hir::analysis::ty::ty_def::{InvalidCause, TyData};

/// Every level of a nested type's lowering and check holds an `InvalidCause` or
/// a `TyData` in its stack frame, so their size bounds how deeply an ordinary
/// type can nest. The limits are the sizes on the base branch, measured with
/// the same `size_of` check. The cause of a trait family is boxed so it cannot
/// grow those sizes, and the test guards against later growth.
///
/// The bounds are for 64-bit targets, where the sizes were measured.
#[cfg(target_pointer_width = "64")]
#[test]
fn invalid_cause_and_ty_data_are_no_larger_than_on_master() {
    println!(
        "InvalidCause {} bytes, TyData {} bytes",
        std::mem::size_of::<InvalidCause>(),
        std::mem::size_of::<TyData>()
    );
    assert!(
        std::mem::size_of::<InvalidCause>() <= 72,
        "{}",
        std::mem::size_of::<InvalidCause>()
    );
    assert!(
        std::mem::size_of::<TyData>() <= 80,
        "{}",
        std::mem::size_of::<TyData>()
    );
}
