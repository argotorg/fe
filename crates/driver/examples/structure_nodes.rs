use common::{
    InputDb,
    generation::{FrozenCode, FrozenHoleValue, RequestKind},
};
use fe_driver::DriverDataBase;
use hir::core::generation::{eval_derive_body, eval_derive_interface, file_generation_requests};
use url::Url;

// Each frozen code variant contributes one node. Holes carrying nested code
// are children. A captured type, literal or other scalar is not a code node.
fn measure(root: &FrozenCode) -> (usize, usize, usize) {
    use FrozenCode::*;
    let mut stack = vec![(root, 1)];
    let (mut nodes, mut templates, mut depth) = (0, 0, 0);
    while let Some((node, level)) = stack.pop() {
        nodes += 1;
        depth = depth.max(level);
        match node {
            Template { holes, .. } => {
                templates += 1;
                for h in holes {
                    if let FrozenHoleValue::Code(child) = h {
                        stack.push((child, level + 1))
                    }
                }
            }
            Concat {
                parts: children, ..
            }
            | InitList(children)
            | ConstructType {
                inits: children, ..
            }
            | ConstructVariant {
                inits: children, ..
            } => {
                stack.extend(children.iter().map(|x| (x, level + 1)));
            }
            BindScoped { body, .. } => stack.push((body, level + 1)),
            Empty { .. }
            | StringLiteral(_)
            | ScopedBinding { .. }
            | PatScopePat { .. }
            | PatScopeField { .. } => {}
        }
    }
    (nodes, templates, depth)
}

fn main() {
    println!("ingot\trequest_index\tphase\tnodes\ttemplates\tmax_depth");
    for path in std::env::args_os().skip(1) {
        let p = std::fs::canonicalize(&path).unwrap();
        let url = Url::from_directory_path(&p).unwrap();
        let mut db = DriverDataBase::default();
        assert!(!fe_driver::init_ingot(&mut db, &url));
        let file = db
            .workspace()
            .get(&db, &url.join("src/lib.fe").unwrap())
            .unwrap();
        let ingot = file.containing_ingot(&db).unwrap();
        let diags = db.run_on_top_mod(db.top_mod(file));
        assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
        let slots = file_generation_requests(&db, file);
        assert!(!slots.is_empty());
        let name = p.file_name().unwrap().to_str().unwrap();
        for (i, slot) in slots.iter().copied().enumerate() {
            assert_eq!(slot.kind, RequestKind::Derive);
            let head = eval_derive_interface(&db, ingot, slot).as_ref().unwrap();
            let body = eval_derive_body(&db, ingot, slot).as_ref().unwrap();
            for (phase, tree) in [
                ("requires", head.requires.as_ref()),
                ("interface", head.interface_items.as_ref()),
                ("body", Some(&body.code)),
            ] {
                let (nodes, templates, depth) = tree.map(measure).unwrap_or_default();
                println!("{name}\t{i}\t{phase}\t{nodes}\t{templates}\t{depth}");
            }
        }
    }
}
