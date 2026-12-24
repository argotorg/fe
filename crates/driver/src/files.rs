use camino::Utf8PathBuf;

pub const FE_TOML: &str = "fe.toml";

pub fn find_project_root() -> Option<Utf8PathBuf> {
    let mut path = Utf8PathBuf::from_path_buf(
        std::env::current_dir().expect("Unable to get current directory"),
    )
    .expect("Expected utf8 path");

    loop {
        let fe_toml = path.join(FE_TOML);
        if fe_toml.is_file() {
            return Some(path);
        }

        if !path.pop() {
            break;
        }
    }

    None
}

/// Read the current file through the same containment checks for initial
/// loads and watcher events. Failed reads must invalidate earlier bytes.
pub fn refresh_asset(
    db: &mut dyn common::InputDb,
    root: &url::Url,
    path: &camino::Utf8Path,
    url: url::Url,
) -> Result<(), resolver::files::AssetReadError> {
    let workspace = db.workspace();
    match resolver::files::read_ingot_asset(root, path) {
        Ok(bytes) => {
            workspace.update_asset(db, url, bytes);
            Ok(())
        }
        Err(error) => {
            workspace.remove_asset(db, &url);
            Err(error)
        }
    }
}
