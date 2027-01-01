use std::collections::HashSet;
use std::fs;

use camino::Utf8PathBuf;
use common::InputDb;
use common::cache::remote_git_cache_dir;
use common::file::IngotFileKind;
use common::ingot::{IngotBaseUrl, IngotKind};
use common::stdlib::{
    BUILTIN_CORE_BASE_URL, BUILTIN_STD_BASE_URL, BuiltinLibrary, is_authorized_builtin_library,
};
use fe_driver::{DriverDataBase, init_ingot, init_workspace};
use resolver::git::{GitDescription, GitResolver};
use tempfile::TempDir;
use test_utils::git::{commit_all, git};
use url::Url;

fn write_file(path: &Utf8PathBuf, content: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent.as_std_path()).unwrap();
    }
    fs::write(path.as_std_path(), content).unwrap();
}

static REMOTE_CACHE_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

fn with_remote_cache_dir<T>(cache_root: &Utf8PathBuf, f: impl FnOnce() -> T) -> T {
    let _guard = REMOTE_CACHE_LOCK.lock().expect("remote cache lock");
    let previous = std::env::var("FE_REMOTE_CACHE_DIR").ok();
    unsafe {
        std::env::set_var("FE_REMOTE_CACHE_DIR", cache_root.as_str());
    }
    let result = f();
    unsafe {
        match previous {
            Some(value) => std::env::set_var("FE_REMOTE_CACHE_DIR", value),
            None => std::env::remove_var("FE_REMOTE_CACHE_DIR"),
        }
    }
    result
}

#[cfg(unix)]
#[test]
fn resolves_workspace_member_by_name_local_through_symlinked_workspace_root() {
    use std::os::unix::fs::symlink;

    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let workspace_link = root.join("workspace_link");
    let ingot_a = workspace_root.join("ingots/a");
    let ingot_b = workspace_root.join("ingots/b");

    fs::create_dir_all(workspace_root.as_std_path()).unwrap();
    symlink(workspace_root.as_std_path(), workspace_link.as_std_path()).unwrap();

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "local-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a", version = "0.1.0" },
  { path = "ingots/b", name = "b", version = "0.1.0" },
]
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"

[dependencies]
b = true
"#,
    );
    write_file(&ingot_a.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &ingot_b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
"#,
    );
    write_file(&ingot_b.join("src/lib.fe"), "pub fn main() {}\n");

    let workspace_url =
        Url::from_directory_path(workspace_link.as_std_path()).expect("workspace url");
    let ingot_a_url = Url::from_directory_path(workspace_link.join("ingots/a").as_std_path())
        .expect("ingot a url");
    let ingot_b_url = Url::from_directory_path(workspace_link.join("ingots/b").as_std_path())
        .expect("ingot b url");

    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(!had_diagnostics, "unexpected diagnostics");

    let deps = db.dependency_graph().dependency_urls(&db, &ingot_a_url);
    assert!(deps.contains(&ingot_b_url));
}

#[test]
fn resolves_workspace_member_by_name_local() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");
    let ingot_b = workspace_root.join("ingots/b");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "local-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a", version = "0.1.0" },
  { path = "ingots/b", name = "b", version = "0.1.0" },
]
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"

[dependencies]
b = true
"#,
    );
    write_file(&ingot_a.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &ingot_b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
"#,
    );
    write_file(&ingot_b.join("src/lib.fe"), "pub fn main() {}\n");

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let ingot_a_url = Url::from_directory_path(ingot_a.as_std_path()).expect("ingot a url");
    let ingot_b_url = Url::from_directory_path(ingot_b.as_std_path()).expect("ingot b url");

    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(!had_diagnostics, "unexpected diagnostics");

    let deps = db.dependency_graph().dependency_urls(&db, &ingot_a_url);
    assert!(deps.contains(&ingot_b_url));
}

#[test]
fn resolves_workspace_member_by_version_string_local() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");
    let ingot_b = workspace_root.join("ingots/b");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "local-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a", version = "0.1.0" },
  { path = "ingots/b", name = "b", version = "0.1.0" },
]
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"

[dependencies]
b = "0.1.0"
"#,
    );
    write_file(&ingot_a.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &ingot_b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
"#,
    );
    write_file(&ingot_b.join("src/lib.fe"), "pub fn main() {}\n");

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let ingot_a_url = Url::from_directory_path(ingot_a.as_std_path()).expect("ingot a url");
    let ingot_b_url = Url::from_directory_path(ingot_b.as_std_path()).expect("ingot b url");

    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(!had_diagnostics, "unexpected diagnostics");

    let deps = db.dependency_graph().dependency_urls(&db, &ingot_a_url);
    assert!(deps.contains(&ingot_b_url));
}

#[test]
fn resolves_workspace_dependency_by_alias_local() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");
    let ingot_b = workspace_root.join("ingots/b");
    let util = workspace_root.join("vendor/util");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "local-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a", version = "0.1.0" },
  { path = "ingots/b", name = "b", version = "0.1.0" },
]

[dependencies]
util = { path = "vendor/util", name = "util", version = "0.1.0" }
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"

[dependencies]
b = true
util = true
"#,
    );
    write_file(&ingot_a.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &ingot_b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
"#,
    );
    write_file(&ingot_b.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &util.join("fe.toml"),
        r#"
[ingot]
name = "util"
version = "0.1.0"
"#,
    );
    write_file(&util.join("src/lib.fe"), "pub fn main() {}\n");

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let ingot_a_url = Url::from_directory_path(ingot_a.as_std_path()).expect("ingot a url");
    let ingot_b_url = Url::from_directory_path(ingot_b.as_std_path()).expect("ingot b url");
    let util_url = Url::from_directory_path(util.as_std_path()).expect("util url");

    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(!had_diagnostics, "unexpected diagnostics");

    let deps = db.dependency_graph().dependency_urls(&db, &ingot_a_url);
    assert!(deps.contains(&ingot_b_url));
    assert!(deps.contains(&util_url));
}

#[test]
fn rejects_workspace_with_duplicate_member_names() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let member_a = workspace_root.join("ingots/lib_v1");
    let member_b = workspace_root.join("ingots/lib_v2");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "duplicate-members"
version = "0.1.0"
members = [
  { path = "ingots/lib_v1", name = "lib" },
  { path = "ingots/lib_v2", name = "lib" },
]
"#,
    );

    write_file(
        &member_a.join("fe.toml"),
        r#"
[ingot]
name = "lib"
version = "0.1.0"
"#,
    );
    write_file(
        &member_a.join("src/lib.fe"),
        "pub fn add(a: u256, b: u256) -> u256 { a + b }\n",
    );

    write_file(
        &member_b.join("fe.toml"),
        r#"
[ingot]
name = "lib"
version = "0.2.0"
"#,
    );
    write_file(
        &member_b.join("src/lib.fe"),
        "pub fn add(a: u256, b: u256) -> u256 { a + b }\n",
    );

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(had_diagnostics, "expected duplicate member diagnostics");
}

#[test]
fn rejects_workspace_dependency_alias_conflicting_with_member_name() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");
    let ingot_b = workspace_root.join("ingots/b");
    let dep_b = workspace_root.join("vendor/dep_b");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "local-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a", version = "0.1.0" },
  { path = "ingots/b", name = "b", version = "0.1.0" },
]

[dependencies]
b = { path = "vendor/dep_b", name = "dep_b", version = "0.1.0" }
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"
"#,
    );
    write_file(&ingot_a.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &ingot_b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
"#,
    );
    write_file(&ingot_b.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &dep_b.join("fe.toml"),
        r#"
[ingot]
name = "dep_b"
version = "0.1.0"
"#,
    );
    write_file(&dep_b.join("src/lib.fe"), "pub fn main() {}\n");

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(had_diagnostics, "expected diagnostics");
}

#[test]
fn rejects_workspace_member_name_mismatch() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "mismatch-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a" },
]
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "not_a"
version = "0.1.0"
"#,
    );

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(had_diagnostics, "expected metadata mismatch diagnostics");
}

#[test]
fn rejects_workspace_member_version_mismatch() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "mismatch-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", version = "9.9.9" },
]
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"
"#,
    );

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let mut db = DriverDataBase::default();
    let had_diagnostics = init_workspace(&mut db, &workspace_url);
    assert!(had_diagnostics, "expected metadata mismatch diagnostics");
}

#[test]
fn resolves_remote_workspace_member_by_name() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_repo = root.join("remote_ws");
    let member_path = workspace_repo.join("ingots/core");

    fs::create_dir_all(workspace_repo.as_std_path()).unwrap();
    git(&workspace_repo, &["init"]);

    write_file(
        &workspace_repo.join("fe.toml"),
        r#"
name = "remote-workspace"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#,
    );
    write_file(
        &member_path.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&member_path.join("src/lib.fe"), "pub fn main() {}\n");
    write_file(&workspace_repo.join("outside.txt"), "outside\n");

    let rev = commit_all(&workspace_repo, "initial");
    let source_url = Url::from_directory_path(workspace_repo.as_std_path())
        .expect("repo url")
        .to_string();

    let cache_root = root.join("git-cache");
    fs::create_dir_all(cache_root.as_std_path()).unwrap();

    let local_root = root.join("consumer");
    let local_ingot = local_root.join("ingot");
    write_file(
        &local_ingot.join("fe.toml"),
        &format!(
            r#"
[ingot]
name = "consumer"
version = "0.1.0"

[dependencies]
core = {{ source = "{source_url}", rev = "{rev}", name = "core", version = "0.1.0" }}
"#
        ),
    );
    write_file(&local_ingot.join("src/lib.fe"), "pub fn main() {}\n");

    with_remote_cache_dir(&cache_root, || {
        let ingot_url = Url::from_directory_path(local_ingot.as_std_path()).expect("ingot url");
        let mut db = DriverDataBase::default();
        let had_diagnostics = init_ingot(&mut db, &ingot_url);
        assert!(!had_diagnostics, "unexpected diagnostics");

        let cache_root = remote_git_cache_dir().expect("cache dir");
        let git = GitResolver::new(cache_root);
        let description =
            GitDescription::new(Url::parse(&source_url).expect("source url"), rev.clone());
        let checkout_path = git.checkout_path(&description);
        assert!(
            checkout_path.join("outside.txt").is_file(),
            "expected full checkout to include repo-root files"
        );
        let member_url = Url::from_directory_path(checkout_path.join("ingots/core").as_std_path())
            .expect("member url");

        let deps = db.dependency_graph().dependency_urls(&db, &ingot_url);
        assert!(deps.contains(&member_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, member_url)
            .expect("expected member ingot");
        let has_source_files = ingot
            .files(&db)
            .iter()
            .any(|(_, file)| matches!(file.kind(&db), Some(IngotFileKind::Source)));
        assert!(
            has_source_files,
            "expected member ingot to load source files"
        );
    });
}

#[test]
fn resolves_remote_workspace_member_by_name_in_subdir() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_repo = root.join("remote_ws");
    let workspace_root = workspace_repo.join("workspace");
    let member_path = workspace_root.join("ingots/core");

    fs::create_dir_all(workspace_root.as_std_path()).unwrap();
    git(&workspace_repo, &["init"]);

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
name = "remote-workspace"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#,
    );
    write_file(
        &member_path.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&member_path.join("src/lib.fe"), "pub fn main() {}\n");
    write_file(&workspace_repo.join("outside.txt"), "outside\n");

    let rev = commit_all(&workspace_repo, "initial");
    let source_url = Url::from_directory_path(workspace_repo.as_std_path())
        .expect("repo url")
        .to_string();

    let cache_root = root.join("git-cache");
    fs::create_dir_all(cache_root.as_std_path()).unwrap();

    let local_root = root.join("consumer");
    let local_ingot = local_root.join("ingot");
    write_file(
        &local_ingot.join("fe.toml"),
        &format!(
            r#"
[ingot]
name = "consumer"
version = "0.1.0"

[dependencies]
core = {{ source = "{source_url}", rev = "{rev}", path = "workspace", name = "core", version = "0.1.0" }}
"#
        ),
    );
    write_file(&local_ingot.join("src/lib.fe"), "pub fn main() {}\n");

    with_remote_cache_dir(&cache_root, || {
        let ingot_url = Url::from_directory_path(local_ingot.as_std_path()).expect("ingot url");
        let mut db = DriverDataBase::default();
        let had_diagnostics = init_ingot(&mut db, &ingot_url);
        assert!(!had_diagnostics, "unexpected diagnostics");

        let cache_root = remote_git_cache_dir().expect("cache dir");
        let git = GitResolver::new(cache_root);
        let description =
            GitDescription::new(Url::parse(&source_url).expect("source url"), rev.clone());
        let checkout_path = git.checkout_path(&description);
        assert!(
            checkout_path.join("workspace/fe.toml").is_file(),
            "expected sparse checkout to include workspace config"
        );
        assert!(
            !checkout_path.join("outside.txt").is_file(),
            "expected sparse checkout to exclude repo-root files"
        );
        let member_url =
            Url::from_directory_path(checkout_path.join("workspace/ingots/core").as_std_path())
                .expect("member url");

        let deps = db.dependency_graph().dependency_urls(&db, &ingot_url);
        assert!(deps.contains(&member_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, member_url)
            .expect("expected member ingot");
        let has_source_files = ingot
            .files(&db)
            .iter()
            .any(|(_, file)| matches!(file.kind(&db), Some(IngotFileKind::Source)));
        assert!(
            has_source_files,
            "expected member ingot to load source files"
        );
    });
}

#[test]
fn resolves_remote_workspace_member_by_direct_path_with_workspace_dependencies() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_repo = root.join("remote_ws");
    let core_path = workspace_repo.join("ingots/core");
    let util_path = workspace_repo.join("ingots/util");

    fs::create_dir_all(workspace_repo.as_std_path()).unwrap();
    git(&workspace_repo, &["init"]);

    write_file(
        &workspace_repo.join("fe.toml"),
        r#"
name = "remote-workspace"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
  { path = "ingots/util", name = "util", version = "0.1.0" },
]
"#,
    );
    write_file(
        &core_path.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"

[dependencies]
util = true
"#,
    );
    write_file(&core_path.join("src/lib.fe"), "pub fn main() {}\n");
    write_file(
        &util_path.join("fe.toml"),
        r#"
[ingot]
name = "util"
version = "0.1.0"
"#,
    );
    write_file(&util_path.join("src/lib.fe"), "pub fn helper() {}\n");

    let rev = commit_all(&workspace_repo, "initial");
    let source_url = Url::from_directory_path(workspace_repo.as_std_path())
        .expect("repo url")
        .to_string();

    let cache_root = root.join("git-cache");
    fs::create_dir_all(cache_root.as_std_path()).unwrap();

    let local_root = root.join("consumer");
    let local_ingot = local_root.join("ingot");
    write_file(
        &local_ingot.join("fe.toml"),
        &format!(
            r#"
[ingot]
name = "consumer"
version = "0.1.0"

[dependencies]
core = {{ source = "{source_url}", rev = "{rev}", path = "ingots/core" }}
"#
        ),
    );
    write_file(&local_ingot.join("src/lib.fe"), "pub fn main() {}\n");

    with_remote_cache_dir(&cache_root, || {
        let ingot_url = Url::from_directory_path(local_ingot.as_std_path()).expect("ingot url");
        let mut db = DriverDataBase::default();
        let had_diagnostics = init_ingot(&mut db, &ingot_url);
        assert!(!had_diagnostics, "unexpected diagnostics");

        let cache_root = remote_git_cache_dir().expect("cache dir");
        let git = GitResolver::new(cache_root);
        let checkout_path = git.checkout_path(&GitDescription::new(
            Url::parse(&source_url).expect("source url"),
            rev.clone(),
        ));
        assert!(
            checkout_path.join("fe.toml").is_file(),
            "expected sparse checkout to preserve workspace config"
        );

        let core_url = Url::from_directory_path(checkout_path.join("ingots/core").as_std_path())
            .expect("core url");
        let util_url = Url::from_directory_path(checkout_path.join("ingots/util").as_std_path())
            .expect("util url");

        let consumer_deps = db.dependency_graph().dependency_urls(&db, &ingot_url);
        assert!(consumer_deps.contains(&core_url));

        let core_deps = db.dependency_graph().dependency_urls(&db, &core_url);
        assert!(core_deps.contains(&util_url));
    });
}

#[test]
fn resolves_remote_workspace_member_dependency_urls() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_repo = root.join("remote_ws");
    let member_path = workspace_repo.join("ingots/core");

    fs::create_dir_all(workspace_repo.as_std_path()).unwrap();
    git(&workspace_repo, &["init"]);

    write_file(
        &workspace_repo.join("fe.toml"),
        r#"
name = "remote-workspace"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#,
    );
    write_file(
        &member_path.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&member_path.join("src/lib.fe"), "pub fn main() {}\n");

    let rev = commit_all(&workspace_repo, "initial");
    let source_url = Url::from_directory_path(workspace_repo.as_std_path())
        .expect("repo url")
        .to_string();

    let cache_root = root.join("git-cache");
    fs::create_dir_all(cache_root.as_std_path()).unwrap();

    let local_root = root.join("consumer");
    let local_ingot = local_root.join("ingot");
    write_file(
        &local_ingot.join("fe.toml"),
        &format!(
            r#"
[ingot]
name = "consumer"
version = "0.1.0"

[dependencies]
remote_core = {{ source = "{source_url}", rev = "{rev}", name = "core", version = "0.1.0" }}
"#
        ),
    );
    write_file(&local_ingot.join("src/lib.fe"), "pub fn main() {}\n");

    with_remote_cache_dir(&cache_root, || {
        let ingot_url = Url::from_directory_path(local_ingot.as_std_path()).expect("ingot url");
        let mut db = DriverDataBase::default();
        let had_diagnostics = init_ingot(&mut db, &ingot_url);
        assert!(!had_diagnostics, "unexpected diagnostics");

        let cache_root = remote_git_cache_dir().expect("cache dir");
        let git = GitResolver::new(cache_root);
        let description =
            GitDescription::new(Url::parse(&source_url).expect("source url"), rev.clone());
        let checkout_path = git.checkout_path(&description);
        let member_url = Url::from_directory_path(checkout_path.join("ingots/core").as_std_path())
            .expect("member url");

        let ingot = db
            .workspace()
            .containing_ingot(&db, ingot_url.clone())
            .expect("expected consumer ingot");
        let deps = ingot.dependencies(&db);
        assert!(
            deps.iter()
                .any(|(name, url)| name == "remote_core" && url == &member_url)
        );
    });
}

#[test]
fn reports_workspace_dependency_without_selection() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let ingot_a = workspace_root.join("ingots/a");
    let ingot_b = workspace_root.join("ingots/b");

    write_file(
        &workspace_root.join("fe.toml"),
        r#"
name = "local-workspace"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a", version = "0.1.0" },
  { path = "ingots/b", name = "b", version = "0.1.0" },
]
"#,
    );

    write_file(
        &ingot_a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"

[dependencies]
workspace = { path = "../.." }
"#,
    );
    write_file(&ingot_a.join("src/lib.fe"), "pub fn main() {}\n");

    write_file(
        &ingot_b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
"#,
    );
    write_file(&ingot_b.join("src/lib.fe"), "pub fn main() {}\n");

    let ingot_a_url = Url::from_directory_path(ingot_a.as_std_path()).expect("ingot a url");
    let mut db = DriverDataBase::default();
    let had_diagnostics = init_ingot(&mut db, &ingot_a_url);
    assert!(had_diagnostics, "expected diagnostics");
}

/// Regression test: when a workspace member is added after initial workspace
/// resolution, re-initializing the workspace root should register the new
/// member so that other members can resolve dependencies on it.
#[test]
fn reinit_workspace_discovers_new_member() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let workspace_root = root.join("workspace");
    let counter_test = workspace_root.join("counter_test");
    let counter = workspace_root.join("counter");

    // Workspace declares both members, but only counter_test exists initially
    write_file(
        &workspace_root.join("fe.toml"),
        r#"
[workspace]
name = "getting-started"
version = "0.1.0"
members = ["counter_test", "counter"]
"#,
    );

    write_file(
        &counter_test.join("fe.toml"),
        r#"
[ingot]
name = "counter_test"
version = "0.1.0"

[dependencies]
counter = true
"#,
    );
    write_file(&counter_test.join("src/lib.fe"), "use counter::Counter\n");

    // counter directory does NOT exist yet

    let workspace_url =
        Url::from_directory_path(workspace_root.as_std_path()).expect("workspace url");
    let counter_test_url =
        Url::from_directory_path(counter_test.as_std_path()).expect("counter_test url");
    let counter_url = Url::from_directory_path(counter.as_std_path()).expect("counter url");

    // --- Phase 1: initial workspace resolution (counter missing) ---
    let mut db = DriverDataBase::default();
    let _had_diagnostics = init_workspace(&mut db, &workspace_url);

    // counter_test should be registered as workspace member
    let members = db
        .dependency_graph()
        .workspace_member_records(&db, &workspace_url);
    assert!(
        members.iter().any(|m| m.url == counter_test_url),
        "counter_test should be a workspace member"
    );
    // counter should NOT be a workspace member (directory didn't exist)
    assert!(
        !members.iter().any(|m| m.url == counter_url),
        "counter should not be a workspace member yet"
    );

    // counter_test's dependency graph should NOT contain counter
    let deps = db
        .dependency_graph()
        .dependency_urls(&db, &counter_test_url);
    assert!(
        !deps.contains(&counter_url),
        "counter_test should not depend on counter yet"
    );

    // --- Phase 2: create counter ingot on disk ---
    write_file(
        &counter.join("fe.toml"),
        r#"
[ingot]
name = "counter"
version = "0.1.0"
"#,
    );
    write_file(&counter.join("src/lib.fe"), "pub contract Counter {}\n");

    // --- Phase 3: re-init workspace (the fix) ---
    let _had_diagnostics = init_workspace(&mut db, &workspace_url);

    // counter should now be registered as workspace member
    let members = db
        .dependency_graph()
        .workspace_member_records(&db, &workspace_url);
    assert!(
        members.iter().any(|m| m.url == counter_url),
        "counter should now be a workspace member after re-init"
    );

    // counter_test should now have counter in its dependency graph
    let deps = db
        .dependency_graph()
        .dependency_urls(&db, &counter_test_url);
    assert!(
        deps.contains(&counter_url),
        "counter_test should now depend on counter after workspace re-init"
    );
}

/// A root whose directory does not exist, for example a manifest that an editor
/// opened before its directory was created, cannot be loaded. It is reported as
/// a failure and does not panic.
#[test]
fn init_ingot_reports_a_root_that_does_not_exist() {
    let temp = TempDir::new().unwrap();
    let missing = temp.path().canonicalize().unwrap().join("missing");
    let url = Url::from_directory_path(&missing).unwrap();

    let mut db = DriverDataBase::default();
    assert!(
        init_ingot(&mut db, &url),
        "loading a root that does not exist was not reported"
    );
}

struct WorkspaceHarness {
    _temp: TempDir,
    root: Utf8PathBuf,
}

impl WorkspaceHarness {
    fn new() -> Self {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        Self { _temp: temp, root }
    }

    fn path(&self, rel: &str) -> Utf8PathBuf {
        self.root.join(rel)
    }

    fn url(&self, rel: &str) -> Url {
        Url::from_directory_path(self.path(rel).as_std_path()).unwrap()
    }

    fn write_raw(&self, rel: &str, content: &str) {
        write_file(&self.path(rel), content);
    }

    fn remove(&self, rel: &str) {
        fs::remove_file(self.path(rel).as_std_path()).unwrap();
    }

    fn write_manifest(&self, rel: &str, toml: &str) -> Url {
        self.write_raw(&format!("{rel}/fe.toml"), toml);
        self.url(rel)
    }

    fn update_manifest(&self, db: &mut DriverDataBase, rel: &str, toml: &str) {
        self.write_raw(&format!("{rel}/fe.toml"), toml);
        db.workspace()
            .update(db, self.url(rel).join("fe.toml").unwrap(), toml.to_string());
    }

    fn write_workspace(
        &self,
        rel: &str,
        name: &str,
        members: &[&str],
        default_members: Option<&[&str]>,
    ) -> Url {
        let format_list = |items: &[&str]| {
            items
                .iter()
                .map(|m| format!("\"{m}\""))
                .collect::<Vec<_>>()
                .join(", ")
        };
        let mut toml = format!(
            "[workspace]\nname = \"{name}\"\nversion = \"0.1.0\"\nmembers = [{}]\n",
            format_list(members)
        );
        if let Some(defaults) = default_members {
            toml.push_str(&format!("default-members = [{}]\n", format_list(defaults)));
        }
        self.write_manifest(rel, &toml)
    }

    fn write_ingot(&self, rel: &str, name: &str, deps: &str) -> Url {
        let mut toml = format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
        if !deps.is_empty() {
            toml.push_str("\n[dependencies]\n");
            toml.push_str(deps);
            toml.push('\n');
        }
        self.write_raw(&format!("{rel}/fe.toml"), &toml);
        self.write_raw(&format!("{rel}/src/lib.fe"), "pub fn entry() {}\n");
        self.url(rel)
    }

    fn builtin_std_url() -> Url {
        Url::parse(BUILTIN_STD_BASE_URL).unwrap()
    }

    fn dep_url(db: &DriverDataBase, ingot_url: &Url, alias: &str) -> Option<Url> {
        ingot_url
            .ingot(db)
            .expect("ingot should be indexed")
            .dependencies(db)
            .iter()
            .find(|(a, _)| a == alias)
            .map(|(_, url)| url.clone())
    }
}

#[test]
fn direct_builtin_member_validates_explicit_workspace_version() {
    let h = WorkspaceHarness::new();
    let mismatched_ws = h.write_manifest(
        "mismatched",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/core\", name = \"core\", version = \"0.2.0\" },\n]\n",
    );
    let mismatched_core = h.write_ingot("mismatched/ingots/core", "core", "");

    let mut db = DriverDataBase::default();
    assert!(init_ingot(&mut db, &mismatched_core));
    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &mismatched_ws)
            .is_empty()
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &mismatched_ws, "core"),
        None
    );
    assert!(!is_authorized_builtin_library(
        &db,
        mismatched_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));

    let matching_ws = h.write_manifest(
        "matching",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/core\", name = \"core\", version = \"0.1.0\" },\n]\n",
    );
    let matching_core = h.write_ingot("matching/ingots/core", "core", "");

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &matching_core));
    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &matching_ws)
            .iter()
            .any(|r| r.url == matching_core)
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &matching_ws, "core"),
        Some(matching_core.clone())
    );
    assert!(is_authorized_builtin_library(
        &db,
        matching_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));
}

#[test]
fn direct_builtin_member_rejects_versionless_manifest_and_revokes_stale_authority() {
    let h = WorkspaceHarness::new();
    let inherited_ws = h.write_manifest(
        "versionless_member",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/core\", name = \"core\", version = \"0.1.0\" },\n]\n",
    );
    let inherited_core = h.write_manifest(
        "versionless_member/ingots/core",
        "[ingot]\nname = \"core\"\n",
    );
    h.write_raw(
        "versionless_member/ingots/core/src/lib.fe",
        "pub fn helper() {}\n",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &inherited_core));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &inherited_ws)
            .iter()
            .any(|r| r.url == inherited_core)
    );
    assert!(!is_authorized_builtin_library(
        &db,
        inherited_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));

    let single_ws_toml = "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/core\", name = \"core\", version = \"0.1.0\" },\n]\n";
    let warm_ws = h.write_manifest("warm_revocation", single_ws_toml);
    let warm_core = h.write_ingot("warm_revocation/ingots/core", "core", "");

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &warm_core));
    assert!(is_authorized_builtin_library(
        &db,
        warm_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));

    // Adding a duplicate reserved `core` member and checking only `core2` revokes authority.
    let warm_core2 = h.write_ingot("warm_revocation/ingots/core2", "core", "");
    h.update_manifest(
        &mut db,
        "warm_revocation",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/core\", name = \"core\", version = \"0.1.0\" },\n  { path = \"ingots/core2\", name = \"core\", version = \"0.1.0\" },\n]\n",
    );
    assert!(!init_ingot(&mut db, &warm_core2));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &warm_ws, "core"),
        None
    );
    assert!(!is_authorized_builtin_library(
        &db,
        warm_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));
    assert!(!is_authorized_builtin_library(
        &db,
        warm_core2.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));

    // Restoring uniqueness restores builtin authority.
    h.update_manifest(&mut db, "warm_revocation", single_ws_toml);
    assert!(!init_ingot(&mut db, &warm_core));
    assert!(is_authorized_builtin_library(
        &db,
        warm_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));

    // Changing the member's declared version revokes authority.
    h.update_manifest(
        &mut db,
        "warm_revocation/ingots/core",
        "[ingot]\nname = \"core\"\nversion = \"0.2.0\"\n",
    );
    assert!(init_ingot(&mut db, &warm_core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &warm_ws, "core"),
        None
    );
    assert!(!is_authorized_builtin_library(
        &db,
        warm_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));
}

#[test]
fn default_members_workspace_authorizes_non_default_builtin_without_selecting_it() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace("ws", "ws", &["ingots/*"], Some(&["ingots/app"]));
    let app = h.write_ingot("ws/ingots/app", "app", "std = { path = \"../std\" }");
    let std = h.write_ingot("ws/ingots/std", "std", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    let members = db.dependency_graph().workspace_member_records(&db, &ws);
    assert_eq!(members.len(), 1);
    assert_eq!(members[0].url, app);
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        Some(std.clone())
    );
    assert!(is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&std)
    );
}

#[test]
fn non_default_builtin_grants_apply_only_to_members_that_resolve_it() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/*"],
        Some(&["ingots/app_a", "ingots/app_b"]),
    );
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app_a = h.write_ingot(
        "ws/ingots/app_a",
        "app_a",
        "std = { path = \"../std\" }\next = { path = \"../../../ext\" }",
    );
    let app_b = h.write_ingot(
        "ws/ingots/app_b",
        "app_b",
        "ext = { path = \"../../../ext\" }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    let members = db.dependency_graph().workspace_member_records(&db, &ws);
    assert_eq!(members.len(), 2);
    assert!(members.iter().any(|r| r.url == app_a));
    assert!(members.iter().any(|r| r.url == app_b));
    assert!(!members.iter().any(|r| r.url == std));
    assert!(is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));

    let app_a_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_a);
    assert!(app_a_trusted.contains(&std) && app_a_trusted.contains(&ext));
    let app_b_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_b);
    assert!(!app_b_trusted.contains(&std) && !app_b_trusted.contains(&ext));
}

#[test]
fn reinit_workspace_refreshes_selected_members_and_revokes_implicit_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/*"], None);
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app_a = h.write_ingot(
        "ws/ingots/app_a",
        "app_a",
        "std = { path = \"../std\" }\next = { path = \"../../../ext\" }",
    );
    let app_b = h.write_ingot(
        "ws/ingots/app_b",
        "app_b",
        "ext = { path = \"../../../ext\" }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app_b)
            .contains(&ext)
    );

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/*\"]\ndefault-members = [\"ingots/app_a\", \"ingots/app_b\"]\n",
    );
    assert!(!init_workspace(&mut db, &ws));

    let members = db.dependency_graph().workspace_member_records(&db, &ws);
    assert_eq!(members.len(), 2);
    assert!(!members.iter().any(|r| r.url == std));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        Some(std.clone())
    );
    let app_a_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_a);
    assert!(app_a_trusted.contains(&std) && app_a_trusted.contains(&ext));
    let app_b_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_b);
    assert!(!app_b_trusted.contains(&std) && !app_b_trusted.contains(&ext));
}

#[test]
fn reinit_workspace_revokes_removed_member_membership_and_same_workspace_trust() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/sib", "ingots/non_default"],
        Some(&["ingots/app", "ingots/sib"]),
    );
    let app = h.write_ingot(
        "ws/ingots/app",
        "app",
        "sib = { path = \"../sib\" }\nnon_default = { path = \"../non_default\" }",
    );
    let sib = h.write_ingot("ws/ingots/sib", "sib", "");
    let non_default = h.write_ingot("ws/ingots/non_default", "non_default", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    let initial = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(initial.contains(&sib) && initial.contains(&non_default));

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/non_default\"]\ndefault-members = [\"ingots/app\"]\n",
    );
    assert!(!init_workspace(&mut db, &ws));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &sib),
        None
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &non_default),
        Some(ws)
    );
    let refreshed = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(!refreshed.contains(&sib) && refreshed.contains(&non_default));
}

#[test]
fn reinit_ingot_at_former_workspace_root_restores_trust_root() {
    let h = WorkspaceHarness::new();
    let dir = h.write_workspace("dir", "ws", &["ingots/app"], None);
    let app = h.write_ingot("dir/ingots/app", "app", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &dir));
    assert!(db.dependency_graph().is_workspace_root(&db, &dir));
    assert!(!db.dependency_graph().is_trust_root(&db, &dir));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &app),
        Some(dir.clone())
    );

    h.write_raw("dir/src/lib.fe", "pub fn converted() {}\n");
    h.update_manifest(
        &mut db,
        "dir",
        "[ingot]\nname = \"converted\"\nversion = \"0.1.0\"\n",
    );

    assert!(!init_ingot(&mut db, &dir));
    assert!(!db.dependency_graph().is_workspace_root(&db, &dir));
    assert!(db.dependency_graph().is_trust_root(&db, &dir));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &app),
        None
    );
    assert!(
        db.dependency_graph()
            .direct_dependencies(&db, &dir)
            .is_empty()
    );
}

#[test]
fn reinit_workspace_member_removing_std_override_restores_implicit_workspace_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let custom_std = h.write_ingot("custom_std", "std", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/std", "ingots/app"], None);
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot(
        "ws/ingots/app",
        "app",
        "std = { path = \"../../../custom_std\" }\next = { path = \"../../../ext\" }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    let initial = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(!initial.contains(&std) && !initial.contains(&ext));

    h.update_manifest(
        &mut db,
        "ws/ingots/app",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\next = { path = \"../../../ext\" }\n",
    );
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        !db.dependency_graph()
            .direct_dependencies(&db, &app)
            .iter()
            .any(|(_, url)| *url == custom_std)
    );
    let restored = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(restored.contains(&std) && restored.contains(&ext));
    let reachable = db.dependency_graph().reachable_ingots_for(&db, &app);
    assert!(reachable.contains(&std) && reachable.contains(&ext));
}

#[test]
fn direct_member_reinit_refreshes_workspace_default_members_and_revokes_implicit_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let initial_ws = "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/*\"]\n";
    let ws = h.write_manifest("ws", initial_ws);
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/*\"]\ndefault-members = [\"ingots/app\"]\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .len(),
        1
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&std)
    );
    assert!(
        !db.dependency_graph()
            .reachable_ingots_for(&db, &app)
            .contains(&std)
    );

    h.update_manifest(&mut db, "ws", initial_ws);
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .len(),
        2
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_init_of_removed_workspace_std_clears_previous_workspace_selection() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/app", "ingots/std"], None);
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\"]\n",
    );
    assert!(!init_ingot(&mut db, &std));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &std),
        None
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_member_reinit_loads_previously_unloaded_std_when_default_members_lifted() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/*"], Some(&["ingots/app"]));
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");
    let std_lib_url = std.join("src/lib.fe").unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(db.workspace().get(&db, &std_lib_url).is_none());

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/*\"]\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert!(db.workspace().get(&db, &std_lib_url).is_some());
    assert!(std.ingot(&db).unwrap().root_file(&db).is_ok());
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn nested_workspace_move_reconciles_previous_workspace_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let outer = h.write_workspace("outer", "outer", &["ingots/app", "nested/std"], None);
    let app = h.write_ingot(
        "outer/ingots/app",
        "app",
        "ext = { path = \"../../../ext\" }",
    );
    let std = h.write_ingot(
        "outer/nested/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );

    let nested = h.write_workspace("outer/nested", "nested", &["std"], None);
    assert!(!init_ingot(&mut db, &std));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &std),
        Some(nested)
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_member_reinit_refreshes_revoked_allow_unsafe_on_selected_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/app", "ingots/std"], None);
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );

    h.update_manifest(
        &mut db,
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\next = { path = \"../../../ext\" }\n",
    );
    assert!(!init_ingot(&mut db, &app));
    let refreshed = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(refreshed.contains(&std) && !refreshed.contains(&ext));
}

#[test]
fn direct_member_reinit_reports_cycle_through_newly_selected_implicit_std() {
    let h = WorkspaceHarness::new();
    let cyc_a = h.write_ingot("cyc_a", "cyc_a", "cyc_b = { path = \"../cyc_b\" }");
    let cyc_b = h.write_ingot("cyc_b", "cyc_b", "cyc_a = { path = \"../cyc_a\" }");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/std"],
        Some(&["ingots/app"]),
    );
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "cyc_a = { path = \"../../../cyc_a\" }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/std\"]\n",
    );
    assert!(init_ingot(&mut db, &app));
    let cyclic = db.dependency_graph().cyclic_subgraph(&db);
    let urls: HashSet<Url> = cyclic.node_indices().map(|i| cyclic[i].clone()).collect();
    assert!(
        urls.contains(&app)
            && urls.contains(&std)
            && urls.contains(&cyc_a)
            && urls.contains(&cyc_b)
    );
}

#[test]
fn direct_member_reinit_of_app_reconciles_nested_workspace_move_of_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let outer = h.write_workspace("outer", "outer", &["ingots/app", "nested/std"], None);
    let app = h.write_ingot(
        "outer/ingots/app",
        "app",
        "ext = { path = \"../../../ext\" }",
    );
    let std = h.write_ingot(
        "outer/nested/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer));

    let nested = h.write_workspace("outer/nested", "nested", &["std"], None);
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &std),
        Some(nested)
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_member_reinit_refreshes_updated_explicit_std_metadata() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_manifest(
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\", version = \"0.1.0\" },\n  { path = \"ingots/std\", name = \"std\", version = \"0.1.0\" },\n]\n",
    );
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\", version = \"0.1.0\" },\n  { path = \"ingots/std\", name = \"std\", version = \"0.2.0\" },\n]\n",
    );
    h.update_manifest(
        &mut db,
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.2.0\"\n\n[dependencies]\next = { path = \"../../../ext\", allow_unsafe = true }\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &std),
        Some((
            "std".into(),
            common::ingot::Version::parse("0.2.0").unwrap()
        ))
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_member_reinit_clears_dropped_explicit_std_metadata() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_manifest(
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\", version = \"0.1.0\" },\n  { path = \"ingots/std\", name = \"std\", version = \"0.1.0\" },\n]\n",
    );
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/std\"]\n",
    );
    h.update_manifest(
        &mut db,
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.2.0\"\n\n[dependencies]\next = { path = \"../../../ext\", allow_unsafe = true }\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &std),
        None
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_member_reinit_preserves_implicit_std_on_unrelated_sibling_metadata_error() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_manifest(
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\", version = \"0.1.0\" },\n  { path = \"ingots/std\", name = \"std\", version = \"0.1.0\" },\n  { path = \"ingots/sib\", name = \"sib\", version = \"0.1.0\" },\n]\n",
    );
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");
    let sib = h.write_ingot("ws/ingots/sib", "sib", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    h.update_manifest(
        &mut db,
        "ws/ingots/sib",
        "[ingot]\nname = \"sib\"\nversion = \"0.2.0\"\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        Some(std)
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .iter()
            .any(|r| r.url == sib)
    );
}

#[test]
fn removing_unselected_default_member_clears_expected_member_metadata() {
    let h = WorkspaceHarness::new();
    let ws = h.write_manifest(
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\", version = \"0.1.0\" },\n  { path = \"ingots/other\", name = \"other\", version = \"0.1.0\" },\n]\ndefault-members = [\"ingots/app\"]\n",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "");
    let other = h.write_ingot("ws/ingots/other", "other", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &other)
            .is_some()
    );

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\", version = \"0.1.0\" },\n]\n",
    );
    h.update_manifest(
        &mut db,
        "ws/ingots/other",
        "[ingot]\nname = \"other\"\nversion = \"0.2.0\"\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &other),
        None
    );
    assert!(!init_ingot(&mut db, &other));
}

#[test]
fn direct_member_reinit_with_std_override_does_not_publish_unresolved_workspace_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let _custom_std = h.write_ingot("custom_std", "std", "");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/lib", "ingots/std"],
        Some(&["ingots/app", "ingots/lib"]),
    );
    let app = h.write_ingot(
        "ws/ingots/app",
        "app",
        "std = { path = \"../../../custom_std\" }",
    );
    let lib = h.write_ingot("ws/ingots/lib", "lib", "ext = { path = \"../../../ext\" }");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let std_lib_url = std.join("src/lib.fe").unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(db.workspace().get(&db, &std_lib_url).is_none());

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/lib\", \"ingots/std\"]\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &lib, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );

    assert!(!init_ingot(&mut db, &lib));
    assert!(db.workspace().get(&db, &std_lib_url).is_some());
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &lib, "std"),
        Some(std.clone())
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &lib)
            .contains(&ext)
    );
}

#[test]
fn cold_direct_member_init_discovers_selected_workspace_std_and_grants() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let _ws = h.write_workspace("ws", "ws", &["ingots/app", "ingots/std"], None);
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );
    assert!(std.ingot(&db).unwrap().root_file(&db).is_ok());
    let trusted = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(trusted.contains(&std) && trusted.contains(&ext));
}

#[test]
fn reselecting_modified_std_while_rechecking_overriding_app_does_not_republish_stale_grants() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let _custom_std = h.write_ingot("custom_std", "std", "");
    let all_ws = "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/lib\", \"ingots/std\"]\n";
    let ws = h.write_manifest("ws", all_ws);
    let app = h.write_ingot(
        "ws/ingots/app",
        "app",
        "std = { path = \"../../../custom_std\" }",
    );
    let lib = h.write_ingot("ws/ingots/lib", "lib", "ext = { path = \"../../../ext\" }");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &lib)
            .contains(&ext)
    );

    h.update_manifest(
        &mut db,
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/lib\", \"ingots/std\"]\ndefault-members = [\"ingots/app\", \"ingots/lib\"]\n",
    );
    assert!(!init_ingot(&mut db, &app));

    h.update_manifest(
        &mut db,
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\next = { path = \"../../../ext\" }\n",
    );
    h.update_manifest(&mut db, "ws", all_ws);
    assert!(!init_ingot(&mut db, &app));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .iter()
            .any(|r| r.url == std)
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &lib)
            .contains(&ext)
    );

    assert!(!init_ingot(&mut db, &lib));
    let final_trusted = db.dependency_graph().trusted_ingots_for(&db, &lib);
    assert!(final_trusted.contains(&std) && !final_trusted.contains(&ext));
}

#[test]
fn direct_init_of_non_default_core_skips_selected_workspace_std() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/core", "ingots/std"],
        Some(&["ingots/std"]),
    );
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "missing = { path = \"../does_not_exist\" }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &core));
    assert!(!db.dependency_graph().contains_url(&db, &std));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "core"),
        Some(core)
    );
}

#[test]
fn direct_member_reinit_rediscovers_std_after_nested_workspace_removed() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let outer = h.write_workspace("outer", "outer", &["ingots/app", "nested/std"], None);
    let app = h.write_ingot(
        "outer/ingots/app",
        "app",
        "ext = { path = \"../../../ext\" }",
    );
    let std = h.write_ingot(
        "outer/nested/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer));

    let nested = h.write_workspace("outer/nested", "nested", &["std"], None);
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &std),
        Some(nested)
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );

    h.remove("outer/nested/fe.toml");
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &std),
        Some(outer.clone())
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer, "std"),
        Some(std.clone())
    );
    assert_eq!(WorkspaceHarness::dep_url(&db, &app, "std"), Some(std));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn init_workspace_reconciles_moved_nested_std_from_outer_selection() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let outer = h.write_workspace("outer", "outer", &["ingots/app", "nested/std"], None);
    let app = h.write_ingot(
        "outer/ingots/app",
        "app",
        "ext = { path = \"../../../ext\" }",
    );
    let std = h.write_ingot(
        "outer/nested/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let nested = h.write_workspace("outer/nested", "nested", &["std"], None);

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &std),
        Some(nested)
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn deleting_workspace_manifest_revokes_membership_same_workspace_trust_and_implicit_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/sib", "ingots/std"],
        None,
    );
    let app = h.write_ingot(
        "ws/ingots/app",
        "app",
        "sib = { path = \"../sib\" }\next = { path = \"../../../ext\" }",
    );
    let sib = h.write_ingot("ws/ingots/sib", "sib", "");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&sib)
    );

    h.remove("ws/fe.toml");
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &app),
        None
    );
    assert!(!db.dependency_graph().is_workspace_root(&db, &ws));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    let trusted = db.dependency_graph().trusted_ingots_for(&db, &app);
    assert!(
        trusted.contains(&app)
            && !trusted.contains(&sib)
            && !trusted.contains(&std)
            && !trusted.contains(&ext)
    );
}

#[test]
fn deleting_selected_std_manifest_does_not_republish_stale_builtin() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/app", "ingots/std"], None);
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));

    h.remove("ws/ingots/std/fe.toml");
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .iter()
            .any(|r| r.url == std)
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_member_reinit_revokes_std_when_sibling_renamed_to_std_on_disk() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/std", "ingots/other"],
        None,
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let _other = h.write_ingot("ws/ingots/other", "other", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );

    // Rename `other` to `std` on disk without updating `db.workspace()` directly.
    h.write_manifest(
        "ws/ingots/other",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
    );
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert!(!is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn dependency_workspace_implicit_std_is_independent_of_init_order() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let app = h.write_ingot(
        "app",
        "app",
        "dep_lib = { path = \"../dep_ws/ingots/dep_lib\", allow_unsafe = true }",
    );
    let dep_ws = h.write_workspace("dep_ws", "dep_ws", &["ingots/dep_lib", "ingots/std"], None);
    let dep_lib = h.write_ingot("dep_ws/ingots/dep_lib", "dep_lib", "");
    let dep_std = h.write_ingot(
        "dep_ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    // Cold DB: only `app` is initialized. `dep_ws` is unchecked, yet `dep_lib`
    // resolves its own workspace `std` identically to a warm DB, while `dep_std`
    // does NOT receive builtin authority or trust from `app`.
    let mut cold_db = DriverDataBase::default();
    assert!(!init_ingot(&mut cold_db, &app));
    assert!(
        !cold_db
            .dependency_graph()
            .is_checked_workspace(&cold_db, &dep_ws)
    );
    assert!(!is_authorized_builtin_library(
        &cold_db,
        dep_std.ingot(&cold_db).unwrap(),
        BuiltinLibrary::Std
    ));
    assert_eq!(
        WorkspaceHarness::dep_url(&cold_db, &dep_lib, "std"),
        Some(dep_std.clone())
    );
    assert!(
        cold_db
            .dependency_graph()
            .reachable_ingots_for(&cold_db, &app)
            .contains(&dep_std)
    );
    assert!(
        !cold_db
            .dependency_graph()
            .trusted_ingots_for(&cold_db, &app)
            .contains(&dep_std)
    );
    assert!(
        !cold_db
            .dependency_graph()
            .trusted_ingots_for(&cold_db, &app)
            .contains(&ext)
    );

    // Warm DB: `dep_ws` is initialized first, then `app`. Dependency selection
    // and trust for `app` are identical, while `dep_std` gains builtin authority
    // because `dep_ws` itself is checked.
    let mut warm_db = DriverDataBase::default();
    assert!(!init_workspace(&mut warm_db, &dep_ws));
    assert!(!init_ingot(&mut warm_db, &app));
    assert!(
        warm_db
            .dependency_graph()
            .is_checked_workspace(&warm_db, &dep_ws)
    );
    assert!(is_authorized_builtin_library(
        &warm_db,
        dep_std.ingot(&warm_db).unwrap(),
        BuiltinLibrary::Std
    ));
    assert_eq!(
        WorkspaceHarness::dep_url(&warm_db, &dep_lib, "std"),
        Some(dep_std.clone())
    );
    assert_eq!(
        cold_db
            .dependency_graph()
            .reachable_ingots_for(&cold_db, &app),
        warm_db
            .dependency_graph()
            .reachable_ingots_for(&warm_db, &app)
    );
    assert_eq!(
        cold_db
            .dependency_graph()
            .trusted_ingots_for(&cold_db, &app),
        warm_db
            .dependency_graph()
            .trusted_ingots_for(&warm_db, &app)
    );
}

#[test]
fn direct_core_reinit_preserves_selected_workspace_std_when_unchanged() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/core", "ingots/std"],
        None,
    );
    let app = h.write_ingot("ws/ingots/app", "app", "ext = { path = \"../../../ext\" }");
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(!init_ingot(&mut db, &core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        Some(std.clone())
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(std.clone())
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );

    let mut fresh_db = DriverDataBase::default();
    let discovered = fe_driver::discover_and_init(&mut fresh_db, &ws);
    assert!(discovered.ingot_urls.contains(&ws));
    assert!(discovered.ingot_urls.contains(&app));
    assert!(discovered.ingot_urls.contains(&core));
    assert!(discovered.ingot_urls.contains(&std));
    assert_eq!(
        WorkspaceHarness::dep_url(&fresh_db, &app, "core"),
        Some(core)
    );
    assert_eq!(WorkspaceHarness::dep_url(&fresh_db, &app, "std"), Some(std));
    assert!(
        fresh_db
            .dependency_graph()
            .trusted_ingots_for(&fresh_db, &app)
            .contains(&ext)
    );
}

#[test]
fn direct_core_reinit_revokes_std_authority_when_std_manifest_changes() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace("ws", "ws", &["ingots/core", "ingots/std"], None);
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_ingot("ws/ingots/std", "std", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));

    // Modify `std`'s manifest on disk and reinitialize only `core`. Because `std`
    // was not re-resolved against its updated manifest, its stale builtin
    // authorization must be revoked.
    h.write_manifest(
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\nmissing = { path = \"../does_not_exist\" }\n",
    );
    assert!(!init_ingot(&mut db, &core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert!(!is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));
}

#[test]
fn nested_workspace_std_with_missing_dep_is_not_resolved_by_outer_app() {
    let h = WorkspaceHarness::new();
    let outer = h.write_workspace("outer", "outer", &["ingots/app", "nested/std"], None);
    let app = h.write_ingot("outer/ingots/app", "app", "");
    let _nested = h.write_workspace("outer/nested", "nested", &["std"], None);
    let _std = h.write_ingot(
        "outer/nested/std",
        "std",
        "missing = { path = \"../does_not_exist\" }",
    );

    let mut cold_db = DriverDataBase::default();
    assert!(!init_ingot(&mut cold_db, &app));
    assert_eq!(
        cold_db
            .dependency_graph()
            .workspace_builtin_member(&cold_db, &outer, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&cold_db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );

    let warm_outer = h.write_workspace(
        "warm_outer",
        "warm_outer",
        &["ingots/app", "nested/std"],
        None,
    );
    let warm_app = h.write_ingot("warm_outer/ingots/app", "app", "");
    let warm_std = h.write_ingot("warm_outer/nested/std", "std", "");

    let mut warm_db = DriverDataBase::default();
    assert!(!init_workspace(&mut warm_db, &warm_outer));
    assert_eq!(
        warm_db
            .dependency_graph()
            .workspace_builtin_member(&warm_db, &warm_outer, "std"),
        Some(warm_std)
    );

    let _warm_nested = h.write_workspace("warm_outer/nested", "warm_nested", &["std"], None);
    h.write_manifest(
        "warm_outer/nested/std",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\nmissing = { path = \"../does_not_exist\" }\n",
    );
    assert!(!init_ingot(&mut warm_db, &warm_app));
    assert_eq!(
        warm_db
            .dependency_graph()
            .workspace_builtin_member(&warm_db, &warm_outer, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&warm_db, &warm_app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
}

#[test]
fn implicit_std_with_unresolved_dependency_is_not_published_or_cached() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/core", "ingots/std"],
        None,
    );
    let app = h.write_ingot("ws/ingots/app", "app", "");
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "missing = { path = \"../does_not_exist\" }",
    );

    let mut db = DriverDataBase::default();
    assert!(init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .iter()
            .any(|r| r.url == std)
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );

    assert!(!init_ingot(&mut db, &core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
}

#[test]
fn workspace_with_manifest_diagnostics_does_not_resolve_ineligible_std() {
    let h = WorkspaceHarness::new();
    let ws = h.write_manifest(
        "ws",
        "[workspace]\nname = \"ws\"\nversion = \"not-a-semver\"\nmembers = [\"ingots/app\", \"ingots/std\"]\n",
    );
    let app = h.write_ingot("ws/ingots/app", "app", "");
    let _std = h.write_ingot(
        "ws/ingots/std",
        "std",
        "missing = { path = \"../does_not_exist\" }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
}

#[test]
fn init_workspace_with_broken_std_dependency_does_not_publish_or_cache_std() {
    let h = WorkspaceHarness::new();
    let _mid = h.write_ingot("mid", "mid", "missing = { path = \"../does_not_exist\" }");
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/core", "ingots/std"],
        None,
    );
    let app = h.write_ingot("ws/ingots/app", "app", "");
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_ingot("ws/ingots/std", "std", "mid = { path = \"../../../mid\" }");

    let mut db = DriverDataBase::default();
    assert!(init_workspace(&mut db, &ws));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    let members = db.dependency_graph().workspace_member_records(&db, &ws);
    assert!(members.iter().any(|r| r.url == app));
    assert!(members.iter().any(|r| r.url == core));
    assert!(!members.iter().any(|r| r.url == std));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "core"),
        Some(core.clone())
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );

    assert!(!init_ingot(&mut db, &core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
}

#[test]
fn outer_std_remains_selected_when_nested_workspace_claims_second_std() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let outer = h.write_workspace(
        "outer",
        "outer",
        &["ingots/app", "ingots/std", "nested/std"],
        None,
    );
    let app = h.write_ingot("outer/ingots/app", "app", "");
    let outer_std = h.write_ingot(
        "outer/ingots/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );
    let nested = h.write_workspace("outer/nested", "nested", &["std"], None);
    let nested_std = h.write_ingot("outer/nested/std", "std", "");

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer, "std"),
        Some(outer_std.clone())
    );
    assert!(is_authorized_builtin_library(
        &db,
        outer_std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(outer_std.clone())
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );

    let mut ws_db = DriverDataBase::default();
    assert!(!init_workspace(&mut ws_db, &outer));
    assert_eq!(
        ws_db
            .dependency_graph()
            .workspace_builtin_member(&ws_db, &outer, "std"),
        Some(outer_std.clone())
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&ws_db, &app, "std"),
        Some(outer_std)
    );
    assert_eq!(
        ws_db
            .dependency_graph()
            .workspace_root_for_member(&ws_db, &nested_std),
        Some(nested)
    );
}

#[test]
fn unsaved_manifest_update_is_preserved_during_init_ingot() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let ws = h.write_workspace("ws", "ws", &["ingots/app"], None);
    let initial_app = "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\next = { path = \"../../../ext\" }\n";
    let app = h.write_manifest("ws/ingots/app", initial_app);
    h.write_raw("ws/ingots/app/src/lib.fe", "pub fn entry() {}\n");
    let app_fe_toml = app.join("fe.toml").unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );

    let unsaved_app = "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\next = { path = \"../../../ext\", allow_unsafe = true }\n";
    db.workspace()
        .update(&mut db, app_fe_toml.clone(), unsaved_app.to_string());
    assert!(db.workspace().is_explicitly_updated(&db, &app_fe_toml));

    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.workspace()
            .get(&db, &app_fe_toml)
            .unwrap()
            .text(&db)
            .as_str(),
        unsaved_app
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );

    h.write_raw("ws/ingots/app/fe.toml", unsaved_app);
    assert!(!init_ingot(&mut db, &app));
    assert!(!db.workspace().is_explicitly_updated(&db, &app_fe_toml));

    h.write_raw("ws/ingots/app/fe.toml", initial_app);
    assert!(!init_ingot(&mut db, &app));
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&ext)
    );
}

#[test]
fn unsaved_workspace_manifest_removal_excludes_dependency_from_same_workspace_trust() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace("ws", "ws", &["ingots/app", "ingots/sib"], None);
    let app = h.write_ingot("ws/ingots/app", "app", "sib = { path = \"../sib\" }");
    let sib = h.write_ingot("ws/ingots/sib", "sib", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&sib)
    );

    // Unsaved edit removes `sib` from `ws/fe.toml` while disk still lists `sib`.
    let unsaved_ws =
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\"]\n";
    db.workspace()
        .update(&mut db, ws.join("fe.toml").unwrap(), unsaved_ws.to_string());

    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &sib),
        None
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&sib),
        "unsaved workspace member removal must not be undone when resolving the path dependency"
    );
}

#[test]
fn nested_workspace_member_init_claims_std_from_cached_outer_owner() {
    let h = WorkspaceHarness::new();
    let ext = h.write_ingot("ext", "ext", "");
    let outer = h.write_workspace("outer", "outer", &["ingots/app", "nested/std"], None);
    let _app = h.write_ingot("outer/ingots/app", "app", "");
    let nested_std = h.write_ingot(
        "outer/nested/std",
        "std",
        "ext = { path = \"../../../ext\", allow_unsafe = true }",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &nested_std),
        Some(outer.clone())
    );

    let nested = h.write_workspace("outer/nested", "nested", &["app", "std"], None);
    let nested_app = h.write_ingot(
        "outer/nested/app",
        "app",
        "ext = { path = \"../../../ext\" }",
    );

    assert!(!init_ingot(&mut db, &nested_app));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &nested_std),
        Some(nested.clone())
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &nested, "std"),
        Some(nested_std.clone())
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &nested_app, "std"),
        Some(nested_std)
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &nested_app)
            .contains(&ext)
    );
}

#[test]
fn implicit_std_missing_src_dir_is_not_published_or_cached() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/app", "ingots/core", "ingots/std"],
        None,
    );
    let app = h.write_ingot("ws/ingots/app", "app", "");
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_manifest(
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
    );

    let mut db = DriverDataBase::default();
    assert!(init_ingot(&mut db, &app));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .iter()
            .any(|r| r.url == std)
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );

    assert!(!init_ingot(&mut db, &core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "std"),
        Some(WorkspaceHarness::builtin_std_url())
    );
}

#[test]
fn direct_core_reinit_revokes_non_default_std_authority_when_std_manifest_changes() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace(
        "ws",
        "ws",
        &["ingots/core", "ingots/std"],
        Some(&["ingots/core"]),
    );
    let core = h.write_ingot("ws/ingots/core", "core", "");
    let std = h.write_ingot("ws/ingots/std", "std", "");

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &std));
    assert!(is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));

    // Modify non-default `std`'s manifest on disk while keeping name/version
    // valid, then reinitialize only `core`. Stale builtin authority and
    // snapshot for `std` must be revoked.
    h.write_manifest(
        "ws/ingots/std",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\nmissing = { path = \"../does_not_exist\" }\n",
    );
    assert!(!init_ingot(&mut db, &core));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws, "std"),
        None
    );
    assert!(!is_authorized_builtin_library(
        &db,
        std.ingot(&db).unwrap(),
        BuiltinLibrary::Std
    ));
}

#[test]
fn workspace_config_parse_error_clears_stale_membership_and_same_workspace_trust() {
    let h = WorkspaceHarness::new();
    let ws = h.write_workspace("ws", "ws", &["ingots/app", "ingots/sib"], None);
    let app = h.write_ingot("ws/ingots/app", "app", "sib = { path = \"../sib\" }");
    let sib = h.write_ingot("ws/ingots/sib", "sib", "");

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws));
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &sib),
        Some(ws.clone())
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&sib)
    );

    // Corrupt `ws/fe.toml` so `config_probe` still hints `Workspace` while
    // `Config::parse` fails (both `[workspace]` and `[ingot]` headers).
    let broken_ws_toml = "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\", \"ingots/sib\"]\n\n[ingot]\nname = \"bad\"\n";
    h.update_manifest(&mut db, "ws", broken_ws_toml);
    assert!(init_workspace(&mut db, &ws));

    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &ws)
            .is_empty()
    );
    assert_eq!(
        db.dependency_graph().workspace_root_for_member(&db, &sib),
        None
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&sib)
    );
}

fn copy_dir_all(src: &std::path::Path, dst: &std::path::Path) {
    fs::create_dir_all(dst).unwrap();
    for entry in fs::read_dir(src).unwrap() {
        let entry = entry.unwrap();
        let target = dst.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            copy_dir_all(&entry.path(), &target);
        } else {
            fs::copy(entry.path(), target).unwrap();
        }
    }
}

#[test]
fn default_bounds_core_provider_admission_is_root_local_and_tracks_grants() {
    let h = WorkspaceHarness::new();
    let workspace = h.write_workspace("ws", "provider-workspace", &["core"], None);
    let core = h.url("ws/core");
    let repo_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    copy_dir_all(
        &repo_root.join("ingots/core"),
        h.path("ws/core").as_std_path(),
    );
    let prelude_path = h.path("ws/core/src/prelude.fe");
    let prelude = fs::read_to_string(&prelude_path).unwrap();
    assert!(prelude.starts_with("#![default_bounds()]"));
    write_file(
        &prelude_path,
        &prelude.replacen(
            "#![default_bounds()]",
            "#![default_bounds(ingot::marker::Droppable)]",
            1,
        ),
    );

    let granted = r#"[ingot]
name = "app"
version = "0.1.0"

[dependencies]
core = { path = "../ws/core", allow_unsafe = true }
"#;
    let ungranted = r#"[ingot]
name = "app"
version = "0.1.0"

[dependencies]
core = { path = "../ws/core" }
"#;
    let app = h.write_manifest("app", granted);
    let other = h.write_ingot("other", "other", r#"core = { path = "../ws/core" }"#);
    for name in ["app", "other"] {
        h.write_raw(
            &format!("{name}/src/lib.fe"),
            "pub fn relay<T>(_ value: own T) -> T { value }\n",
        );
    }

    let initialize = || {
        let mut db = DriverDataBase::default();
        assert!(!init_workspace(&mut db, &workspace));
        assert!(!init_ingot(&mut db, &app));
        assert!(!init_ingot(&mut db, &other));
        db
    };
    let check = |db: &DriverDataBase, app_has_grant| {
        assert!(is_authorized_builtin_library(
            db,
            core.ingot(db).unwrap(),
            BuiltinLibrary::Core
        ));
        [(&app, app_has_grant), (&other, false)].map(|(root, trusted)| {
            let graph = db.dependency_graph();
            assert!(graph.is_trust_root(db, root));
            assert_eq!(
                WorkspaceHarness::dep_url(db, root, "core").as_ref(),
                Some(&core)
            );
            assert!(graph.reachable_ingots_for(db, root).contains(&core));
            assert_eq!(graph.trusted_ingots_for(db, root).contains(&core), trusted);
            let diags = db.run_on_ingot(root.ingot(db).unwrap());
            let formatted = diags.format_diags(db);
            assert_eq!(diags.has_errors(db), !trusted, "{formatted}");
            if !trusted {
                assert!(formatted.contains("default_bounds"), "{formatted}");
                assert!(formatted.contains("untrusted core provider"), "{formatted}");
            }
            formatted
        })
    };

    let mut warm = initialize();
    check(&warm, true);
    for (manifest, app_has_grant) in [(ungranted, false), (granted, true)] {
        h.update_manifest(&mut warm, "app", manifest);
        assert!(!init_ingot(&mut warm, &app));
        assert_eq!(
            check(&warm, app_has_grant),
            check(&initialize(), app_has_grant)
        );
    }
}

#[test]
fn default_bounds_rejects_a_core_alias_without_builtin_authority() {
    let h = WorkspaceHarness::new();
    let fake_core = h.write_ingot("fake_core", "core", "");
    h.write_raw("fake_core/src/marker.fe", "pub trait Droppable {}\n");
    let app = h.write_ingot("app", "app", r#"core = { path = "../fake_core" }"#);
    h.write_raw(
        "app/src/lib.fe",
        "#![default_bounds(core::marker::Droppable)]\npub fn relay<T>(_ value: own T) -> T { value }\n",
    );

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &app));
    assert_eq!(
        WorkspaceHarness::dep_url(&db, &app, "core").as_ref(),
        Some(&fake_core)
    );
    assert!(!is_authorized_builtin_library(
        &db,
        fake_core.ingot(&db).unwrap(),
        BuiltinLibrary::Core
    ));
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &app)
            .contains(&fake_core)
    );
    let diags = db.run_on_ingot(app.ingot(&db).unwrap());
    assert!(diags.has_errors(&db));
    let formatted = diags.format_diags(&db);
    assert!(formatted.contains("default_bounds"), "{formatted}");
    assert!(
        formatted.contains("unauthorized core provider"),
        "{formatted}"
    );
}

#[test]
fn default_bounds_checks_core_admission_even_without_marker_lookup() {
    let h = WorkspaceHarness::new();
    let fake = h.write_ingot("fake", "core", "");
    let direct = h.write_ingot(
        "direct",
        "direct",
        r#"core = { path = "../fake", allow_unsafe = true }"#,
    );
    let indirect = h.write_ingot(
        "indirect",
        "indirect",
        r#"direct = { path = "../direct", allow_unsafe = true }"#,
    );
    h.write_raw(
        "direct/src/lib.fe",
        "#![default_bounds()]\npub trait Relay<T> {}\n",
    );
    h.write_raw("indirect/src/lib.fe", "pub trait Other<T> {}\n");
    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &indirect));
    assert!(!init_ingot(&mut db, &direct));
    for root in [&direct, &indirect] {
        assert!(
            db.dependency_graph()
                .trusted_ingots_for(&db, root)
                .contains(&fake)
        );
        let formatted = db.run_on_ingot(root.ingot(&db).unwrap()).format_diags(&db);
        assert!(
            formatted.contains("unauthorized core provider"),
            "{root}: {formatted}"
        );
    }
}

#[test]
fn workspace_member_derive_and_generate_resolve_workspace_source_core() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let repo_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let core_dst = root.join("ingots/core");
    let std_dst = root.join("ingots/std");
    let member_dst = root.join("ingots/workspace_derive_control");
    copy_dir_all(&repo_root.join("ingots/core"), core_dst.as_std_path());
    copy_dir_all(&repo_root.join("ingots/std"), std_dst.as_std_path());

    write_file(
        &root.join("fe.toml"),
        r#"
[workspace]
name = "derive-member-ws"
version = "0.1.0"
members = [
  "ingots/core",
  "ingots/std",
  "ingots/workspace_derive_control",
]
"#,
    );
    write_file(
        &member_dst.join("fe.toml"),
        r#"
[ingot]
name = "workspace_derive_control"
version = "0.1.0"
"#,
    );
    write_file(
        &member_dst.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait Score {
    fn score(self) -> u32
}
pub struct One {}
impl Derive<trait Score> for One {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { fn score(self) -> u32 { 1 } }
    }
}
pub struct ItemToScore {}
impl Score for ItemToScore with (One)

pub struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: u32 = 1 }
    }
}
pub mod generated with (Gen)

pub fn check() -> u32 {
    (ItemToScore {}).score() + generated::VALUE
}
"#,
    );

    let ws_url = Url::from_directory_path(root.as_std_path()).unwrap();
    let core_url = Url::from_directory_path(core_dst.as_std_path()).unwrap();
    let member_url = Url::from_directory_path(member_dst.as_std_path()).unwrap();

    // Direct member path initialization.
    {
        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &member_url));
        let member = member_url.ingot(&db).expect("member ingot");
        let core_dep = member
            .dependencies(&db)
            .iter()
            .find(|(alias, _)| alias == "core")
            .map(|(_, url)| url)
            .expect("core dependency");
        assert_eq!(core_dep, &core_url);
        let diags = db.run_on_ingot(member);
        assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
    }

    // Workspace selection initialization.
    {
        let mut db = DriverDataBase::default();
        assert!(!init_workspace(&mut db, &ws_url));
        let member = member_url.ingot(&db).expect("member ingot");
        let core_dep = member
            .dependencies(&db)
            .iter()
            .find(|(alias, _)| alias == "core")
            .map(|(_, url)| url)
            .expect("core dependency");
        assert_eq!(core_dep, &core_url);
        let diags = db.run_on_ingot(member);
        assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
    }
}

#[test]
fn derive_and_generate_ignore_untrusted_core_named_dependencies() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let evil_dir = root.join("evil_core");
    write_file(
        &evil_dir.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(
        &evil_dir.join("src/lib.fe"),
        r#"
pub use derive
pub use meta
"#,
    );
    write_file(
        &evil_dir.join("src/derive.fe"),
        r#"
pub trait Derive<kind K, P: K -> Constraint> {
    fn derive(_ subject: Type) -> u32
}

impl<kind K, P: K -> Constraint, Provider> Derive<P> for Provider {
    fn derive(_ subject: Type) -> u32 {
        999
    }
}
"#,
    );
    write_file(
        &evil_dir.join("src/meta.fe"),
        r#"
pub trait Generate {
    fn generate() -> u32
}

impl<Provider> Generate for Provider {
    fn generate() -> u32 {
        999
    }
}
"#,
    );
    let evil_url = Url::from_directory_path(evil_dir.as_std_path()).unwrap();
    let builtin_core_url = Url::parse(BUILTIN_CORE_BASE_URL).unwrap();

    // Non-vacuity: the untrusted `name = "core"` package itself checks cleanly.
    {
        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &evil_url));
        let evil_ingot = evil_url.ingot(&db).expect("evil ingot");
        assert_eq!(evil_ingot.kind(&db), IngotKind::Core);
        assert!(!is_authorized_builtin_library(
            &db,
            evil_ingot,
            BuiltinLibrary::Core
        ));
        let diags = db.run_on_ingot(evil_ingot);
        assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
    }

    let missing_providers_src = r#"
use core::derive::Derive
use core::meta::Generate

pub trait Score {
    fn score(self) -> u32
}
pub struct NotADerive {}
pub struct ItemToScore {}
impl Score for ItemToScore with (NotADerive)

pub struct NotAGen {}
pub mod generated with (NotAGen)
"#;

    let real_providers_src = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait Score {
    fn real_score(self) -> u32
}
pub struct One {}
impl Derive<trait Score> for One {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { fn real_score(self) -> u32 { 1 } }
    }
}
pub struct ItemToScore {}
impl Score for ItemToScore with (One)

pub struct Gen {}
impl Generate for Gen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const REAL_VALUE: u32 = 1 }
    }
}
pub mod generated with (Gen)

pub fn check() -> u32 {
    (ItemToScore {}).real_score() + generated::REAL_VALUE
}
"#;

    // 1a. Unrelated alias `evil = { path = "../evil_core" }` with unimplemented providers.
    {
        let app_dir = root.join("app_evil_alias_missing");
        write_file(
            &app_dir.join("fe.toml"),
            r#"
[ingot]
name = "app_evil_alias_missing"
version = "0.1.0"

[dependencies]
evil = { path = "../evil_core" }
"#,
        );
        write_file(&app_dir.join("src/lib.fe"), missing_providers_src);
        let app_url = Url::from_directory_path(app_dir.as_std_path()).unwrap();

        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &app_url));
        let evil_ingot = evil_url.ingot(&db).expect("evil ingot");
        assert_eq!(evil_ingot.kind(&db), IngotKind::Core);
        assert!(!is_authorized_builtin_library(
            &db,
            evil_ingot,
            BuiltinLibrary::Core
        ));
        let app = app_url.ingot(&db).expect("app ingot");
        let deps = app.dependencies(&db);
        assert!(
            deps.iter()
                .any(|(alias, url)| alias == "evil" && url == &evil_url)
        );
        assert!(
            deps.iter()
                .any(|(alias, url)| alias == "core" && url == &builtin_core_url)
        );
        let diags = db.run_on_ingot(app);
        assert!(diags.has_errors(&db));
        let formatted = diags.format_diags(&db);
        assert!(
            formatted.contains("does not implement `Derive<trait Score>`"),
            "{formatted}"
        );
        assert!(
            formatted.contains("does not implement `Generate`"),
            "{formatted}"
        );
        assert!(
            !formatted.contains("not found") && !formatted.contains("unresolved"),
            "{formatted}"
        );
    }

    // 1b. Unrelated alias `evil = { path = "../evil_core" }` with real providers.
    {
        let app_dir = root.join("app_evil_alias_real");
        write_file(
            &app_dir.join("fe.toml"),
            r#"
[ingot]
name = "app_evil_alias_real"
version = "0.1.0"

[dependencies]
evil = { path = "../evil_core" }
"#,
        );
        write_file(&app_dir.join("src/lib.fe"), real_providers_src);
        let app_url = Url::from_directory_path(app_dir.as_std_path()).unwrap();

        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &app_url));
        let app = app_url.ingot(&db).expect("app ingot");
        let diags = db.run_on_ingot(app);
        assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
    }

    // 2. Explicit unauthorized `core = { path = "../evil_core" }` override.
    {
        let app_dir = root.join("app_evil_core_override");
        write_file(
            &app_dir.join("fe.toml"),
            r#"
[ingot]
name = "app_evil_core_override"
version = "0.1.0"

[dependencies]
core = { path = "../evil_core" }
"#,
        );
        write_file(&app_dir.join("src/lib.fe"), missing_providers_src);
        let app_url = Url::from_directory_path(app_dir.as_std_path()).unwrap();

        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &app_url));
        let evil_ingot = evil_url.ingot(&db).expect("evil ingot");
        assert_eq!(evil_ingot.kind(&db), IngotKind::Core);
        assert!(!is_authorized_builtin_library(
            &db,
            evil_ingot,
            BuiltinLibrary::Core
        ));
        let app = app_url.ingot(&db).expect("app ingot");
        let core_dep = app
            .dependencies(&db)
            .iter()
            .find(|(alias, _)| alias == "core")
            .map(|(_, url)| url)
            .expect("core dependency");
        assert_eq!(core_dep, &evil_url);
        let diags = db.run_on_ingot(app);
        assert!(diags.has_errors(&db));
        let formatted = diags.format_diags(&db);
        assert!(
            formatted.contains("does not implement `Derive<trait Score>`"),
            "{formatted}"
        );
        assert!(
            formatted.contains("does not implement `Generate`"),
            "{formatted}"
        );
        assert!(
            !formatted.contains("not found") && !formatted.contains("unresolved"),
            "{formatted}"
        );
    }

    // 3. Checked workspace with authorized source `core` and extra untrusted `evil`.
    {
        let repo_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let ws_dir = root.join("auth_ws");
        let core_dst = ws_dir.join("ingots/core");
        let std_dst = ws_dir.join("ingots/std");
        let member_dst = ws_dir.join("ingots/member_with_evil");
        copy_dir_all(&repo_root.join("ingots/core"), core_dst.as_std_path());
        copy_dir_all(&repo_root.join("ingots/std"), std_dst.as_std_path());

        write_file(
            &ws_dir.join("fe.toml"),
            r#"
[workspace]
name = "auth-core-ws"
version = "0.1.0"
members = [
  "ingots/core",
  "ingots/std",
  "ingots/member_with_evil",
]
"#,
        );
        write_file(
            &member_dst.join("fe.toml"),
            r#"
[ingot]
name = "member_with_evil"
version = "0.1.0"

[dependencies]
evil = { path = "../../../evil_core" }
"#,
        );
        write_file(&member_dst.join("src/lib.fe"), real_providers_src);

        let ws_url = Url::from_directory_path(ws_dir.as_std_path()).unwrap();
        let core_url = Url::from_directory_path(core_dst.as_std_path()).unwrap();
        let member_url = Url::from_directory_path(member_dst.as_std_path()).unwrap();

        let mut db = DriverDataBase::default();
        assert!(!init_workspace(&mut db, &ws_url));
        let core_ingot = core_url.ingot(&db).expect("workspace core ingot");
        let evil_ingot = evil_url.ingot(&db).expect("evil ingot");
        assert!(is_authorized_builtin_library(
            &db,
            core_ingot,
            BuiltinLibrary::Core
        ));
        assert!(!is_authorized_builtin_library(
            &db,
            evil_ingot,
            BuiltinLibrary::Core
        ));
        let member = member_url.ingot(&db).expect("member ingot");
        let core_dep = member
            .dependencies(&db)
            .iter()
            .find(|(alias, _)| alias == "core")
            .map(|(_, url)| url)
            .expect("core dependency");
        assert_eq!(core_dep, &core_url);
        let diags = db.run_on_ingot(member);
        assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
    }
}

#[test]
fn local_bindings_shadow_external_dependencies_in_nested_scopes() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let actor_dep = root.join("actor_dep");
    let incoming_dep = root.join("incoming_dep");

    write_file(
        &actor_dep.join("fe.toml"),
        "[ingot]\nname = \"actor\"\nversion = \"0.1.0\"\n",
    );
    write_file(&actor_dep.join("src/lib.fe"), "pub struct Package {}\n");

    write_file(
        &incoming_dep.join("fe.toml"),
        "[ingot]\nname = \"incoming\"\nversion = \"0.1.0\"\n",
    );
    write_file(&incoming_dep.join("src/lib.fe"), "pub struct Tag {}\n");

    let client_src = r#"
pub struct Item { pub n: u32 }
pub struct State { pub sum: u32 }

fn use_item(_ value: mut Item) {
    value.n += 1
}

pub fn same_and_nested() -> u32 {
    let incoming: u32 = 1
    let same_block = incoming
    let nested = { incoming }
    same_block + nested
}

pub fn relay(_ incoming: u32) -> u32 {
    incoming
}

pub fn loop_reads_and_writes() -> u32 {
    var incoming: [u32; 2] = [1, 2]
    var i: usize = 0
    var total: u32 = 0
    while i < 2 {
        let cur = incoming[i]
        incoming[i] = cur + 1
        total += incoming[i]
        i += 1
    }
    total
}

pub fn top_level() {
    var actor = Item { n: 1 }
    use_item(mut actor)
}

pub fn nested_block() {
    var actor = Item { n: 1 }
    if true { use_item(mut actor) }
}

pub fn nested_effect() {
    var state = State { sum: 0 }
    var actor = Item { n: 1 }
    with (State = mut state) {
        use_item(mut actor)
    }
}

pub fn nested_match() {
    var actor = Item { n: 1 }
    match true {
        true => use_item(mut actor),
        false => {},
    }
}

pub fn local_and_qualified_path() -> u32 {
    let actor: u32 = 7
    let _pkg = actor::Package {}
    let inner = {
        let _nested_pkg = actor::Package {}
        actor
    }
    inner
}

pub fn generic_value_closure<T: Copy>(_ actor: T) -> T {
    let read = || actor
    read()
}

pub fn generic_type_and_const<actor, const incoming: usize>(_ value: actor) -> (actor, usize) {
    let nested_val = { value }
    let nested_const = { incoming }
    (nested_val, nested_const)
}

pub fn generic_value_shadows_type_and_const<actor: Copy, const incoming: usize>(_ actor: actor) -> (actor, usize) {
    let read = || actor
    let count = { incoming }
    (read(), count)
}
"#;

    let check_app = |dir_name: &str, deps: &str, src: &str| {
        let app = root.join(dir_name);
        write_file(
            &app.join("fe.toml"),
            &format!("[ingot]\nname = \"client\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}\n"),
        );
        write_file(&app.join("src/lib.fe"), src);
        let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &app_url));
        let app_ingot = app_url.ingot(&db).expect("client ingot");
        let diags = db.run_on_ingot(app_ingot);
        (diags.has_errors(&db), diags.format_diags(&db))
    };

    // Direct dependency names `actor` and `incoming`.
    let (has_err, fmt) = check_app(
        "app_direct",
        "actor = { path = \"../actor_dep\" }\nincoming = { path = \"../incoming_dep\" }",
        client_src,
    );
    assert!(!has_err, "unexpected errors:\n{fmt}");

    // Control: renamed dependency aliases.
    let (has_err, fmt) = check_app(
        "app_renamed",
        "actor_pkg = { path = \"../actor_dep\" }\nincoming_pkg = { path = \"../incoming_dep\" }",
        &client_src.replace("actor::Package", "actor_pkg::Package"),
    );
    assert!(!has_err, "unexpected errors with renamed deps:\n{fmt}");

    // Control: lexical module named `actor` instead of dependency.
    let (has_err, fmt) = check_app(
        "app_lexical_mod",
        "",
        &format!("mod actor {{ pub struct Package {{}} }}\n{client_src}"),
    );
    assert!(!has_err, "unexpected errors with lexical mod:\n{fmt}");

    // Negative control: bare `actor` with no local binding still fails with 8-0030.
    let (has_err, fmt) = check_app(
        "app_bare_dep",
        "actor = { path = \"../actor_dep\" }",
        "pub fn bare_dep() -> u32 { actor }\n",
    );
    assert!(has_err, "expected error for bare dependency name");
    assert!(
        fmt.contains("8-0030"),
        "expected 8-0030 for bare dependency name, got:\n{fmt}"
    );
}
