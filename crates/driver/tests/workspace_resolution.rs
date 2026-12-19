use std::fs;

use camino::Utf8PathBuf;
use common::InputDb;
use common::cache::remote_git_cache_dir;
use common::file::IngotFileKind;
use common::ingot::IngotBaseUrl;
use common::stdlib::{BuiltinLibrary, is_authorized_builtin_library};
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

#[test]
fn direct_builtin_member_validates_explicit_workspace_version() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let mismatched_ws = root.join("mismatched");
    let mismatched_core = mismatched_ws.join("ingots/core");
    write_file(
        &mismatched_ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.2.0" },
]
"#,
    );
    write_file(
        &mismatched_core.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&mismatched_core.join("src/lib.fe"), "pub fn helper() {}\n");

    let mismatched_ws_url = Url::from_directory_path(mismatched_ws.as_std_path()).unwrap();
    let mismatched_core_url = Url::from_directory_path(mismatched_core.as_std_path()).unwrap();
    let mut db = DriverDataBase::default();
    assert!(init_ingot(&mut db, &mismatched_core_url));
    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &mismatched_ws_url)
            .is_empty(),
        "direct builtin check must not register selected workspace members"
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &mismatched_ws_url, "core"),
        None,
        "mismatched explicit workspace member version must not authorize a builtin member"
    );
    let mismatched_ingot = mismatched_core_url
        .ingot(&db)
        .expect("mismatched core ingot should be indexed");
    assert!(!is_authorized_builtin_library(
        &db,
        mismatched_ingot,
        BuiltinLibrary::Core
    ));

    let matching_ws = root.join("matching");
    let matching_core = matching_ws.join("ingots/core");
    write_file(
        &matching_ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#,
    );
    write_file(
        &matching_core.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&matching_core.join("src/lib.fe"), "pub fn helper() {}\n");

    let matching_ws_url = Url::from_directory_path(matching_ws.as_std_path()).unwrap();
    let matching_core_url = Url::from_directory_path(matching_core.as_std_path()).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &matching_core_url));
    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &matching_ws_url)
            .iter()
            .any(|record| record.url == matching_core_url),
        "direct member check must register valid selected workspace core member"
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &matching_ws_url, "core"),
        Some(matching_core_url.clone()),
        "matching explicit workspace member version must authorize the builtin member"
    );
    let matching_ingot = matching_core_url
        .ingot(&db)
        .expect("matching core ingot should be indexed");
    assert!(is_authorized_builtin_library(
        &db,
        matching_ingot,
        BuiltinLibrary::Core
    ));
}

#[test]
fn direct_builtin_member_rejects_versionless_manifest_and_revokes_stale_authority() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

    let inherited_ws = root.join("versionless_member");
    let inherited_core = inherited_ws.join("ingots/core");
    write_file(
        &inherited_ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#,
    );
    write_file(
        &inherited_core.join("fe.toml"),
        r#"
[ingot]
name = "core"
"#,
    );
    write_file(&inherited_core.join("src/lib.fe"), "pub fn helper() {}\n");

    let inherited_ws_url = Url::from_directory_path(inherited_ws.as_std_path()).unwrap();
    let inherited_core_url = Url::from_directory_path(inherited_core.as_std_path()).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &inherited_core_url));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &inherited_ws_url)
            .iter()
            .any(|record| record.url == inherited_core_url),
        "versionless member manifest must not satisfy an explicit workspace member version"
    );
    let inherited_ingot = inherited_core_url
        .ingot(&db)
        .expect("versionless core ingot should be indexed");
    assert!(!is_authorized_builtin_library(
        &db,
        inherited_ingot,
        BuiltinLibrary::Core
    ));

    let warm_ws = root.join("warm_revocation");
    let warm_core = warm_ws.join("ingots/core");
    let warm_core2 = warm_ws.join("ingots/core2");
    write_file(
        &warm_ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#,
    );
    write_file(
        &warm_core.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&warm_core.join("src/lib.fe"), "pub fn helper() {}\n");

    let warm_ws_url = Url::from_directory_path(warm_ws.as_std_path()).unwrap();
    let warm_core_url = Url::from_directory_path(warm_core.as_std_path()).unwrap();
    let warm_core2_url = Url::from_directory_path(warm_core2.as_std_path()).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &warm_core_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &warm_ws_url, "core"),
        Some(warm_core_url.clone())
    );
    let core_ingot = warm_core_url
        .ingot(&db)
        .expect("core ingot should be indexed");
    assert!(is_authorized_builtin_library(
        &db,
        core_ingot,
        BuiltinLibrary::Core
    ));

    // Adding a duplicate reserved `core` member and checking only `core2` must
    // still revoke stale builtin authority for `core` on the warm DB.
    write_file(
        &warm_core2.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&warm_core2.join("src/lib.fe"), "pub fn other() {}\n");
    let duplicate_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
  { path = "ingots/core2", name = "core", version = "0.1.0" },
]
"#;
    write_file(&warm_ws.join("fe.toml"), duplicate_ws_toml);
    db.workspace().update(
        &mut db,
        warm_ws_url.join("fe.toml").unwrap(),
        duplicate_ws_toml.to_string(),
    );
    assert!(!init_ingot(&mut db, &warm_core2_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &warm_ws_url, "core"),
        None,
        "duplicate reserved name must clear stale builtin authorization"
    );
    let core_ingot = warm_core_url
        .ingot(&db)
        .expect("core ingot should still be indexed");
    let core2_ingot = warm_core2_url
        .ingot(&db)
        .expect("core2 ingot should be indexed");
    assert!(!is_authorized_builtin_library(
        &db,
        core_ingot,
        BuiltinLibrary::Core
    ));
    assert!(!is_authorized_builtin_library(
        &db,
        core2_ingot,
        BuiltinLibrary::Core
    ));

    // Restoring uniqueness restores builtin authority.
    let single_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/core", name = "core", version = "0.1.0" },
]
"#;
    write_file(&warm_ws.join("fe.toml"), single_ws_toml);
    db.workspace().update(
        &mut db,
        warm_ws_url.join("fe.toml").unwrap(),
        single_ws_toml.to_string(),
    );
    assert!(!init_ingot(&mut db, &warm_core_url));
    let core_ingot = warm_core_url
        .ingot(&db)
        .expect("core ingot should still be indexed");
    assert!(is_authorized_builtin_library(
        &db,
        core_ingot,
        BuiltinLibrary::Core
    ));

    // Changing the member's declared version so it no longer matches must also revoke authority.
    let mismatched_core_toml = r#"
[ingot]
name = "core"
version = "0.2.0"
"#;
    write_file(&warm_core.join("fe.toml"), mismatched_core_toml);
    db.workspace().update(
        &mut db,
        warm_core_url.join("fe.toml").unwrap(),
        mismatched_core_toml.to_string(),
    );
    assert!(init_ingot(&mut db, &warm_core_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &warm_ws_url, "core"),
        None,
        "version mismatch must remove stale builtin authorization"
    );
    let core_ingot = warm_core_url
        .ingot(&db)
        .expect("core ingot should still be indexed");
    assert!(!is_authorized_builtin_library(
        &db,
        core_ingot,
        BuiltinLibrary::Core
    ));
}

#[test]
fn default_members_workspace_authorizes_non_default_builtin_without_selecting_it() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let std = ws.join("ingots/std");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
default-members = ["ingots/app"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
std = { path = "../std" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn helper() {}\n");

    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));

    let members = db.dependency_graph().workspace_member_records(&db, &ws_url);
    assert_eq!(
        members.len(),
        1,
        "only default_members should appear in selected workspace members"
    );
    assert_eq!(members[0].url, app_url);
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        Some(std_url.clone())
    );
    let std_ingot = std_url
        .ingot(&db)
        .expect("std dependency ingot should be indexed");
    assert!(is_authorized_builtin_library(
        &db,
        std_ingot,
        BuiltinLibrary::Std
    ));
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app_url)
            .contains(&std_url)
    );
}

#[test]
fn non_default_builtin_grants_apply_only_to_members_that_resolve_it() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let app_a = ws.join("ingots/app_a");
    let app_b = ws.join("ingots/app_b");
    let std = ws.join("ingots/std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
default-members = ["ingots/app_a", "ingots/app_b"]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_helper() {}\n");
    write_file(
        &app_a.join("fe.toml"),
        r#"
[ingot]
name = "app_a"
version = "0.1.0"

[dependencies]
std = { path = "../std" }
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app_a.join("src/lib.fe"), "pub fn a() {}\n");
    write_file(
        &app_b.join("fe.toml"),
        r#"
[ingot]
name = "app_b"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app_b.join("src/lib.fe"), "pub fn b() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_a_url = Url::from_directory_path(app_a.as_std_path()).unwrap();
    let app_b_url = Url::from_directory_path(app_b.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));

    let members = db.dependency_graph().workspace_member_records(&db, &ws_url);
    assert_eq!(members.len(), 2);
    assert!(members.iter().any(|record| record.url == app_a_url));
    assert!(members.iter().any(|record| record.url == app_b_url));
    assert!(!members.iter().any(|record| record.url == std_url));

    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        Some(std_url.clone())
    );
    let std_ingot = std_url
        .ingot(&db)
        .expect("std dependency ingot should be indexed");
    assert!(is_authorized_builtin_library(
        &db,
        std_ingot,
        BuiltinLibrary::Std
    ));

    let app_a_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_a_url);
    assert!(app_a_trusted.contains(&std_url));
    assert!(app_a_trusted.contains(&ext_url));

    let app_b_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_b_url);
    assert!(!app_b_trusted.contains(&std_url));
    assert!(!app_b_trusted.contains(&ext_url));
}

#[test]
fn reinit_workspace_refreshes_selected_members_and_revokes_implicit_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let app_a = ws.join("ingots/app_a");
    let app_b = ws.join("ingots/app_b");
    let std = ws.join("ingots/std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    let all_members_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
"#;
    write_file(&ws.join("fe.toml"), all_members_ws_toml);
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_helper() {}\n");
    write_file(
        &app_a.join("fe.toml"),
        r#"
[ingot]
name = "app_a"
version = "0.1.0"

[dependencies]
std = { path = "../std" }
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app_a.join("src/lib.fe"), "pub fn a() {}\n");
    write_file(
        &app_b.join("fe.toml"),
        r#"
[ingot]
name = "app_b"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app_b.join("src/lib.fe"), "pub fn b() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_a_url = Url::from_directory_path(app_a.as_std_path()).unwrap();
    let app_b_url = Url::from_directory_path(app_b.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == std_url)
    );
    assert!(
        db.dependency_graph()
            .trusted_ingots_for(&db, &app_b_url)
            .contains(&ext_url)
    );

    let default_only_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
default-members = ["ingots/app_a", "ingots/app_b"]
"#;
    write_file(&ws.join("fe.toml"), default_only_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        default_only_ws_toml.to_string(),
    );

    assert!(!init_workspace(&mut db, &ws_url));

    let members = db.dependency_graph().workspace_member_records(&db, &ws_url);
    assert_eq!(members.len(), 2);
    assert!(members.iter().any(|record| record.url == app_a_url));
    assert!(members.iter().any(|record| record.url == app_b_url));
    assert!(!members.iter().any(|record| record.url == std_url));

    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        Some(std_url.clone())
    );
    let app_a_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_a_url);
    assert!(app_a_trusted.contains(&std_url));
    assert!(app_a_trusted.contains(&ext_url));

    let app_b_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_b_url);
    assert!(!app_b_trusted.contains(&std_url));
    assert!(!app_b_trusted.contains(&ext_url));
}

#[test]
fn reinit_workspace_revokes_removed_member_membership_and_same_workspace_trust() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let sib = ws.join("ingots/sib");
    let non_default = ws.join("ingots/non_default");

    let initial_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/sib", "ingots/non_default"]
default-members = ["ingots/app", "ingots/sib"]
"#;
    write_file(&ws.join("fe.toml"), initial_ws_toml);
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
sib = { path = "../sib" }
non_default = { path = "../non_default" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &sib.join("fe.toml"),
        r#"
[ingot]
name = "sib"
version = "0.1.0"
"#,
    );
    write_file(&sib.join("src/lib.fe"), "pub fn sib() {}\n");
    write_file(
        &non_default.join("fe.toml"),
        r#"
[ingot]
name = "non_default"
version = "0.1.0"
"#,
    );
    write_file(&non_default.join("src/lib.fe"), "pub fn nd() {}\n");

    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let sib_url = Url::from_directory_path(sib.as_std_path()).unwrap();
    let non_default_url = Url::from_directory_path(non_default.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &sib_url),
        Some(ws_url.clone())
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &non_default_url),
        Some(ws_url.clone())
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&sib_url));
    assert!(initial_trusted.contains(&non_default_url));

    let removed_sib_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/non_default"]
default-members = ["ingots/app"]
"#;
    write_file(&ws.join("fe.toml"), removed_sib_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        removed_sib_ws_toml.to_string(),
    );

    assert!(!init_workspace(&mut db, &ws_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &sib_url),
        None,
        "removed workspace member must not retain stale workspace membership"
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &non_default_url),
        Some(ws_url.clone()),
        "legitimate non-default member must keep its workspace membership"
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!refreshed_trusted.contains(&sib_url));
    assert!(refreshed_trusted.contains(&non_default_url));
}

#[test]
fn reinit_ingot_at_former_workspace_root_restores_trust_root() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let dir = root.join("dir");
    let app = dir.join("ingots/app");

    write_file(
        &dir.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let dir_url = Url::from_directory_path(dir.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &dir_url));
    assert!(db.dependency_graph().is_workspace_root(&db, &dir_url));
    assert!(!db.dependency_graph().is_trust_root(&db, &dir_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &app_url),
        Some(dir_url.clone())
    );

    let converted_toml = r#"
[ingot]
name = "converted"
version = "0.1.0"
"#;
    write_file(&dir.join("fe.toml"), converted_toml);
    write_file(&dir.join("src/lib.fe"), "pub fn converted() {}\n");
    db.workspace().update(
        &mut db,
        dir_url.join("fe.toml").unwrap(),
        converted_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &dir_url));
    assert!(!db.dependency_graph().is_workspace_root(&db, &dir_url));
    assert!(db.dependency_graph().is_trust_root(&db, &dir_url));
    assert!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &app_url)
            .is_none()
    );
    assert!(
        db.dependency_graph()
            .direct_dependencies(&db, &dir_url)
            .is_empty()
    );
}

#[test]
fn reinit_workspace_member_removing_std_override_restores_implicit_workspace_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let custom_std = root.join("custom_std");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");
    write_file(
        &custom_std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"
"#,
    );
    write_file(&custom_std.join("src/lib.fe"), "pub fn custom() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/std", "ingots/app"]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let initial_app_toml = r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
std = { path = "../../../custom_std" }
ext = { path = "../../../ext" }
"#;
    write_file(&app.join("fe.toml"), initial_app_toml);
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let custom_std_url = Url::from_directory_path(custom_std.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        db.dependency_graph()
            .direct_dependencies(&db, &app_url)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == custom_std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!initial_trusted.contains(&std_url));
    assert!(!initial_trusted.contains(&ext_url));

    let restored_app_toml = r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#;
    write_file(&app.join("fe.toml"), restored_app_toml);
    db.workspace().update(
        &mut db,
        app_url.join("fe.toml").unwrap(),
        restored_app_toml.to_string(),
    );

    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        !db.dependency_graph()
            .direct_dependencies(&db, &app_url)
            .iter()
            .any(|(_, url)| *url == custom_std_url),
        "removed explicit std override edge must be pruned on reinitialization"
    );
    let restored_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(restored_trusted.contains(&std_url));
    assert!(restored_trusted.contains(&ext_url));
    let restored_reachable = db.dependency_graph().reachable_ingots_for(&db, &app_url);
    assert!(restored_reachable.contains(&std_url));
    assert!(restored_reachable.contains(&ext_url));
}

#[test]
fn direct_member_reinit_refreshes_workspace_default_members_and_revokes_implicit_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    let initial_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
"#;
    write_file(&ws.join("fe.toml"), initial_ws_toml);
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    let filtered_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
default-members = ["ingots/app"]
"#;
    write_file(&ws.join("fe.toml"), filtered_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        filtered_ws_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    let members = db.dependency_graph().workspace_member_records(&db, &ws_url);
    assert_eq!(members.len(), 1);
    assert_eq!(members[0].url, app_url);

    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!refreshed_trusted.contains(&std_url));
    assert!(!refreshed_trusted.contains(&ext_url));
    let refreshed_reachable = db.dependency_graph().reachable_ingots_for(&db, &app_url);
    assert!(!refreshed_reachable.contains(&std_url));

    // Removing `default-members` and calling `init_ingot(&app_url)` directly must
    // restore `std` in selected workspace members, `Ingot::dependencies`, and trust.
    write_file(&ws.join("fe.toml"), initial_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        initial_ws_toml.to_string(),
    );
    assert!(!init_ingot(&mut db, &app_url));
    let restored_members = db.dependency_graph().workspace_member_records(&db, &ws_url);
    assert_eq!(restored_members.len(), 2);
    assert!(restored_members.iter().any(|record| record.url == app_url));
    assert!(restored_members.iter().any(|record| record.url == std_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let restored_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(restored_trusted.contains(&std_url));
    assert!(restored_trusted.contains(&ext_url));
    let restored_reachable = db.dependency_graph().reachable_ingots_for(&db, &app_url);
    assert!(restored_reachable.contains(&std_url));
    assert!(restored_reachable.contains(&ext_url));
}

#[test]
fn direct_init_of_removed_workspace_std_clears_previous_workspace_selection() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    let without_std_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app"]
"#;
    write_file(&ws.join("fe.toml"), without_std_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        without_std_ws_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &std_url));
    let members = db.dependency_graph().workspace_member_records(&db, &ws_url);
    assert_eq!(members.len(), 1);
    assert_eq!(members[0].url, app_url);
    assert!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &std_url)
            .is_none()
    );
    assert!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std")
            .is_none()
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "removing std from workspace must restore embedded std in Ingot::dependencies"
    );
    let updated_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!updated_trusted.contains(&std_url));
    assert!(!updated_trusted.contains(&ext_url));
}

#[test]
fn direct_member_reinit_loads_previously_unloaded_std_when_default_members_lifted() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    let filtered_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
default-members = ["ingots/app"]
"#;
    write_file(&ws.join("fe.toml"), filtered_ws_toml);
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let std_lib_url = std_url.join("src/lib.fe").unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        db.workspace().get(&db, &std_lib_url).is_none(),
        "unselected std must not be loaded before default-members is lifted"
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!initial_trusted.contains(&std_url));
    assert!(!initial_trusted.contains(&ext_url));

    let restored_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/*"]
"#;
    write_file(&ws.join("fe.toml"), restored_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        restored_ws_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert!(
        db.workspace().get(&db, &std_lib_url).is_some(),
        "lifting default-members before direct member check must load std sources"
    );
    assert!(
        std_url
            .ingot(&db)
            .expect("std ingot should exist")
            .root_file(&db)
            .is_ok()
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let restored_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(restored_trusted.contains(&std_url));
    assert!(restored_trusted.contains(&ext_url));
    let restored_reachable = db.dependency_graph().reachable_ingots_for(&db, &app_url);
    assert!(restored_reachable.contains(&std_url));
    assert!(restored_reachable.contains(&ext_url));
}

#[test]
fn nested_workspace_move_reconciles_previous_workspace_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let outer = root.join("outer");
    let app = outer.join("ingots/app");
    let nested = outer.join("nested");
    let std = nested.join("std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &outer.join("fe.toml"),
        r#"
[workspace]
name = "outer"
version = "0.1.0"
members = ["ingots/app", "nested/std"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let outer_url = Url::from_directory_path(outer.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let nested_url = Url::from_directory_path(nested.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    write_file(
        &nested.join("fe.toml"),
        r#"
[workspace]
name = "nested"
version = "0.1.0"
members = ["std"]
"#,
    );

    assert!(!init_ingot(&mut db, &std_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &std_url),
        Some(nested_url)
    );
    let outer_members = db
        .dependency_graph()
        .workspace_member_records(&db, &outer_url);
    assert_eq!(outer_members.len(), 1);
    assert_eq!(outer_members[0].url, app_url);
    assert!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer_url, "std")
            .is_none()
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "moving std into a nested workspace must restore embedded std in the old workspace"
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!refreshed_trusted.contains(&std_url));
    assert!(!refreshed_trusted.contains(&ext_url));
}

#[test]
fn direct_member_reinit_refreshes_revoked_allow_unsafe_on_selected_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
"#,
    );
    let std_trusted_toml = r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#;
    write_file(&std.join("fe.toml"), std_trusted_toml);
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    let std_untrusted_toml = r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#;
    write_file(&std.join("fe.toml"), std_untrusted_toml);
    db.workspace().update(
        &mut db,
        std_url.join("fe.toml").unwrap(),
        std_untrusted_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(refreshed_trusted.contains(&std_url));
    assert!(
        !refreshed_trusted.contains(&ext_url),
        "direct member recheck must refresh already-selected workspace std outgoing grants"
    );
}

#[test]
fn direct_member_reinit_reports_cycle_through_newly_selected_implicit_std() {
    use std::collections::HashSet;

    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let cyc_a = root.join("cyc_a");
    let cyc_b = root.join("cyc_b");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &cyc_a.join("fe.toml"),
        r#"
[ingot]
name = "cyc_a"
version = "0.1.0"

[dependencies]
cyc_b = { path = "../cyc_b" }
"#,
    );
    write_file(&cyc_a.join("src/lib.fe"), "pub fn a() {}\n");

    write_file(
        &cyc_b.join("fe.toml"),
        r#"
[ingot]
name = "cyc_b"
version = "0.1.0"

[dependencies]
cyc_a = { path = "../cyc_a" }
"#,
    );
    write_file(&cyc_b.join("src/lib.fe"), "pub fn b() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
default-members = ["ingots/app"]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
cyc_a = { path = "../../../cyc_a" }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let cyc_a_url = Url::from_directory_path(cyc_a.as_std_path()).unwrap();
    let cyc_b_url = Url::from_directory_path(cyc_b.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));

    let restored_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
"#;
    write_file(&ws.join("fe.toml"), restored_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        restored_ws_toml.to_string(),
    );

    assert!(
        init_ingot(&mut db, &app_url),
        "direct member recheck must report cycle reachable through newly selected implicit std"
    );
    let cyclic = db.dependency_graph().cyclic_subgraph(&db);
    let cyclic_urls: HashSet<Url> = cyclic
        .node_indices()
        .map(|idx| cyclic[idx].clone())
        .collect();
    assert!(cyclic_urls.contains(&app_url));
    assert!(cyclic_urls.contains(&std_url));
    assert!(cyclic_urls.contains(&cyc_a_url));
    assert!(cyclic_urls.contains(&cyc_b_url));
}

#[test]
fn direct_member_reinit_of_app_reconciles_nested_workspace_move_of_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let outer = root.join("outer");
    let app = outer.join("ingots/app");
    let nested = outer.join("nested");
    let std = nested.join("std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &outer.join("fe.toml"),
        r#"
[workspace]
name = "outer"
version = "0.1.0"
members = ["ingots/app", "nested/std"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let outer_url = Url::from_directory_path(outer.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let nested_url = Url::from_directory_path(nested.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    write_file(
        &nested.join("fe.toml"),
        r#"
[workspace]
name = "nested"
version = "0.1.0"
members = ["std"]
"#,
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &std_url),
        Some(nested_url)
    );
    let outer_members = db
        .dependency_graph()
        .workspace_member_records(&db, &outer_url);
    assert_eq!(outer_members.len(), 1);
    assert_eq!(outer_members[0].url, app_url);
    assert!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer_url, "std")
            .is_none()
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "rechecking app after std moves into a nested workspace must restore embedded std"
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!refreshed_trusted.contains(&std_url));
    assert!(!refreshed_trusted.contains(&ext_url));
}

#[test]
fn direct_member_reinit_refreshes_updated_explicit_std_metadata() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/app", name = "app", version = "0.1.0" },
  { path = "ingots/std", name = "std", version = "0.1.0" },
]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    let updated_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/app", name = "app", version = "0.1.0" },
  { path = "ingots/std", name = "std", version = "0.2.0" },
]
"#;
    let updated_std_toml = r#"
[ingot]
name = "std"
version = "0.2.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#;
    write_file(&ws.join("fe.toml"), updated_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        updated_ws_toml.to_string(),
    );
    write_file(&std.join("fe.toml"), updated_std_toml);
    db.workspace().update(
        &mut db,
        std_url.join("fe.toml").unwrap(),
        updated_std_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &std_url),
        Some((
            "std".into(),
            common::ingot::Version::parse("0.2.0").unwrap()
        ))
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(refreshed_trusted.contains(&std_url));
    assert!(refreshed_trusted.contains(&ext_url));
}

#[test]
fn direct_member_reinit_clears_dropped_explicit_std_metadata() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/app", name = "app", version = "0.1.0" },
  { path = "ingots/std", name = "std", version = "0.1.0" },
]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));

    let updated_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
"#;
    let updated_std_toml = r#"
[ingot]
name = "std"
version = "0.2.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#;
    write_file(&ws.join("fe.toml"), updated_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        updated_ws_toml.to_string(),
    );
    write_file(&std.join("fe.toml"), updated_std_toml);
    db.workspace().update(
        &mut db,
        std_url.join("fe.toml").unwrap(),
        updated_std_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &std_url),
        None
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(refreshed_trusted.contains(&std_url));
    assert!(refreshed_trusted.contains(&ext_url));
}

#[test]
fn direct_member_reinit_preserves_implicit_std_on_unrelated_sibling_metadata_error() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");
    let sib = ws.join("ingots/sib");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/app", name = "app", version = "0.1.0" },
  { path = "ingots/std", name = "std", version = "0.1.0" },
  { path = "ingots/sib", name = "sib", version = "0.1.0" },
]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &sib.join("fe.toml"),
        r#"
[ingot]
name = "sib"
version = "0.1.0"
"#,
    );
    write_file(&sib.join("src/lib.fe"), "pub fn sib_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let sib_url = Url::from_directory_path(sib.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    let mismatched_sib_toml = r#"
[ingot]
name = "sib"
version = "0.2.0"
"#;
    write_file(&sib.join("fe.toml"), mismatched_sib_toml);
    db.workspace().update(
        &mut db,
        sib_url.join("fe.toml").unwrap(),
        mismatched_sib_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url),
        "unrelated sibling metadata mismatch must not drop implicit workspace std"
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        Some(std_url.clone())
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(refreshed_trusted.contains(&std_url));
    assert!(refreshed_trusted.contains(&ext_url));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == sib_url)
    );
}

#[test]
fn removing_unselected_default_member_clears_expected_member_metadata() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let other = ws.join("ingots/other");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/app", name = "app", version = "0.1.0" },
  { path = "ingots/other", name = "other", version = "0.1.0" },
]
default-members = ["ingots/app"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &other.join("fe.toml"),
        r#"
[ingot]
name = "other"
version = "0.1.0"
"#,
    );
    write_file(&other.join("src/lib.fe"), "pub fn other_fn() {}\n");

    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let other_url = Url::from_directory_path(other.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &other_url),
        Some((
            "other".into(),
            common::ingot::Version::parse("0.1.0").unwrap()
        ))
    );

    let updated_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = [
  { path = "ingots/app", name = "app", version = "0.1.0" },
]
"#;
    let updated_other_toml = r#"
[ingot]
name = "other"
version = "0.2.0"
"#;
    write_file(&ws.join("fe.toml"), updated_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        updated_ws_toml.to_string(),
    );
    write_file(&other.join("fe.toml"), updated_other_toml);
    db.workspace().update(
        &mut db,
        other_url.join("fe.toml").unwrap(),
        updated_other_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .expected_member_metadata_for(&db, &other_url),
        None
    );
    assert!(!init_ingot(&mut db, &other_url));
}

#[test]
fn direct_member_reinit_with_std_override_does_not_publish_unresolved_workspace_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let custom_std = root.join("custom_std");
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let lib = ws.join("ingots/lib");
    let std = ws.join("ingots/std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &custom_std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"
"#,
    );
    write_file(
        &custom_std.join("src/lib.fe"),
        "pub fn custom_std_fn() {}\n",
    );

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/lib", "ingots/std"]
default-members = ["ingots/app", "ingots/lib"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
std = { path = "../../../custom_std" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn app_fn() {}\n");
    write_file(
        &lib.join("fe.toml"),
        r#"
[ingot]
name = "lib"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&lib.join("src/lib.fe"), "pub fn lib_fn() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let lib_url = Url::from_directory_path(lib.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let std_lib_url = std_url.join("src/lib.fe").unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(db.workspace().get(&db, &std_lib_url).is_none());

    let restored_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/lib", "ingots/std"]
"#;
    write_file(&ws.join("fe.toml"), restored_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        restored_ws_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == std_url)
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        None
    );
    assert!(
        lib_url
            .ingot(&db)
            .expect("lib ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "unresolved workspace std must not be exposed to siblings before its graph is resolved"
    );

    assert!(!init_ingot(&mut db, &lib_url));
    assert!(db.workspace().get(&db, &std_lib_url).is_some());
    assert!(
        lib_url
            .ingot(&db)
            .expect("lib ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let lib_trusted = db.dependency_graph().trusted_ingots_for(&db, &lib_url);
    assert!(lib_trusted.contains(&std_url));
    assert!(lib_trusted.contains(&ext_url));
}

#[test]
fn cold_direct_member_init_discovers_selected_workspace_std_and_grants() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let std = ws.join("ingots/std");
    let app = ws.join("ingots/app");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
"#,
    );
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &app_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url),
        "cold direct member check must discover selected workspace std"
    );
    assert!(
        std_url
            .ingot(&db)
            .expect("std ingot")
            .root_file(&db)
            .is_ok()
    );
    let trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(trusted.contains(&std_url));
    assert!(trusted.contains(&ext_url));
}

#[test]
fn reselecting_modified_std_while_rechecking_overriding_app_does_not_republish_stale_grants() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let custom_std = root.join("custom_std");
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let lib = ws.join("ingots/lib");
    let std = ws.join("ingots/std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &custom_std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"
"#,
    );
    write_file(
        &custom_std.join("src/lib.fe"),
        "pub fn custom_std_fn() {}\n",
    );

    let all_members_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/lib", "ingots/std"]
"#;
    write_file(&ws.join("fe.toml"), all_members_ws_toml);
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
std = { path = "../../../custom_std" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn app_fn() {}\n");
    write_file(
        &lib.join("fe.toml"),
        r#"
[ingot]
name = "lib"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&lib.join("src/lib.fe"), "pub fn lib_fn() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let lib_url = Url::from_directory_path(lib.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &lib_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    let deselected_ws_toml = r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/lib", "ingots/std"]
default-members = ["ingots/app", "ingots/lib"]
"#;
    write_file(&ws.join("fe.toml"), deselected_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        deselected_ws_toml.to_string(),
    );
    assert!(!init_ingot(&mut db, &app_url));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == std_url)
    );

    let revoked_std_toml = r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#;
    write_file(&std.join("fe.toml"), revoked_std_toml);
    db.workspace().update(
        &mut db,
        std_url.join("fe.toml").unwrap(),
        revoked_std_toml.to_string(),
    );
    write_file(&ws.join("fe.toml"), all_members_ws_toml);
    db.workspace().update(
        &mut db,
        ws_url.join("fe.toml").unwrap(),
        all_members_ws_toml.to_string(),
    );

    assert!(!init_ingot(&mut db, &app_url));
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == std_url),
        "std whose dependencies were not re-resolved must not be republished to siblings"
    );
    assert!(
        !db.dependency_graph()
            .trusted_ingots_for(&db, &lib_url)
            .contains(&ext_url)
    );

    assert!(!init_ingot(&mut db, &lib_url));
    let final_trusted = db.dependency_graph().trusted_ingots_for(&db, &lib_url);
    assert!(final_trusted.contains(&std_url));
    assert!(!final_trusted.contains(&ext_url));
}

#[test]
fn direct_init_of_non_default_core_skips_selected_workspace_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ws = root.join("ws");
    let core = ws.join("ingots/core");
    let std = ws.join("ingots/std");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/core", "ingots/std"]
default-members = ["ingots/std"]
"#,
    );
    write_file(
        &core.join("fe.toml"),
        r#"
[ingot]
name = "core"
version = "0.1.0"
"#,
    );
    write_file(&core.join("src/lib.fe"), "pub fn core_fn() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
missing = { path = "../does_not_exist" }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let core_url = Url::from_directory_path(core.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_ingot(&mut db, &core_url));
    assert!(!db.dependency_graph().contains_url(&db, &std_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "core"),
        Some(core_url)
    );
}

#[test]
fn direct_member_reinit_rediscovers_std_after_nested_workspace_removed() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let outer = root.join("outer");
    let app = outer.join("ingots/app");
    let nested = outer.join("nested");
    let std = nested.join("std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &outer.join("fe.toml"),
        r#"
[workspace]
name = "outer"
version = "0.1.0"
members = ["ingots/app", "nested/std"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let outer_url = Url::from_directory_path(outer.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let nested_url = Url::from_directory_path(nested.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer_url));

    write_file(
        &nested.join("fe.toml"),
        r#"
[workspace]
name = "nested"
version = "0.1.0"
members = ["std"]
"#,
    );
    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &std_url),
        Some(nested_url)
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url)
    );
    let moved_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!moved_trusted.contains(&std_url));
    assert!(!moved_trusted.contains(&ext_url));

    fs::remove_file(nested.join("fe.toml").as_std_path()).unwrap();
    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &std_url),
        Some(outer_url.clone())
    );
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer_url, "std"),
        Some(std_url.clone())
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url),
        "removing nested workspace and rechecking app must rediscover outer workspace std"
    );
    let restored_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(restored_trusted.contains(&std_url));
    assert!(restored_trusted.contains(&ext_url));
}

#[test]
fn init_workspace_reconciles_moved_nested_std_from_outer_selection() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let outer = root.join("outer");
    let app = outer.join("ingots/app");
    let nested = outer.join("nested");
    let std = nested.join("std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &outer.join("fe.toml"),
        r#"
[workspace]
name = "outer"
version = "0.1.0"
members = ["ingots/app", "nested/std"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");
    write_file(
        &nested.join("fe.toml"),
        r#"
[workspace]
name = "nested"
version = "0.1.0"
members = ["std"]
"#,
    );

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let outer_url = Url::from_directory_path(outer.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let nested_url = Url::from_directory_path(nested.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &outer_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &std_url),
        Some(nested_url)
    );
    let outer_members = db
        .dependency_graph()
        .workspace_member_records(&db, &outer_url);
    assert_eq!(outer_members.len(), 1);
    assert_eq!(outer_members[0].url, app_url);
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &outer_url, "std"),
        None
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "init_workspace must reconcile std claimed by a nested workspace out of outer selection"
    );
    let trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!trusted.contains(&std_url));
    assert!(!trusted.contains(&ext_url));
}

#[test]
fn deleting_workspace_manifest_revokes_membership_same_workspace_trust_and_implicit_std() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let sib = ws.join("ingots/sib");
    let std = ws.join("ingots/std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/sib", "ingots/std"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
sib = { path = "../sib" }
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &sib.join("fe.toml"),
        r#"
[ingot]
name = "sib"
version = "0.1.0"
"#,
    );
    write_file(&sib.join("src/lib.fe"), "pub fn sib_fn() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let sib_url = Url::from_directory_path(sib.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == std_url)
    );
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&sib_url));
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    fs::remove_file(ws.join("fe.toml").as_std_path()).unwrap();
    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_root_for_member(&db, &app_url),
        None
    );
    assert!(!db.dependency_graph().is_workspace_root(&db, &ws_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        None
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "deleting workspace manifest must restore embedded std"
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(refreshed_trusted.contains(&app_url));
    assert!(!refreshed_trusted.contains(&sib_url));
    assert!(!refreshed_trusted.contains(&std_url));
    assert!(!refreshed_trusted.contains(&ext_url));
}

#[test]
fn deleting_selected_std_manifest_does_not_republish_stale_builtin() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let ext = root.join("ext");
    let ws = root.join("ws");
    let app = ws.join("ingots/app");
    let std = ws.join("ingots/std");

    write_file(
        &ext.join("fe.toml"),
        r#"
[ingot]
name = "ext"
version = "0.1.0"
"#,
    );
    write_file(&ext.join("src/lib.fe"), "pub fn helper() {}\n");

    write_file(
        &ws.join("fe.toml"),
        r#"
[workspace]
name = "ws"
version = "0.1.0"
members = ["ingots/app", "ingots/std"]
"#,
    );
    write_file(
        &app.join("fe.toml"),
        r#"
[ingot]
name = "app"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext" }
"#,
    );
    write_file(&app.join("src/lib.fe"), "pub fn entry() {}\n");
    write_file(
        &std.join("fe.toml"),
        r#"
[ingot]
name = "std"
version = "0.1.0"

[dependencies]
ext = { path = "../../../ext", allow_unsafe = true }
"#,
    );
    write_file(&std.join("src/lib.fe"), "pub fn std_fn() {}\n");

    let ext_url = Url::from_directory_path(ext.as_std_path()).unwrap();
    let ws_url = Url::from_directory_path(ws.as_std_path()).unwrap();
    let app_url = Url::from_directory_path(app.as_std_path()).unwrap();
    let std_url = Url::from_directory_path(std.as_std_path()).unwrap();
    let builtin_std_url = Url::parse(common::stdlib::BUILTIN_STD_BASE_URL).unwrap();

    let mut db = DriverDataBase::default();
    assert!(!init_workspace(&mut db, &ws_url));
    let initial_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(initial_trusted.contains(&std_url));
    assert!(initial_trusted.contains(&ext_url));

    fs::remove_file(std.join("fe.toml").as_std_path()).unwrap();
    assert!(!init_ingot(&mut db, &app_url));
    assert_eq!(
        db.dependency_graph()
            .workspace_builtin_member(&db, &ws_url, "std"),
        None
    );
    assert!(
        !db.dependency_graph()
            .workspace_member_records(&db, &ws_url)
            .iter()
            .any(|record| record.url == std_url)
    );
    assert!(
        app_url
            .ingot(&db)
            .expect("app ingot")
            .dependencies(&db)
            .iter()
            .any(|(alias, url)| alias == "std" && *url == builtin_std_url),
        "deleting std manifest must restore embedded std"
    );
    let refreshed_trusted = db.dependency_graph().trusted_ingots_for(&db, &app_url);
    assert!(!refreshed_trusted.contains(&std_url));
    assert!(!refreshed_trusted.contains(&ext_url));
}
