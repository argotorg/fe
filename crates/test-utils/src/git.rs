//! The `git` program, for tests that need a repository to fetch from.

use std::{path::Path, process::Command};

/// Variables a test's `git` must not inherit.
///
/// The first fifteen are those with which git names a repository other than
/// the one in the directory it runs in (`git rev-parse --local-env-vars`).
/// `git rebase -x` and git hooks set them for the commands they run, and a
/// test's `git` would then act on that repository: write its config, replace
/// its index and commit on its `HEAD`. The rest change what `init`, `add`
/// and `commit` do.
const INHERITED_ENV: [&str; 24] = [
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_CONFIG",
    "GIT_CONFIG_PARAMETERS",
    "GIT_CONFIG_COUNT",
    "GIT_OBJECT_DIRECTORY",
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_IMPLICIT_WORK_TREE",
    "GIT_GRAFT_FILE",
    "GIT_INDEX_FILE",
    "GIT_NO_REPLACE_OBJECTS",
    "GIT_REPLACE_REF_BASE",
    "GIT_PREFIX",
    "GIT_SHALLOW_FILE",
    "GIT_COMMON_DIR",
    "GIT_DEFAULT_HASH",
    "GIT_DEFAULT_REF_FORMAT",
    "GIT_QUARANTINE_PATH",
    "GIT_AUTHOR_DATE",
    "GIT_COMMITTER_DATE",
    "GIT_LITERAL_PATHSPECS",
    "GIT_GLOB_PATHSPECS",
    "GIT_NOGLOB_PATHSPECS",
    "GIT_ICASE_PATHSPECS",
];

/// Runs `git args` in `repo` and returns its trimmed standard output,
/// panicking if it fails.
///
/// The command acts on the repository in `repo` whatever the environment
/// names, reads no configuration, ignore or attribute file but that
/// repository's, copies no template into a new repository, and commits as a
/// fixed identity.
pub fn git(repo: impl AsRef<Path>, args: &[&str]) -> String {
    let repo = repo.as_ref();
    let nothing = if cfg!(windows) { "NUL" } else { "/dev/null" };
    let mut command = Command::new("git");
    // The user's ignore and attribute files are read even without their
    // configuration. Their home is left alone: a wrapper script for `git`
    // may find the program through it.
    command
        .args(["-c", &format!("core.excludesFile={nothing}")])
        .args(["-c", &format!("core.attributesFile={nothing}")])
        .arg("-C")
        .arg(repo)
        .args(args);
    for name in INHERITED_ENV {
        command.env_remove(name);
    }
    let output = command
        .env("GIT_CONFIG_NOSYSTEM", "1")
        .env("GIT_ATTR_NOSYSTEM", "1")
        // Git before 2.32 does not know this one, and reads the user's
        // configuration still.
        .env("GIT_CONFIG_GLOBAL", nothing)
        .env("GIT_TEMPLATE_DIR", "")
        .env("GIT_AUTHOR_NAME", "fe")
        .env("GIT_AUTHOR_EMAIL", "fe@example.com")
        .env("GIT_COMMITTER_NAME", "fe")
        .env("GIT_COMMITTER_EMAIL", "fe@example.com")
        .output()
        .expect("git runs");
    assert!(
        output.status.success(),
        "git {args:?} in {} failed ({}):\n{}{}",
        repo.display(),
        output.status,
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).trim().to_string()
}

/// Commits every file in `repo` with `message` and returns the commit's hash.
pub fn commit_all(repo: impl AsRef<Path>, message: &str) -> String {
    let repo = repo.as_ref();
    git(repo, &["add", "."]);
    git(repo, &["commit", "-m", message]);
    git(repo, &["rev-parse", "HEAD"])
}
