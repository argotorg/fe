use std::{path::Path, process::Command};
use test_utils::normalize::{normalize_newlines, normalize_path_separators, replace_path_token};

// Helper function to normalize paths in output for portability
pub(super) fn normalize_output(output: &str) -> String {
    let output = normalize_newlines(output);
    let output = normalize_path_separators(output.as_ref());

    let manifest_dir = env!("CARGO_MANIFEST_DIR");
    let project_root = std::path::Path::new(manifest_dir)
        .parent()
        .expect("parent")
        .parent()
        .expect("parent");

    let normalized = replace_path_token(&output, project_root, "<project>");
    normalize_timing_output(&normalized)
}

fn normalize_timing_output(output: &str) -> String {
    let has_trailing_newline = output.ends_with('\n');
    let mut normalized = output
        .lines()
        .map(normalize_timing_line)
        .collect::<Vec<_>>()
        .join("\n");
    if has_trailing_newline {
        normalized.push('\n');
    }
    normalized
}

fn normalize_timing_line(line: &str) -> String {
    let Some(status_idx) = ["PASS  [", "FAIL  [", "READY [", "ERROR ["]
        .into_iter()
        .filter_map(|marker| line.find(marker))
        .min()
    else {
        return line.to_string();
    };
    let Some(open_rel) = line[status_idx..].find('[') else {
        return line.to_string();
    };
    let open = status_idx + open_rel;
    let Some(close_rel) = line[open..].find(']') else {
        return line.to_string();
    };
    let close = open + close_rel;
    let bracket = &line[open + 1..close];
    let Some(seconds) = bracket.strip_suffix('s') else {
        return line.to_string();
    };
    if seconds.is_empty()
        || !seconds
            .chars()
            .all(|ch| ch.is_ascii_digit() || ch == '.' || ch == ' ')
    {
        return line.to_string();
    }

    let mut normalized = String::new();
    normalized.push_str(&line[..open]);
    normalized.push_str("[<time>]");
    normalized.push_str(&line[close + 1..]);
    normalized
}

// Helper function to run fe binary with specified args
pub(super) fn run_fe_main(args: &[&str]) -> (String, i32) {
    let out = run_fe_main_impl(args, None, &[]);
    (out.combined(), out.exit_code)
}

pub(super) struct FeOutput {
    pub(super) stdout: String,
    pub(super) stderr: String,
    pub(super) exit_code: i32,
}

impl FeOutput {
    /// Combined display format used by snapshot tests.
    pub(super) fn combined(&self) -> String {
        let mut out = String::new();
        if !self.stdout.is_empty() {
            out.push_str("=== STDOUT ===\n");
            out.push_str(&self.stdout);
        }
        if !self.stderr.is_empty() {
            if !out.is_empty() {
                out.push('\n');
            }
            out.push_str("=== STDERR ===\n");
            out.push_str(&self.stderr);
        }
        out.push_str(&format!("\n=== EXIT CODE: {} ===", self.exit_code));
        normalize_output(&out)
    }
}

pub(super) fn fe_binary() -> &'static str {
    env!("CARGO_BIN_EXE_fe")
}

pub(super) fn run_fe_main_impl(
    args: &[&str],
    cwd: Option<&Path>,
    extra_env: &[(&str, &str)],
) -> FeOutput {
    let mut cmd = Command::new(fe_binary());
    cmd.args(args)
        .env("NO_COLOR", "1")
        .env_remove("FE_BORROWCK_PROFILE")
        .env_remove("FE_BORROWCK_SUBGRAPHS");
    for (key, value) in extra_env {
        cmd.env(key, value);
    }
    if let Some(dir) = cwd {
        cmd.current_dir(dir);
    }
    let output = cmd
        .output()
        .unwrap_or_else(|_| panic!("Failed to run fe {args:?}"));

    FeOutput {
        stdout: normalize_output(&String::from_utf8_lossy(&output.stdout)),
        stderr: normalize_output(&String::from_utf8_lossy(&output.stderr)),
        exit_code: output.status.code().unwrap_or(-1),
    }
}
