use std::{fs, process::Command};

#[test]
fn word_prefix_out_of_range_const_lengths_fail_compile() {
    let dir = tempfile::tempdir().unwrap();
    for len in [0usize, 33] {
        let path = dir.path().join(format!("word_prefix_{len}.fe"));
        fs::write(
            &path,
            format!(
                "use core::WordPrefix\n\
                 #[test]\n\
                 fn bad() {{\n\
                     let _ = WordPrefix<{len}>::from_word(1)\n\
                 }}\n"
            ),
        )
        .unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_fe"))
            .args(["test", "--color", "never"])
            .arg(&path)
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success(),
            "expected WordPrefix<{len}> to fail compilation, got stdout:\n{stdout}\nstderr:\n{stderr}"
        );
        let combined = format!("{stdout}\n{stderr}");
        assert!(
            combined.contains("assertion failed in const context")
                && combined.contains("assert!(n > 0 && n <= 32)"),
            "expected structured const assertion failure for WordPrefix<{len}>, got stdout:\n{stdout}\nstderr:\n{stderr}"
        );
    }
}
