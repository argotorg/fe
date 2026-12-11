//! One QF_BV query per feasibility check. Each path carries its own input
//! declarations and SSA definitions, including through calls and loop iterations.
use std::{
    fmt::Write as _,
    io::Write as _,
    process::{Command, Stdio},
};

#[derive(Clone, Default)]
pub(crate) struct Query {
    definitions: String,
    values: usize,
    inputs: Vec<String>,
}

impl Query {
    pub fn input(&mut self, bits: u16) -> String {
        let name = format!("input{}", self.inputs.len());
        writeln!(self.definitions, "(declare-const {name} (_ BitVec {bits}))").unwrap();
        self.inputs.push(name.clone());
        name
    }

    pub fn define(&mut self, bits: u16, expression: String) -> String {
        let name = format!("v{}", self.values);
        self.values += 1;
        writeln!(
            self.definitions,
            "(define-fun {name} () (_ BitVec {bits}) {expression})"
        )
        .unwrap();
        name
    }

    pub fn assume(&mut self, condition: &str) {
        writeln!(self.definitions, "(assert {condition})").unwrap();
    }

    fn run(&self, get_inputs: bool) -> Result<String, String> {
        let mut script = format!("(set-logic QF_BV)\n{}(check-sat)\n", self.definitions);
        if get_inputs && !self.inputs.is_empty() {
            writeln!(script, "(get-value ({}))", self.inputs.join(" ")).unwrap();
        }
        let mut child = Command::new("z3")
            .args(["-in", "-smt2", "-T:30"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .map_err(|e| format!("could not start z3: {e}"))?;
        let write = child.stdin.take().unwrap().write_all(script.as_bytes());
        let output = child.wait_with_output().map_err(|e| e.to_string())?;
        write.map_err(|e| format!("could not write to z3: {e}"))?;
        let stdout = String::from_utf8_lossy(&output.stdout);
        if !output.status.success() || !output.stderr.is_empty() || stdout.contains("(error") {
            return Err(format!(
                "z3 failed: {stdout}{}",
                String::from_utf8_lossy(&output.stderr)
            ));
        }
        Ok(stdout.trim().to_owned())
    }

    pub fn feasible(&self) -> Result<bool, String> {
        match self.run(false)?.as_str() {
            "sat" => Ok(true),
            "unsat" => Ok(false),
            other => Err(format!("inconclusive z3 response: {other}")),
        }
    }

    // Called only for a feasible path. The inputs requested are scalar
    // bit-vectors, printed by Z3 as binary or hexadecimal literals.
    pub fn witness(&self) -> Result<Vec<(String, String)>, String> {
        let output = self.run(true)?;
        let mut tokens = output
            .split(|c: char| c.is_whitespace() || c == '(' || c == ')')
            .filter(|t| !t.is_empty());
        if tokens.next() != Some("sat") {
            return Err(format!("no z3 model: {output}"));
        }
        let mut inputs = Vec::new();
        for name in &self.inputs {
            if tokens.next() != Some(name) {
                return Err(format!("missing {name} in z3 model: {output}"));
            }
            let value = tokens.next().ok_or("missing z3 model value")?;
            let value = if let Some(hex) = value.strip_prefix("#x") {
                let digits = hex.trim_start_matches('0');
                format!("0x{}", if digits.is_empty() { "0" } else { digits })
            } else if let Some(binary) = value.strip_prefix("#b") {
                format!("0b{binary}")
            } else {
                return Err(format!("unexpected z3 model value: {value}"));
            };
            inputs.push((name.clone(), value));
        }
        if tokens.next().is_some() {
            return Err(format!("unexpected z3 model: {output}"));
        }
        Ok(inputs)
    }
}
