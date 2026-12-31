use serde_json::Value;
use std::{
    io::Write,
    path::PathBuf,
    process::{Command, Output, Stdio},
};

struct Fixture(tempfile::TempDir);

impl Fixture {
    fn new() -> Self {
        Self(tempfile::tempdir().unwrap())
    }

    fn write(&self, name: &str, source: &str) -> PathBuf {
        let path = self.0.path().join(name);
        std::fs::write(&path, source).unwrap();
        path
    }

    fn trace(&self, arguments: &[&str], input: impl AsRef<[u8]>) -> Output {
        let mut child = Command::new(env!("CARGO_BIN_EXE_zydeco"))
            .current_dir(self.0.path())
            .arg("trace")
            .args(arguments)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        // A command that refuses its options may be gone before it gets this.
        let _ = child.stdin.take().unwrap().write_all(input.as_ref());
        child.wait_with_output().unwrap()
    }
}

/// The kind of every event, with the name of a pass.
fn events(output: &Output) -> Vec<String> {
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    let lines = std::str::from_utf8(&output.stdout).unwrap().lines();
    let events = lines.map(|line| serde_json::from_str::<Value>(line).unwrap());
    let name =
        |event: &Value| event["name"].as_str().or(event["event"].as_str()).map(str::to_owned);
    events.map(|event| name(&event).unwrap()).collect()
}

#[test]
fn a_draft_is_traced_in_its_project_before_it_is_a_file() {
    let fixture = Fixture::new();
    fixture.write("workspace.zy", r#"@[discover(include("code.zy"))] ()"#);
    fixture.write("code.zy", "@[package(library, name(code))] 0");
    let draft = r#"param (/process) : @(import("lib/std/builtin.zy")) in
let code = @(import(code)) in
! process/exit code"#;
    let options = ["--stdin", "draft.zy", "--sps-passes", "normalize"];
    let output = fixture.trace(&options, draft);
    assert_eq!(events(&output), ["start", "check", "lower", "normalize", "close"]);
    let output = fixture.trace(&[&options[..], &["--run"]].concat(), draft);
    let run = "evaluation";
    assert_eq!(
        events(&output),
        ["start", "check", run, "lower", run, "normalize", run, "close", run]
    );
    // This fragment has a name for every stack that it builds.
    let output = fixture.trace(&[&options[..], &["--sps-fragment", "full"]].concat(), draft);
    assert!(String::from_utf8_lossy(&output.stdout).contains("let • = arg(0) :: • in"));
    // Without the text, there is nothing to trace.
    let output = fixture.trace(&["draft.zy"], draft);
    assert!(!output.status.success() && output.stdout.is_empty());
    assert!(String::from_utf8_lossy(&output.stderr).contains("draft.zy"));
}

#[test]
fn a_pass_that_does_not_exist_is_refused_before_the_program_is_read() {
    let options = ["--stdin", "draft.zy", "--sps-passes", "tidy"];
    let output = Fixture::new().trace(&options, b"not a text: \xff");
    let message = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success() && message.contains("tidy"), "{message}");
}
