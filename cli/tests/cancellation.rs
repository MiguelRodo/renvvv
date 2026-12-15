#![cfg(unix)]

use rustix::process::{Pid, Signal, kill_process, test_kill_process};
use std::{
    env, fs,
    os::unix::fs::PermissionsExt,
    path::PathBuf,
    process::{Command, Stdio},
    thread,
    time::{Duration, Instant},
};

#[test]
fn launcher_forwards_interrupt_and_termination_and_cleans_up() {
    let bin = env::var_os("RENV3_TEST_BIN_DIR")
        .map(|dir| PathBuf::from(dir).join("renv3"))
        .unwrap_or_else(|| PathBuf::from(env!("CARGO_BIN_EXE_renv3")));
    for (signal, expected) in [(Signal::INT, "INT"), (Signal::TERM, "TERM")] {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        let script = root.join("fake Rscript");
        fs::write(
            &script,
            r#"#!/bin/sh
trap 'echo TERM > received; exit 0' TERM
trap 'echo INT > received; exit 0' INT
echo $$ > pid
echo "$3" > request
sleep 15
exit 1
"#,
        )
        .unwrap();
        fs::set_permissions(&script, fs::Permissions::from_mode(0o700)).unwrap();
        let mut launcher = Command::new(&bin)
            .current_dir(root)
            .env("TMPDIR", root)
            .args(["doctor", "--json", "--rscript"])
            .arg(&script)
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let start = Instant::now();
        let request = loop {
            if let Ok(path) = fs::read_to_string(root.join("request"))
                && !path.trim().is_empty()
            {
                break PathBuf::from(path.trim());
            }
            assert!(
                start.elapsed() < Duration::from_secs(5),
                "Rscript did not start"
            );
            thread::sleep(Duration::from_millis(20));
        };
        let pid = Pid::from_raw(
            fs::read_to_string(root.join("pid"))
                .unwrap()
                .trim()
                .parse()
                .unwrap(),
        )
        .unwrap();
        assert!(request.exists());
        kill_process(Pid::from_child(&launcher), signal).unwrap();
        let start = Instant::now();
        while launcher.try_wait().unwrap().is_none() {
            assert!(
                start.elapsed() < Duration::from_secs(5),
                "cancellation timed out"
            );
            thread::sleep(Duration::from_millis(20));
        }
        let output = launcher.wait_with_output().unwrap();
        assert_eq!(test_kill_process(pid), Err(rustix::io::Errno::SRCH));
        assert_eq!(
            fs::read_to_string(root.join("received")).unwrap().trim(),
            expected
        );
        assert!(!request.parent().unwrap().exists());
        assert_eq!(output.status.code(), Some(1));
        let json: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
        assert_eq!(json["status"], "error");
        assert!(json["message"].as_str().unwrap().contains("cancelled"));
    }
}
