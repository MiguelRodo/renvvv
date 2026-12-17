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
fn live_progress_preserves_json_and_cancellation() {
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
echo 'https://user:secret@host/' >&2
echo 'token=secret'
echo '1 restore pak 12' > "$(dirname "$3")/progress"
echo 'token=secret' >> "$(dirname "$3")/progress"
sleep 25
exit 1
"#,
        )
        .unwrap();
        fs::set_permissions(&script, fs::Permissions::from_mode(0o700)).unwrap();
        let mut launcher = Command::new(&bin)
            .current_dir(root)
            .env("TMPDIR", root)
            .args(["restore", "--json", "--rscript"])
            .arg(&script)
            .stderr(fs::File::create(root.join("stderr")).unwrap())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let start = Instant::now();
        let (event, timeout) = if signal == Signal::TERM {
            ("Last update: attempt 1  restore 12 packages via pak", 20)
        } else {
            ("restore 12 packages via pak", 5)
        };
        let request = loop {
            if let Ok(path) = fs::read_to_string(root.join("request"))
                && !path.trim().is_empty()
                && fs::read_to_string(root.join("stderr"))
                    .unwrap()
                    .contains(event)
            {
                break PathBuf::from(path.trim());
            }
            assert!(
                start.elapsed() < Duration::from_secs(timeout),
                "Missing progress before cancellation: {event}"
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
        let progress = fs::read_to_string(root.join("stderr")).unwrap();
        assert!(progress.contains("starting restore"));
        assert!(!progress.contains("secret"));
        if signal == Signal::TERM {
            assert!(progress.contains("restore still running"));
            assert!(progress.matches("restore 12 packages via pak").count() >= 2);
        }
        assert_eq!(output.status.code(), Some(1));
        let json: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
        assert_eq!(json["status"], "error");
        assert!(json["message"].as_str().unwrap().contains("cancelled"));
    }
}
