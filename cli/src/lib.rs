//! Shared command line and R transport for renv3 and renvvv.
use clap::{Arg, ArgAction, ArgMatches, Command, builder::NonEmptyStringValueParser};
use serde_json::{Value, json};
use std::{
    ffi::OsString,
    fs, path,
    process::{self, ExitCode, Stdio},
};

fn option(name: &'static str, help: &'static str) -> Arg {
    Arg::new(name)
        .long(name)
        .help(help)
        .value_parser(NonEmptyStringValueParser::new())
        .global(true)
}

fn command() -> Command {
    // clap global arguments discard earlier occurrences across subcommands.
    let library = option("library", "Target library (repeat for snapshot or status)")
        .global(false)
        .action(ArgAction::Append);
    let packages = Arg::new("packages")
        .value_name("PACKAGE")
        .num_args(1..)
        .value_parser(NonEmptyStringValueParser::new());
    let backend = Arg::new("backend")
        .long("backend")
        .value_parser(["native", "auto", "pak"])
        .help("Select the provisioning backend");
    let repo = Arg::new("repo")
        .long("repo")
        .value_name("NAME=URL")
        .action(ArgAction::Append)
        .help("Use a named package repository (repeatable)");
    Command::new("renv3")
        .bin_name("renv3")
        .version(env!("CARGO_PKG_VERSION"))
        .about("Provision R packages with renvvv")
        .subcommand_required(true)
        .arg(
            Arg::new("json")
                .long("json")
                .global(true)
                .action(ArgAction::SetTrue)
                .help("Emit one JSON result"),
        )
        .arg(option("project", "Project directory").default_value("."))
        .arg(option("profile", "renv profile"))
        .arg(option("cache", "renv cache directory"))
        .arg(library.clone())
        .arg(option("rscript", "Rscript executable").default_value("Rscript"))
        .arg(
            option("tool-library", "Library containing renvvv and its tools")
                .env("RENV3_TOOL_LIBRARY")
                .hide_env_values(true),
        )
        .subcommand(
            Command::new("snapshot")
                .arg(library.clone())
                .about("Snapshot installed packages into the project lockfile")
                .arg(packages.clone()),
        )
        .subcommand(
            Command::new("restore")
                .arg(library.clone())
                .about("Restore exact lockfile records")
                .arg(clap::arg!(--relaxed "Allow compatible alternatives").conflicts_with("update"))
                .arg(clap::arg!(--update "Run restore and update")),
        )
        .subcommand(
            Command::new("install")
                .arg(library.clone())
                .about("Install requested packages")
                .arg(packages.clone().required(true))
                .arg(backend.clone())
                .arg(repo.clone()),
        )
        .subcommand(
            Command::new("populate")
                .arg(library.clone())
                .about("Populate a development library without snapshotting"),
        )
        .subcommand(
            Command::new("update")
                .arg(library.clone())
                .about("Update project packages")
                .arg(backend.clone())
                .arg(repo.clone()),
        )
        .subcommand(
            Command::new("prewarm")
                .about("Warm the cache using a disposable library")
                .arg(backend),
        )
        .subcommand(
            Command::new("init")
                .about("Initialize the project")
                .arg(clap::arg!(--snapshot "Also snapshot the project")),
        )
        .subcommand(
            Command::new("cache")
                .about("Inspect the renv cache")
                .subcommand_required(true)
                .subcommand(
                    Command::new("list")
                        .about("List cache entries")
                        .arg(packages),
                ),
        )
        .subcommand(
            Command::new("status")
                .arg(library.clone())
                .about("Compare installed packages with project requirements"),
        )
        .subcommand(
            Command::new("upgrade")
                .arg(repo)
                .about("Upgrade the project renv pin, lockfile and activation script"),
        )
        .subcommand(Command::new("doctor").about("Report tool versions and paths"))
}

fn absolute(value: &String) -> Result<String, &'static str> {
    path::absolute(value)
        .ok()
        .and_then(|p| p.into_os_string().into_string().ok())
        .ok_or("Cannot resolve a path to absolute UTF-8.")
}

fn request(args: &ArgMatches) -> Result<Value, &'static str> {
    let (name, cmd) = args.subcommand().unwrap();
    let operation = match name {
        "restore" if cmd.get_flag("relaxed") => "restore_relaxed",
        "restore" if cmd.get_flag("update") => "restore_and_update",
        "cache" => "cache_list",
        _ => name,
    };
    let mut data =
        json!({"operation":operation, "project":absolute(args.get_one("project").unwrap())?});
    for key in ["tool-library", "cache"] {
        if let Some(value) = args.get_one(key) {
            data[key.replace('-', "_")] = json!(absolute(value)?);
        }
    }
    if data["tool_library"].is_null()
        && let Ok(exe) = std::env::current_exe()
        && let Some(prefix) = exe.ancestors().nth(2)
    {
        let tools = prefix.join("lib/renv3");
        if tools.is_dir() {
            data["tool_library"] = json!(
                tools
                    .to_str()
                    .ok_or("Tool library must have a UTF-8 path.")?
            );
        }
    }
    if let Some(profile) = args.get_one::<String>("profile") {
        data["profile"] = json!(profile);
    }
    let libraries = [args, cmd]
        .into_iter()
        .filter_map(|scope| scope.try_get_many("library").ok().flatten())
        .flatten()
        .map(absolute)
        .collect::<Result<Vec<_>, _>>()?;
    if !libraries.is_empty() {
        match name {
            "snapshot" | "status" => (),
            "install" | "restore" | "update" | "populate" if libraries.len() == 1 => (),
            "install" | "restore" | "update" | "populate" => {
                return Err("Specify only one --library for this command.");
            }
            _ => return Err("This command does not support --library."),
        }
        data["library"] = json!(libraries);
    }
    if let Ok(Some(backend)) = cmd.try_get_one::<String>("backend") {
        data["backend"] = json!(backend);
    }
    if let Ok(Some(repos)) = cmd.try_get_many::<String>("repo") {
        let mut entries = serde_json::Map::new();
        for pair in repos {
            let (key, url) = pair.split_once('=').ok_or("Expected --repo NAME=URL.")?;
            if key.trim().is_empty() || url.trim().is_empty() || entries.contains_key(key) {
                return Err("Expected unique repository names and nonempty URLs.");
            }
            entries.insert(key.to_owned(), json!(url));
        }
        data["repos"] = Value::Object(entries);
    }
    if name == "init" && cmd.get_flag("snapshot") {
        data["snapshot"] = json!(true);
    }
    let leaf = cmd.subcommand().map_or(cmd, |(_, sub)| sub);
    if let Ok(Some(packages)) = leaf.try_get_many::<String>("packages") {
        data["packages"] = json!(packages.collect::<Vec<_>>());
    }
    Ok(data)
}

#[cfg(unix)]
fn wait_for_r(
    mut child: process::Child,
    signals: &mut signal_hook::iterator::Signals,
) -> Result<process::ExitStatus, &'static str> {
    use rustix::process::{Pid, Signal, kill_process_group};
    use std::{thread, time::Duration};

    loop {
        if let Some(signal) = signals.pending().next() {
            let group = Pid::from_child(&child);
            let signal = if signal == signal_hook::consts::SIGINT {
                Signal::INT
            } else {
                Signal::TERM
            };
            let _ = kill_process_group(group, signal);
            // Keep the leader unreaped until escalation so its group ID cannot be reused.
            thread::sleep(Duration::from_secs(1));
            let _ = kill_process_group(group, Signal::KILL);
            child
                .wait()
                .map_err(|_| "Cannot wait for cancelled Rscript.")?;
            return Err("Rscript operation cancelled.");
        }
        if let Some(status) = child.try_wait().map_err(|_| "Cannot wait for Rscript.")? {
            return Ok(status);
        }
        thread::sleep(Duration::from_millis(25));
    }
}

fn dispatch(rscript: &str, data: &Value) -> Result<Value, &'static str> {
    #[cfg(unix)]
    let mut signals = {
        use signal_hook::{
            consts::{SIGINT, SIGTERM},
            iterator::Signals,
        };
        Signals::new([SIGINT, SIGTERM]).map_err(|_| "Cannot install cancellation handlers.")?
    };
    let mut builder = tempfile::Builder::new();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        builder.permissions(fs::Permissions::from_mode(0o700));
    }
    let dir = builder
        .prefix("renv3-")
        .tempdir()
        .map_err(|_| "Cannot create a temporary directory.")?;
    let script = dir.path().join("dispatch.R");
    let input = dir.path().join("request.json");
    let output = dir.path().join("result.json");
    fs::write(&script, include_str!("../dispatch.R"))
        .and_then(|_| fs::write(&input, data.to_string()))
        .map_err(|_| "Cannot write temporary R script or request.")?;
    let mut child = process::Command::new(rscript);
    if let Some(tools) = data["tool_library"].as_str() {
        child.env("RENV3_TOOL_LIBRARY", tools);
    }
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        child.process_group(0);
        if signals.pending().next().is_some() {
            return Err("Rscript operation cancelled.");
        }
    }
    // Package startup code and installers may print credentials on either stream.
    let child = child
        .arg("--vanilla")
        .args([&script, &input, &output])
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .map_err(|_| "Cannot launch Rscript. Install R or set --rscript to its executable.")?;
    #[cfg(unix)]
    let status = wait_for_r(child, &mut signals)?;
    #[cfg(not(unix))]
    let status = {
        let mut child = child;
        child.wait().map_err(|_| "Cannot wait for Rscript.")?
    };
    if !status.success() {
        return Err(
            "Rscript failed. Check the R installation and make sure jsonlite is in the tool library.",
        );
    }
    let result: Value = fs::read(output).ok().and_then(|bytes| serde_json::from_slice(&bytes).ok())
        .ok_or("Missing or invalid Rscript result. Check that jsonlite is installed in the tool library.")?;
    if result["protocol"] != 1
        || result["operation"] != data["operation"]
        || !matches!(
            result["status"].as_str(),
            Some("complete" | "partial" | "failed" | "error")
        )
    {
        return Err("Unexpected Rscript response. Check the renvvv version.");
    }
    Ok(result)
}

fn human(value: &Value) -> String {
    match value {
        Value::String(text) => text.clone(),
        Value::Object(fields) => fields
            .iter()
            .filter(|(_, value)| !value.is_null())
            .map(|(key, value)| format!("{key}={}", human(value)))
            .collect::<Vec<_>>()
            .join("  "),
        Value::Array(rows) => rows.iter().map(human).collect::<Vec<_>>().join("\n  "),
        other => other.to_string(),
    }
}

fn package_lines(rows: &[Value]) -> Vec<String> {
    let mut lines = Vec::new();
    let mut counts = std::collections::BTreeMap::new();
    let mut library = None;
    for row in rows {
        if let Some(path) = row["library"].as_str()
            && library != Some(path)
        {
            lines.push(format!("library  {path}"));
            library = Some(path);
        }
        let package = row["package"].as_str().unwrap_or("?");
        let state = row["outcome"]
            .as_str()
            .or(row["state"].as_str())
            .unwrap_or("unknown");
        let (outcome, version) = state.split_once('@').unwrap_or((state, ""));
        *counts.entry(outcome).or_insert(0usize) += 1;
        let requested = row["requested"]["version"]
            .as_str()
            .or(row["requested"].as_str())
            .or(row["requested_version"].as_str());
        let actual = row["after"]["version"]
            .as_str()
            .or(row["actual_version"].as_str())
            .or(if outcome == "exact" { requested } else { None })
            .unwrap_or(version);
        let mut line = format!("  {package}  {actual}  {outcome}");
        if let Some(need) = requested
            && need != actual
        {
            line.push_str(&format!(" (requested {need})"));
        }
        if let Some(reason) = row["reason"]
            .as_str()
            .or(row["usability"]["reason"].as_str())
        {
            let first = reason
                .lines()
                .next()
                .unwrap_or("")
                .chars()
                .take(180)
                .collect::<String>();
            line.push_str(&format!("  {first}"));
        } else if !row["blocked_by"].is_null() {
            line.push_str(&format!("  blocked by {}", human(&row["blocked_by"])));
        }
        lines.push(line);
    }
    let summary = counts
        .into_iter()
        .map(|(name, n)| format!("{n} {name}"))
        .collect::<Vec<_>>()
        .join(", ");
    lines.push(format!("{} total  {summary}", rows.len()));
    lines
}

fn summary(result: &Value) -> String {
    let operation = result["operation"].as_str().unwrap_or("?");
    let status = result["status"].as_str().unwrap_or("?");
    let mut lines = vec![format!("{operation} {status}")];
    for key in [
        "project",
        "profile",
        "libraries",
        "library",
        "lockfile",
        "renv_pin",
        "candidate",
        "snapshot",
        "snapshot_error",
        "omitted",
        "unresolved",
        "entries",
        "changed",
        "before",
        "installed",
    ] {
        let value = &result[key];
        if value.is_null() || (key == "candidate" && value == &result["lockfile"]) {
            continue;
        }
        let text = human(value);
        if !text.is_empty() {
            lines.push(format!("{key}  {text}"));
        }
    }
    let missing = &result["scan"]["unresolved"];
    if missing.as_object().is_some_and(|m| !m.is_empty()) {
        lines.push(format!("unresolved  {}", human(missing)));
    }
    if operation == "doctor" {
        for key in ["versions", "cache"] {
            lines.push(format!("{key}  {}", human(&result[key])));
        }
    }
    if let Some(phases) = result["phases"].as_object() {
        lines.extend(phases.values().map(summary));
    } else if let Some(records) = result["packages"].as_object() {
        for (name, record) in records {
            lines.push(format!(
                "  {name}  {}",
                record["Version"].as_str().unwrap_or("?")
            ));
        }
        lines.push(format!("{} records", records.len()));
    } else if let Some(rows) = result["packages"].as_array() {
        if operation == "status" {
            lines.push(format!(
                "{:<24} {:<14} {:<14} Discovered",
                "Package", "Installed", "Locked"
            ));
            for row in rows {
                lines.push(format!(
                    "{:<24} {:<14} {:<14} {}",
                    row["package"].as_str().unwrap_or("?"),
                    row["installed"].as_str().unwrap_or("-"),
                    row["locked"].as_str().unwrap_or("-"),
                    if row["discovered"] == true {
                        "yes"
                    } else {
                        "no"
                    }
                ));
            }
            lines.push(format!("{} total", rows.len()));
        } else {
            lines.extend(package_lines(rows));
        }
    }
    lines.join("\n")
}

fn report(result: Value, machine: bool) -> ExitCode {
    let status = result["status"].as_str().unwrap();
    if machine {
        println!("{result}");
    } else if status == "error" {
        eprintln!(
            "renv3: {}",
            result["message"].as_str().unwrap_or("R operation failed.")
        );
    } else {
        println!("{}", summary(&result));
    }
    match status {
        "complete" => ExitCode::SUCCESS,
        "partial" | "failed" => ExitCode::from(2),
        _ => ExitCode::FAILURE,
    }
}

/// Run a complete CLI argument vector, including the program name.
pub fn run(argv: impl IntoIterator<Item = OsString>) -> ExitCode {
    let argv: Vec<_> = argv.into_iter().collect();
    let args = match command().try_get_matches_from(&argv) {
        Ok(args) => args,
        Err(error) if !error.use_stderr() => {
            let _ = error.print();
            return ExitCode::SUCCESS;
        }
        Err(_) => {
            // clap's detailed errors may echo secrets from package URLs.
            let machine = argv
                .iter()
                .take_while(|a| *a != "--")
                .any(|a| a == "--json");
            return report(
                json!({"protocol":1,"status":"error","message":"Invalid command or arguments. See renv3 --help."}),
                machine,
            );
        }
    };
    let result = match request(&args) {
        Ok(data) => dispatch(args.get_one::<String>("rscript").unwrap(), &data)
            .unwrap_or_else(|message| json!({"protocol":1,"operation":data["operation"],"status":"error","message":message})),
        Err(message) => json!({"protocol":1,"status":"error","message":message}),
    };
    report(result, args.get_flag("json"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(args: &[&str]) -> Result<Value, &'static str> {
        let matches = command()
            .try_get_matches_from(["renv3"].iter().chain(args))
            .map_err(|_| "invalid")?;
        request(&matches)
    }

    #[test]
    fn concise_results_keep_failures_and_substitutions() {
        let result = json!({"operation":"restore_relaxed","status":"partial",
        "attempt_log":[{"warnings":"noise"}],
        "packages":[
            {"package":"a","library":"/lib","outcome":"substituted","requested":{"version":"1.0"},"after":{"version":"2.0"}},
            {"package":"b","library":"/lib","outcome":"missing","reason":"Installation failed."}
        ]});
        let text = summary(&result);
        assert!(text.contains("a  2.0  substituted (requested 1.0)"));
        assert!(text.contains("Installation failed."));
        assert_eq!(text.matches("/lib").count(), 1);
        assert!(text.contains("2 total  1 missing, 1 substituted"));
        assert!(!text.contains("noise"));
    }

    #[test]
    fn policy_is_explicit() {
        assert_eq!(parse(&["restore"]).unwrap()["operation"], "restore");
        assert_eq!(
            parse(&["restore", "--relaxed"]).unwrap()["operation"],
            "restore_relaxed"
        );
        assert_eq!(
            parse(&["restore", "--update"]).unwrap()["operation"],
            "restore_and_update"
        );
        assert!(parse(&["restore", "--relaxed", "--update"]).is_err());
        assert!(parse(&["restore", "--backend", "pak"]).is_err());
        assert!(parse(&["restore", "--library", "a", "--library", "b"]).is_err());
        assert!(parse(&["--library", "a", "restore", "--library", "b"]).is_err());
        assert!(parse(&["upgrade", "--library", "a"]).is_err());
        assert_eq!(parse(&["upgrade"]).unwrap()["operation"], "upgrade");
        assert!(parse(&["prewarm", "--library", "a"]).is_err());
    }

    #[test]
    fn preserves_order_and_special_characters() {
        let snapshot = parse(&[
            "--library",
            "one space",
            "snapshot",
            "--library",
            "two",
            "pkg",
        ])
        .unwrap();
        assert_eq!(
            snapshot["library"],
            json!([
                path::absolute("one space").unwrap(),
                path::absolute("two").unwrap()
            ])
        );
        assert_eq!(snapshot["packages"], json!(["pkg"]));
        let install = parse(&[
            "install",
            "--repo",
            "local=file:///a=b",
            "--repo",
            "CRAN=https://example.test",
            "--backend",
            "native",
            "pkg;$(test)",
        ])
        .unwrap();
        assert_eq!(
            install["repos"].to_string(),
            r#"{"local":"file:///a=b","CRAN":"https://example.test"}"#
        );
        assert_eq!(install["packages"], json!(["pkg;$(test)"]));
        assert_eq!(install["backend"], "native");
        assert!(parse(&["install", "--repo", "a=1", "--repo", "a=2", "pkg"]).is_err());
    }
}
