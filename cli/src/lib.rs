//! Shared command line and R transport for renv3 and renvvv.
use clap::{Arg, ArgAction, ArgMatches, Command, builder::NonEmptyStringValueParser};
use serde_json::{Value, json};
use std::{
    ffi::OsString,
    fs,
    io::{BufRead, BufReader, Read, Seek, SeekFrom, Write},
    path,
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
    let rules = || {
        let repeated = |name, help| option(name, help).global(false).action(ArgAction::Append);
        [
            repeated("roots", "Select package roots (repeatable)")
                .long("packages")
                .value_name("PACKAGE")
                .value_delimiter(',')
                .num_args(1..),
            repeated(
                "exclude",
                "Omit a root unless needed as a dependency (repeatable)",
            )
            .value_name("PACKAGE")
            .value_delimiter(','),
            repeated(
                "skip",
                "Protect a package even as a dependency (repeatable)",
            )
            .value_name("PACKAGE")
            .value_delimiter(','),
            repeated(
                "limit",
                "Cap movement at exact, patch, minor or major (repeatable)",
            )
            .value_name("[PACKAGE=]LIMIT"),
            repeated(
                "pin",
                "Require exact, a version, or FIELD:VALUE (commit, sha256, source or version). Use locked for original evidence",
            )
            .value_name("PACKAGE=VERSION|exact|FIELD:VALUE"),
            option("policy", "Read one-off rules from a JSON file")
                .global(false)
                .value_name("FILE"),
        ]
    };
    let backend = Arg::new("backend")
        .long("backend")
        .value_parser(["native", "auto", "pak"])
        .help("Select the provisioning backend");
    let bioc = option(
        "bioc",
        "Target a compatible Bioconductor release during population",
    )
    .global(false)
    .value_name("RELEASE");
    let dev = clap::arg!(--dev "Include development dependencies such as Suggests");
    let extra = Arg::new("extra")
        .long("extra")
        .value_name("PACKAGE")
        .value_parser(NonEmptyStringValueParser::new())
        .action(ArgAction::Append)
        .help("Discover an additional package by name (repeatable)");
    let repo = Arg::new("repo")
        .long("repo")
        .value_name("NAME=URL")
        .action(ArgAction::Append)
        .help("Use a named package repository (repeatable)");
    let upgrade = Arg::new("upgrade")
        .value_name("stable|main|VERSION")
        .help("Update the renv pin and activation script using stable (default), main, or an exact release");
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
        .arg(clap::arg!(--quiet "Hide progress and strategy explanations").global(true))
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
                .args(rules())
                .arg(library.clone())
                .about("Snapshot installed packages into the project lockfile")
                .arg(packages.clone().conflicts_with("roots")),
        )
        .subcommand(
            Command::new("restore")
                .args(rules())
                .arg(library.clone())
                .about("Try exact pins first, then repair unresolved packages and their required prerequisites")
                .after_help("Plain restore honors RENVVV_RESTORE_POLICY (default exact_then_newer).")
                .arg(repo.clone().conflicts_with_all(["relaxed", "update"]))
                .arg(packages.clone().conflicts_with("roots").help("Restore only these roots and their dependencies"))
                .arg(Arg::new("git-source")
                    .long("git-source")
                    .value_name("PACKAGE=PATH")
                    .action(ArgAction::Append)
                    .conflicts_with_all(["relaxed", "update"])
                    .help("Read the locked commit from a matching local checkout (repeatable)"))
                .arg(clap::arg!(--exact "Restore only exact lockfile pins"))
                .arg(clap::arg!(--relaxed "Discover dependencies and allow compatible upgrades to meet minimum versions"))
                .arg(clap::arg!(--update "Run restore and update"))
                .arg(dev.clone().requires("relaxed").conflicts_with_all(["exact", "update"]))
                .arg(extra.clone().requires("relaxed").conflicts_with_all(["exact", "update"]))
                .arg(bioc.clone().requires("relaxed").conflicts_with_all(["exact", "update"]))
                .group(clap::ArgGroup::new("mode").args(["exact", "relaxed", "update"])),
        )
        .subcommand(
            Command::new("install")
                .args(rules())
                .arg(library.clone())
                .about("Install requested packages")
                .arg(packages.clone().required_unless_present("roots").conflicts_with("roots"))
                .arg(backend.clone())
                .arg(repo.clone()),
        )
        .subcommand(
            Command::new("populate")
                .args(rules())
                .arg(dev.clone())
                .arg(extra.clone())
                .arg(bioc)
                .arg(library.clone())
                .about("Populate a development library without snapshotting"),
        )
        .subcommand(
            Command::new("update")
                .args(rules())
                .arg(library.clone())
                .about("Update project packages")
                .arg(clap::arg!(--check "Review repository candidates without installing packages"))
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
                .args(rules())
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
                .arg(clap::arg!(--load "Try loading trusted packages in separate R processes"))
                .about("Compare installed, locked and required packages offline"),
        )
        .subcommand(
            Command::new("setup")
                .args(rules())
                .arg(dev)
                .arg(extra)
                .about("Initialize, restore, populate and snapshot verified packages even on partial success")
                .arg(clap::arg!(--"no-snapshot" "Skip the final snapshot (an explicit upgrade still changes the renv pin)"))
                .arg(library)
                .arg(repo.clone())
                .arg(upgrade.clone().long("upgrade").num_args(0..=1).default_missing_value("stable"))
                .arg(clap::arg!(--update "Update packages after population")),
        )
        .subcommand(
            Command::new("upgrade")
                .args(rules().into_iter().filter(|arg| !matches!(arg.get_id().as_str(), "roots" | "exclude")))
                .arg(upgrade.default_value("stable"))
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
        "restore" if cmd.get_flag("exact") => "restore_exact",
        "restore" if cmd.get_flag("relaxed") => "restore_relaxed",
        "restore" if cmd.get_flag("update") => "restore_and_update",
        "cache" => "cache_list",
        _ => name,
    };
    let mut data =
        json!({"operation":operation, "project":absolute(args.get_one("project").unwrap())?});
    // --vanilla clears R_ENVIRON. Preserve explicit opt-outs and avoid project-relative files.
    if let Some(site) = std::env::var_os("R_ENVIRON") {
        let path = path::Path::new(&site);
        data["site"] = if path.is_absolute() && path.is_file() {
            json!(path.to_str().ok_or("The site path must be UTF-8.")?)
        } else {
            json!("")
        };
    }
    // --vanilla also clears R_PROFILE. Only R's own site path is eligible.
    if let Some(profile) = std::env::var_os("R_PROFILE") {
        data["site_profile"] = json!(profile.to_str().unwrap_or_default());
    }
    data["quiet"] = json!(args.get_flag("quiet"));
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
            "install" | "restore" | "update" | "populate" | "setup" if libraries.len() == 1 => (),
            "install" | "restore" | "update" | "populate" | "setup" => {
                return Err("Specify only one --library for this command.");
            }
            _ => return Err("This command does not support --library."),
        }
        data["library"] = json!(libraries);
    }
    if let Ok(Some(sources)) = cmd.try_get_many::<String>("git-source") {
        let mut entries = serde_json::Map::new();
        for pair in sources {
            let (name, path) = pair
                .split_once('=')
                .ok_or("Expected --git-source PACKAGE=PATH.")?;
            if name.is_empty() || path.is_empty() || entries.contains_key(name) {
                return Err("Expected unique package names and nonempty Git checkout paths.");
            }
            entries.insert(name.to_owned(), json!(path));
        }
        data["git_sources"] = Value::Object(entries);
    }
    if let Ok(Some(bioc)) = cmd.try_get_one::<String>("bioc") {
        data["bioc"] = json!(bioc);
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
    if let Ok(Some(version)) = cmd.try_get_one::<String>("upgrade") {
        if !libraries.is_empty() {
            return Err("Cannot combine --upgrade with --library.");
        }
        if !matches!(version.as_str(), "stable" | "main")
            && (version.split('.').count() != 3
                || !version
                    .split('.')
                    .all(|part| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit())))
        {
            return Err("Expected stable, main, or a release version such as 1.1.5.");
        }
        data["upgrade"] = json!(version);
    }
    if name == "status" {
        data["check_load"] = json!(cmd.get_flag("load"));
    }
    if matches!(operation, "setup" | "populate" | "restore_relaxed") {
        data["dev"] = json!(cmd.get_flag("dev"));
        if let Some(extra) = cmd.get_many::<String>("extra") {
            data["extra"] = json!(extra.collect::<Vec<_>>());
        }
    }
    if name == "setup" {
        data["update"] = json!(cmd.get_flag("update"));
        data["snapshot"] = json!(!cmd.get_flag("no-snapshot"));
    }
    if name == "init" && cmd.get_flag("snapshot") {
        data["snapshot"] = json!(true);
    }
    if name == "update" && cmd.get_flag("check") {
        data["check"] = json!(true);
    }
    let leaf = cmd.subcommand().map_or(cmd, |(_, sub)| sub);
    for key in ["packages", "roots", "exclude", "skip"] {
        if let Ok(Some(values)) = leaf.try_get_many::<String>(key) {
            let field = if key == "roots" { "packages" } else { key };
            data[field] = json!(values.collect::<Vec<_>>());
        }
    }
    if let Ok(Some(path)) = cmd.try_get_one("policy") {
        data["policy"] = json!(absolute(path)?);
    }
    for (key, field) in [("limit", "limits"), ("pin", "pins")] {
        if let Ok(Some(values)) = cmd.try_get_many::<String>(key) {
            let mut rules = serde_json::Map::new();
            for value in values {
                if let Some((pkg, bound)) = value.split_once('=') {
                    if pkg.is_empty() || bound.is_empty() {
                        return Err("Expected a package and nonempty value for each rule.");
                    }
                    if key == "limit" {
                        if rules.insert(pkg.to_owned(), json!(bound)).is_some() {
                            return Err("Duplicate package limit.");
                        }
                        continue;
                    }
                    let (field, identity) = match bound {
                        "exact" => ("exact", Value::Bool(true)),
                        _ => match bound.split_once(':') {
                            Some((field @ ("version" | "source" | "commit" | "sha256"), value))
                                if !value.is_empty() =>
                            {
                                (field, json!(value))
                            }
                            Some(_) => return Err("Unknown or empty pin field."),
                            None => ("version", json!(bound)),
                        },
                    };
                    let pin = rules.entry(pkg).or_insert_with(|| json!({}));
                    if !pin[field].is_null() {
                        return Err("Duplicate package pin field.");
                    }
                    pin[field] = identity;
                } else if key == "limit" && data["limit"].is_null() {
                    data["limit"] = json!(value);
                } else {
                    return Err(
                        "Expected at most one global limit and PACKAGE=VALUE for other rules.",
                    );
                }
            }
            if !rules.is_empty() {
                data[field] = Value::Object(rules);
            }
        }
    }
    Ok(data)
}

// R appends complete lines. Resume at the last newline so a partial write can
// finish on the next poll. Bound memory even for malformed progress records.
fn progress_messages(path: &path::Path, offset: &mut u64, mut emit: impl FnMut(String)) {
    let Ok(mut file) = fs::File::open(path) else {
        return;
    };
    if file.seek(SeekFrom::Start(*offset)).is_err() {
        return;
    }
    let mut reader = BufReader::new(file);
    let mut line = Vec::new();
    let mut bytes = 0;
    loop {
        line.clear();
        let Ok(n) = reader.by_ref().take(1024).read_until(b'\n', &mut line) else {
            return;
        };
        bytes += n;
        if !line.ends_with(b"\n") {
            if n < 1024 {
                return;
            }
            continue;
        }
        *offset += bytes as u64;
        let oversized = bytes != n;
        bytes = 0;
        if !oversized
            && let Ok(text) = std::str::from_utf8(&line[..n - 1])
            && let Some(message) = progress_message(text.strip_suffix('\r').unwrap_or(text))
        {
            emit(message);
        }
    }
}

fn progress_message(line: &str) -> Option<String> {
    if let Some(message) = line.strip_prefix("strategy ") {
        let lower = message.to_ascii_lowercase();
        if message.is_empty()
            || message.len() > 512
            || !message.bytes().all(|b| b == b' ' || b.is_ascii_graphic())
            || message.contains("://")
            || message.contains(['@', '='])
            || [
                "token",
                "password",
                "secret",
                "authorization",
                "bearer",
                "api_key",
            ]
            .iter()
            .any(|key| lower.contains(key))
        {
            return None;
        }
        return Some(message.to_owned());
    }
    let mut fields = line.split(' ');
    let id = fields.next()?.parse::<u32>().ok()?;
    let kind = fields.next()?;
    let backend = fields.next()?;
    let label = fields.next()?;
    if fields.next().is_some()
        || !matches!(kind, "install" | "restore" | "update" | "cache")
        || !matches!(backend, "pak" | "renv" | "renv-cache" | "BiocManager")
    {
        return None;
    }
    let target = if let Ok(count) = label.parse::<u32>() {
        format!("{count} package{}", if count == 1 { "" } else { "s" })
    } else if label.len() <= 64
        && label.as_bytes().first()?.is_ascii_alphabetic()
        && label
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'.')
    {
        label.to_string()
    } else {
        return None;
    };
    Some(format!("attempt {id}  {kind} {target} via {backend}"))
}

fn wait_for_r(
    mut child: process::Child,
    #[cfg(unix)] signals: &mut signal_hook::iterator::Signals,
    operation: &str,
    quiet: bool,
    progress: &path::Path,
) -> Result<process::ExitStatus, &'static str> {
    #[cfg(unix)]
    use rustix::process::{Pid, Signal, kill_process_group};
    use std::{
        thread,
        time::{Duration, Instant},
    };

    let show = !quiet
        && matches!(
            operation,
            "restore"
                | "restore_exact"
                | "snapshot"
                | "restore_relaxed"
                | "restore_and_update"
                | "populate"
                | "install"
                | "update"
                | "prewarm"
                | "init"
                | "setup"
                | "upgrade"
        );
    let start = Instant::now();
    let mut last = start;
    let mut latest = String::new();
    let mut offset = 0;
    let mut poll = start;
    // A closed stderr must not abandon a running installer.
    let mut stderr = std::io::stderr().lock();
    if show {
        let _ = writeln!(stderr, "renv3: starting {operation}");
    }
    loop {
        #[cfg(unix)]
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
        let status = child.try_wait().map_err(|_| "Cannot wait for Rscript.")?;
        if show && (status.is_some() || Instant::now() >= poll) {
            poll = Instant::now() + Duration::from_millis(200);
            progress_messages(progress, &mut offset, |message| {
                let _ = writeln!(stderr, "renv3: {message}");
                latest = format!(". Last update: {message}");
                last = Instant::now();
            });
            if status.is_none() && last.elapsed() >= Duration::from_secs(10) {
                let _ = writeln!(
                    stderr,
                    "renv3: {operation} still running ({}s elapsed){latest}",
                    start.elapsed().as_secs()
                );
                last = Instant::now();
            }
        }
        if let Some(status) = status {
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
    let status = wait_for_r(
        child,
        #[cfg(unix)]
        &mut signals,
        data["operation"].as_str().unwrap(),
        data["quiet"] == true,
        &dir.path().join("progress"),
    )?;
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
        let state = row["restore_outcome"]
            .as_str()
            .or(row["outcome"].as_str())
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
        if let Some(candidate) = row["candidate"].as_str() {
            line.push_str(&format!(" (candidate {candidate})"));
        }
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
        for key in ["source", "checksum", "cache_hash", "platform"] {
            if let Some(state @ ("different" | "unverified")) = row["fidelity"][key].as_str() {
                line.push_str(&format!("  {key}={state}"));
            }
        }
        if let Some(error) = row["recovery"]["error"].as_str() {
            line.push_str(&format!("  {error}"));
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
    if operation == "upgrade"
        && let Some(commit) = result["commit"].as_str()
        && commit.len() == 40
        && commit.bytes().all(|b| b.is_ascii_hexdigit())
    {
        lines.push(format!("project renv  rstudio/renv@{commit}"));
    }
    if let Some(backend @ ("native" | "pak" | "renv")) = result["selected_backend"].as_str() {
        lines.push(format!("selected backend  {backend}"));
    }
    if let Some(used) = result["effective_backends"].as_array() {
        let known = ["pak", "renv", "renv-cache", "BiocManager"]
            .into_iter()
            .filter(|name| used.iter().any(|value| value == name))
            .collect::<Vec<_>>();
        let label = if used.is_empty() {
            "none".to_string()
        } else if known.len() == used.len() {
            known.join(", ")
        } else {
            "unknown".to_string()
        };
        lines.push(format!("backends used  {label}"));
    }
    let engine = &result["provisioner"];
    if let Some(version) = engine["version"].as_str()
        && !version.is_empty()
        && version.len() <= 32
        && version
            .bytes()
            .all(|b| b.is_ascii_digit() || matches!(b, b'.' | b'-'))
    {
        let mut line = format!("provisioner  renv {version}");
        if let Some(commit) = engine["commit"].as_str()
            && commit.len() == 40
            && commit.bytes().all(|b| b.is_ascii_hexdigit())
        {
            line.push_str(&format!(" ({commit})"));
        }
        lines.push(line);
    }
    for key in [
        "environment_status",
        "lockfile_fidelity",
        "policy_compliance",
        "snapshot_outcome",
        "project",
        "profile",
        "libraries",
        "library",
        "lockfile",
        "preview",
        "scope",
        "renv_pin",
        "candidate",
        "snapshot",
        "snapshot_error",
        "written",
        "reason",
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
    for key in ["package_identity", "r_version", "bioconductor", "platform"] {
        let detail = &result["fidelity"][key];
        if !detail.is_null() {
            lines.push(format!("fidelity {key}  {}", human(detail)));
        }
    }
    let bioc = &result["bioconductor"];
    if let (Some(locked), Some(target)) = (bioc["locked"].as_str(), bioc["target"].as_str()) {
        lines.push(format!("Bioconductor  locked {locked}  target {target}"));
    }
    if let Some(stale) = result["scan"]["stale"].as_object() {
        for (package, item) in stale {
            lines.push(format!(
                "stale lock  {package}  locked {}  DESCRIPTION requires {} {}",
                human(&item["locked"]),
                human(&item["operator"]),
                human(&item["required"])
            ));
        }
    }
    let missing = &result["scan"]["unresolved"];
    if missing.as_object().is_some_and(|m| !m.is_empty()) {
        lines.push(format!("unresolved  {}", human(missing)));
    }
    if let (Some(verified), Some(checked)) =
        (result["verified"].as_u64(), result["checked"].as_u64())
    {
        lines.push(format!("verified  {verified} of {checked} packages"));
    }
    if operation == "doctor" {
        for key in ["versions", "root", "sandbox", "cache_access"] {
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
            if result["library_context"] == "standalone_lock" {
                lines.push("Checking the restore target. Ordinary R libraries are shown separately. Use --library DIR to check one.".into());
            }
            if let Some(target) = result["restore_target"].as_str()
                && result["libraries"][0].as_str() != Some(target)
            {
                lines.push(format!("Default restore target  {target}"));
            }
            if let Some(comparison) = result["comparison"].as_str() {
                lines.push(format!(
                    "Comparison  {comparison}  R {}  locked {}  source availability not checked",
                    human(&result["r"]["current"]),
                    result["r"]["locked"].as_str().unwrap_or("-")
                ));
                if !result["issues"].is_null() {
                    lines.push(human(&result["issues"]));
                }
            }
            lines.push(format!(
                "{:<24} {:<14} {:<14} Discovered",
                "Package", "Installed", "Locked"
            ));
            for row in rows {
                let mut line = format!(
                    "{:<24} {:<14} {:<14} {}",
                    row["package"].as_str().unwrap_or("?"),
                    row["installed"].as_str().unwrap_or("-"),
                    row["locked"].as_str().unwrap_or("-"),
                    if row["discovered"] == true {
                        "yes"
                    } else {
                        "no"
                    }
                );
                if let Some(version) = row["ambient"]["version"].as_str() {
                    line.push_str(&format!(
                        "  ordinary R {version} in {}",
                        human(&row["ambient"]["library"])
                    ));
                }
                if let Some(version) = row["version_match"].as_str() {
                    line.push_str(&format!(
                        "  {version}  source {}  dependencies {}  load {}",
                        human(&row["source_match"]),
                        human(&row["requirements"]),
                        human(&row["loadability"])
                    ));
                    if let Some(blockers) = row["blocked_by"].as_array().filter(|b| !b.is_empty()) {
                        line.push_str(&format!(
                            "  blocked by {}",
                            blockers.iter().map(human).collect::<Vec<_>>().join(", ")
                        ));
                    }
                    if let Some(required) = row["stale"]["required"].as_str() {
                        line.push_str(&format!(
                            "  stale lock, need {} {required}",
                            human(&row["stale"]["operator"])
                        ));
                    }
                }
                lines.push(line);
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
    fn package_rules_are_shared_by_provisioning_commands() {
        for cmd in [
            "restore", "install", "update", "populate", "setup", "snapshot", "init",
        ] {
            let req = parse(&[
                cmd,
                "--packages",
                "a,b",
                "--exclude",
                "b",
                "--skip",
                "c",
                "--limit",
                "minor",
                "--limit",
                "a=patch",
                "--pin",
                "a=1.2",
                "--pin",
                "c=exact",
                "--policy",
                "rules.json",
            ])
            .unwrap();
            assert_eq!(req["packages"], json!(["a", "b"]));
            assert_eq!(req["exclude"], json!(["b"]));
            assert_eq!(req["skip"], json!(["c"]));
            assert_eq!(req["limit"], "minor");
            assert_eq!(req["limits"], json!({"a":"patch"}));
            assert_eq!(
                req["pins"],
                json!({"a":{"version":"1.2"},"c":{"exact":true}})
            );
            assert!(path::Path::new(req["policy"].as_str().unwrap()).is_absolute());
        }
        assert!(parse(&["install", "a", "--packages", "b"]).is_err());
        let request =
            parse(&["setup", "--pin", "data=commit:locked", "--pin", "data=1.2"]).unwrap();
        assert_eq!(
            request["pins"]["data"],
            json!({"commit":"locked","version":"1.2"})
        );
        assert!(parse(&["snapshot", "--pin", "x"]).is_err());
        assert!(parse(&["restore", "--pin", "a=1.0", "--pin", "a=2.0"]).is_err());
        assert!(parse(&["restore", "--limit", "minor", "--limit", "major"]).is_err());
        assert!(parse(&["prewarm", "--skip", "a"]).is_err());
    }

    #[test]
    fn git_checkout_remains_relative_to_the_selected_project() {
        let request =
            parse(&["restore", "--exact", "--git-source", "pkg=vendor/checkout"]).unwrap();
        assert_eq!(request["git_sources"]["pkg"], "vendor/checkout");
        assert!(parse(&["restore", "--git-source", "pkg"]).is_err());
        assert!(parse(&["restore", "--git-source", "pkg=x", "--git-source", "pkg=y"]).is_err());
        assert!(parse(&["restore", "--relaxed", "--git-source", "pkg=x"]).is_err());
    }

    #[test]
    fn summary_separates_runtime_and_package_evidence() {
        let result = json!({"operation":"restore", "status":"complete",
            "fidelity":{"r_version":{"status":"different"},"package_identity":"unverified"},
            "packages":[{"package":"a","outcome":"installed","fidelity":{"checksum":"unverified"}}]});
        let text = summary(&result);
        assert!(text.contains("fidelity r_version  status=different"));
        assert!(text.contains("fidelity package_identity  unverified"));
        assert!(text.contains("checksum=unverified"));
    }

    #[test]
    fn concise_results_keep_failures_and_substitutions() {
        let result = json!({"operation":"restore_relaxed","status":"partial",
        "attempt_log":[{"warnings":"noise"}],
        "selected_backend":"pak", "provisioner":{"version":"1.3.2","commit":"0123456789012345678901234567890123456789","url":"noise"},
        "packages":[
            {"package":"a","library":"/lib","outcome":"substituted","requested":{"version":"1.0"},"after":{"version":"2.0"}},
            {"package":"b","library":"/lib","outcome":"missing","reason":"Installation failed."}
        ]});
        let text = summary(&result);
        assert!(text.contains("a  2.0  substituted (requested 1.0)"));
        assert!(text.contains("Installation failed."));
        assert!(text.contains("selected backend  pak"));
        assert!(
            text.contains("provisioner  renv 1.3.2 (0123456789012345678901234567890123456789)")
        );
        assert_eq!(text.matches("/lib").count(), 1);
        assert!(text.contains("2 total  1 missing, 1 substituted"));
        assert!(!text.contains("noise"));
    }

    #[test]
    fn population_summary_includes_diagnostics_and_constraints() {
        let result = json!({
            "operation":"populate", "status":"partial",
            "bioconductor":{"locked":"3.19","target":"3.20"},
            "renv_pin":{"action":"blocked","reason":"Existing renv left unchanged."},
            "scan":{"stale":{"a":{"locked":"1.0","operator":">=","required":"2.0"}}},
            "packages":[
                {"package":"a","reason":"Installation failed.","recovery":{"error":"a.c:3: error: missing header"}},
                {"package":"b","recovery":{"error":"Download failed: HTTP 404"}}
            ]
        });
        let text = summary(&result);
        assert!(text.contains("Bioconductor  locked 3.19  target 3.20"));
        assert!(text.contains("Existing renv left unchanged."));
        assert!(text.contains("a  locked 1.0  DESCRIPTION requires >= 2.0"));
        assert!(text.contains("Installation failed.  a.c:3: error: missing header"));
        assert!(text.contains("Download failed: HTTP 404"));
    }

    #[test]
    fn bioc_is_available_only_during_population() {
        for args in [&["populate"][..], &["restore", "--relaxed"]] {
            assert!(parse(args).unwrap().get("bioc").is_none());
            assert_eq!(
                parse(&[args, &["--bioc", "3.20"]].concat()).unwrap()["bioc"],
                "3.20"
            );
        }
        for args in [
            &["restore"][..],
            &["restore", "--exact"],
            &["restore", "--update"],
        ] {
            assert!(parse(&[args, &["--bioc", "3.20"]].concat()).is_err());
        }
    }

    #[test]
    fn distinguishes_selected_and_used_backends() {
        for (used, label) in [
            (json!([]), "none"),
            (json!(["renv"]), "renv"),
            (json!(["renv", "pak"]), "pak, renv"),
            (json!(["token=secret"]), "unknown"),
        ] {
            let result = json!({"selected_backend":"pak", "effective_backends":used});
            assert!(
                summary(&result)
                    .ends_with(&format!("selected backend  pak\nbackends used  {label}"))
            );
        }
    }

    #[test]
    fn ignores_partial_or_untrusted_progress() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("progress");
        for line in [
            "1 install pak https://user:secret@host/",
            "1 install pak fixture\x1b[31m",
            "1 install secret fixture",
            "strategy https://host/path",
            "strategy TOKEN: abc",
            "strategy clear\x1b[31m",
            "retry 1 invalid",
        ] {
            assert!(progress_message(line).is_none());
        }
        let paths = r"Project /tmp/first project, library C:\R\Library.";
        assert_eq!(
            progress_message(&format!("strategy {paths}")).as_deref(),
            Some(paths)
        );
        let mut seen = Vec::new();
        let mut offset = 0;
        fs::write(&path, "strategy Restoring pins.\n1 install renv fix").unwrap();
        progress_messages(&path, &mut offset, |m| seen.push(m));
        assert_eq!(seen, ["Restoring pins."]);
        fs::OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap()
            .write_all(b"ture\r\nstrategy Published 2 packages.\nstrategy Keeping 2 exact.\n")
            .unwrap();
        progress_messages(&path, &mut offset, |m| seen.push(m));
        progress_messages(&path, &mut offset, |m| seen.push(m));
        assert_eq!(seen.len(), 4);
        assert_eq!(seen[1], "attempt 1  install fixture via renv");
        assert_eq!(seen[2], "Published 2 packages.");
        assert!(seen[3].contains("Keeping 2 exact"));
        fs::write(&path, "x".repeat(1024)).unwrap();
        offset = 0;
        progress_messages(&path, &mut offset, |m| seen.push(m));
        assert_eq!(offset, 0);
        fs::write(&path, format!("{}strategy truncated\n", "x".repeat(1024))).unwrap();
        progress_messages(&path, &mut offset, |m| seen.push(m));
        assert_eq!(seen.len(), 4);
    }

    #[test]
    fn policy_is_explicit() {
        assert_eq!(parse(&["restore"]).unwrap()["operation"], "restore");
        assert_eq!(
            parse(&["restore", "--exact"]).unwrap()["operation"],
            "restore_exact"
        );
        assert_eq!(
            parse(&["restore", "--relaxed"]).unwrap()["operation"],
            "restore_relaxed"
        );
        assert_eq!(
            parse(&["restore", "--update"]).unwrap()["operation"],
            "restore_and_update"
        );
        let subset = parse(&["restore", "--exact", "a", "b", "--exclude", "b"]).unwrap();
        assert_eq!(subset["packages"], json!(["a", "b"]));
        assert_eq!(subset["exclude"], json!(["b"]));
        assert_eq!(
            parse(&["restore", "--relaxed", "a"]).unwrap()["packages"],
            json!(["a"])
        );
        assert_eq!(
            parse(&["restore", "--update", "a"]).unwrap()["packages"],
            json!(["a"])
        );
        assert_eq!(
            parse(&["restore", "--exclude", "a"]).unwrap()["exclude"],
            json!(["a"])
        );
        assert!(parse(&["restore", ""]).is_err());
        assert!(parse(&["restore", "--exact", "--relaxed"]).is_err());
        assert!(parse(&["restore", "--exact", "--update"]).is_err());
        assert!(parse(&["restore", "--relaxed", "--update"]).is_err());
        assert!(parse(&["restore", "--backend", "pak"]).is_err());
        assert_eq!(
            parse(&["restore", "--exact", "--repo", "CRAN=file:///mirror"]).unwrap()["repos"]["CRAN"],
            "file:///mirror"
        );
        assert!(parse(&["restore", "--relaxed", "--repo", "a=1"]).is_err());
        assert!(parse(&["restore", "--update", "--repo", "a=1"]).is_err());
        assert_eq!(parse(&["update", "--check"]).unwrap()["check"], true);
        assert!(parse(&["restore", "--update", "--check"]).is_err());
        assert!(parse(&["restore", "--library", "a", "--library", "b"]).is_err());
        assert!(parse(&["--library", "a", "restore", "--library", "b"]).is_err());
        assert!(parse(&["upgrade", "--library", "a"]).is_err());
        assert_eq!(parse(&["upgrade"]).unwrap()["operation"], "upgrade");
        assert!(parse(&["prewarm", "--library", "a"]).is_err());
    }

    #[test]
    fn setup_summary_shows_final_verification_failures() {
        let result = json!({"operation":"setup", "status":"partial", "phases":{
            "init":{"operation":"init","status":"complete"},
            "upgrade":{"operation":"upgrade","status":"complete"},
            "restore":{"operation":"restore","status":"complete"},
            "populate":{"operation":"populate","status":"complete"},
            "update":{"operation":"update","status":"complete"},
            "verify":{"operation":"verify","status":"partial","checked":2,"verified":1,
                      "unresolved":{"example":"Missing from library."}},
            "snapshot":{"operation":"snapshot","status":"partial","written":true,
                        "reason":"Kept unresolved pins."}
        }});
        let text = summary(&result);
        assert!(text.contains(concat!(
            "init complete\nupgrade complete\nrestore complete\n",
            "populate complete\nupdate complete\nverify partial"
        )));
        assert!(text.contains("verified  1 of 2 packages"));
        assert!(text.contains("example=Missing from library."));
        assert!(text.contains("snapshot partial\nwritten  true\nreason  Kept unresolved pins."));
        let upgrade = json!({"operation":"upgrade","status":"complete","commit":"a".repeat(40)});
        assert!(summary(&upgrade).contains(&format!("rstudio/renv@{}", "a".repeat(40))));
    }

    #[test]
    fn discovery_options_are_limited_to_population() {
        for args in [&["setup"][..], &["populate"], &["restore", "--relaxed"]] {
            let input = [args, &["--dev", "--extra", "a", "--extra", "b"]].concat();
            let data = parse(&input).unwrap();
            assert_eq!(data["dev"], true);
            assert_eq!(data["extra"], json!(["a", "b"]));
        }
        assert!(parse(&["restore", "--dev"]).is_err());
        for flag in ["--exact", "--update"] {
            assert!(parse(&["restore", flag, "--extra", "a"]).is_err());
            assert!(parse(&["restore", flag, "--dev"]).is_err());
        }
    }

    #[test]
    fn upgrade_accepts_protections_for_its_fixed_target() {
        let req = parse(&["upgrade", "main", "--limit", "renv=patch", "--skip", "renv"]).unwrap();
        assert_eq!(req["limits"]["renv"], "patch");
        assert_eq!(req["skip"], json!(["renv"]));
        assert!(parse(&["upgrade", "--packages", "other"]).is_err());
    }

    #[test]
    fn setup_only_upgrades_or_updates_on_request() {
        let setup = parse(&["setup"]).unwrap();
        assert!(setup.get("upgrade").is_none());
        assert_eq!(setup["update"], false);
        assert_eq!(setup["snapshot"], true);
        assert_eq!(
            parse(&["setup", "--no-snapshot"]).unwrap()["snapshot"],
            false
        );
        assert!(parse(&["populate", "--no-snapshot"]).is_err());
        let both = parse(&["setup", "--upgrade", "--update"]).unwrap();
        assert_eq!(both["upgrade"], "stable");
        assert_eq!(both["update"], true);
        assert_eq!(parse(&["upgrade"]).unwrap()["upgrade"], "stable");
        for target in ["stable", "main", "1.1.5"] {
            assert_eq!(
                parse(&["setup", "--upgrade", target]).unwrap()["upgrade"],
                target
            );
            assert_eq!(parse(&["upgrade", target]).unwrap()["upgrade"], target);
        }
        for target in ["", "latest", "1.1", "1..5", "1.1.5/"] {
            assert!(parse(&["setup", "--upgrade", target]).is_err());
            assert!(parse(&["upgrade", target]).is_err());
        }
        assert!(parse(&["--library", "a", "setup", "--upgrade"]).is_err());
        assert!(parse(&["setup", "--snapshot"]).is_err());
        assert!(parse(&["setup", "--library", "a", "--library", "b"]).is_err());
        assert!(parse(&["upgrade", "--update"]).is_err());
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
