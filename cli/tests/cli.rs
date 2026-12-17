use serde_json::{Value, json};
use std::{env, fs, path::Path, process::Command};
use tempfile::tempdir;

const MAIN: &str = env!("CARGO_BIN_EXE_renv3");
const ALIAS: &str = env!("CARGO_BIN_EXE_renvvv");

fn cli(bin: &str) -> Command {
    match env::var_os("RENV3_TEST_BIN_DIR") {
        Some(dir) => Command::new(Path::new(&dir).join(Path::new(bin).file_name().unwrap())),
        None => Command::new(bin),
    }
}

fn run(cmd: &mut Command, code: i32) -> String {
    let output = cmd.output().unwrap();
    assert_eq!(output.status.code(), Some(code), "{cmd:?}\n{output:?}");
    String::from_utf8(output.stdout).unwrap()
}

fn json(cmd: &mut Command, status: &str) -> Value {
    let code = match status {
        "complete" => 0,
        "error" => 1,
        _ => 2,
    };
    let stdout = run(cmd.arg("--json"), code);
    let value: Value = serde_json::from_str(&stdout).unwrap_or_else(|e| panic!("{e}: {stdout}"));
    assert_eq!(value["protocol"], 1);
    assert_eq!(value["status"], status, "{stdout}");
    if code == 1 {
        assert!(!value["message"].as_str().unwrap().is_empty());
    }
    value
}

#[test]
fn both_launchers_work_without_r_and_reject_invalid_options() {
    for bin in [MAIN, ALIAS] {
        let launcher = || {
            let mut cmd = cli(bin);
            cmd.args(["--rscript", "no-such-Rscript"]);
            cmd
        };
        assert!(run(launcher().arg("--help"), 0).contains("snapshot"));
        assert_eq!(
            run(launcher().arg("--version"), 0).trim(),
            concat!("renv3 ", env!("CARGO_PKG_VERSION"))
        );
        for args in [
            &["restore", "--relaxed", "--update"][..],
            &["restore", "--exact", "--relaxed"],
            &["restore", "--exact", "--update"],
            &["restore", "--backend", "pak"],
            &["install", "--backend", "bogus", "x"],
            &["install"],
            &["upgrade", "--library", "x"],
            &["upgrade", "latest"],
            &["setup", "--upgrade", "1.2.x"],
            &["setup", "--snapshot"],
            &["update", "--unknown"],
            &["restore", "--library", "x", "--library", "y"],
        ] {
            let err = json(launcher().args(args), "error");
            assert!(!err["message"].as_str().unwrap().contains("Rscript"));
        }
        let err = json(launcher().arg("doctor"), "error");
        assert!(err["message"].as_str().unwrap().contains("Rscript"));
    }
}

fn fixture_repo(root: &Path) -> String {
    // Match fixture.R's normalizePath even when TMPDIR uses macOS's /var alias.
    #[cfg(unix)]
    let root = root.canonicalize().unwrap();
    format!(
        "file://{}{}/repo",
        if cfg!(windows) { "/" } else { "" },
        root.to_string_lossy().replace('\\', "/")
    )
}

fn isolated<'a>(cmd: &'a mut Command, root: &Path) -> &'a mut Command {
    cmd.current_dir(root)
        .env("R_ENVIRON", "")
        .env("R_PACKAGES_MODE", "off")
        .env("RENV_PATHS_ROOT", root.join("root"))
        .env("RENV_CONFIG_PAK_ENABLED", "false")
        .env("RENV_PATHS_SANDBOX", root.join("sandbox"))
        .env("RENV_CONFIG_REPOS_OVERRIDE", fixture_repo(root))
        .env_remove("RENVVV_RESTORE_POLICY")
        .env_remove("RENV_PATHS_LIBRARY")
        .env_remove("RENV_PATHS_LIBRARY_ROOT")
        .env_remove("RENV_PATHS_LOCKFILE")
        .env_remove("RENV_PATHS_RENV")
        .env_remove("RENV_PROJECT")
        .env_remove("RENV_PROFILE")
}

fn project(bin: &str, root: &Path) -> Command {
    let mut cmd = cli(bin);
    isolated(&mut cmd, root)
        .arg("--project")
        .arg(root.join("project"))
        .arg("--cache")
        .arg(root.join("shared cache"))
        .arg("--tool-library")
        .arg(
            env::var_os("RENV3_TEST_TOOL_LIBRARY")
                .expect("Set RENV3_TEST_TOOL_LIBRARY to the installed renvvv library"),
        );
    cmd
}

#[cfg(unix)]
#[test]
fn site_paths_use_only_the_registered_feature_profile() {
    let dir = tempdir().unwrap();
    run(
        isolated(&mut Command::new("Rscript"), dir.path()).args([
            "--vanilla",
            concat!(env!("CARGO_MANIFEST_DIR"), "/tests/site-paths.R"),
            concat!(env!("CARGO_MANIFEST_DIR"), "/dispatch.R"),
        ]),
        0,
    );
}

#[test]
fn site_paths_apply_before_renv_without_running_project_startup() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    let site = root.join("Renviron.site");
    let base = root.to_string_lossy().replace('\\', "/");
    let sep = if cfg!(windows) { ";" } else { ":" };
    fs::write(
        &site,
        format!(
            "RENV_CACHE_DEFAULT_CACHE=${{RENV_CACHE_RUNTIME:-/renv/runtime}}/cache{sep}{base}/image\n\
             RENV_CACHE_DEFAULT_LIBRARY_ROOT=${{RENV_CACHE_RUNTIME:-/renv/runtime}}/library\n\
             RENV_CACHE_DEFAULT_ROOT=${{RENV_CACHE_RUNTIME:-/renv/runtime}}/state\n\
             RENV_CACHE_DEFAULT_SANDBOX=${{RENV_CACHE_RUNTIME:-/renv/runtime}}/sandbox\n\
             RENV_PATHS_CACHE=${{RENV_PATHS_CACHE-${{RENV_CACHE_DEFAULT_CACHE}}}}\n\
             RENV_PATHS_LIBRARY_ROOT=${{RENV_PATHS_LIBRARY_ROOT-${{RENV_CACHE_DEFAULT_LIBRARY_ROOT}}}}\n\
             RENV_PATHS_ROOT=${{RENV_PATHS_ROOT-${{RENV_CACHE_DEFAULT_ROOT}}}}\n\
             RENV_PATHS_SANDBOX=${{RENV_PATHS_SANDBOX-${{RENV_CACHE_DEFAULT_SANDBOX}}}}\n\
             RENV_PATHS_LIBRARY=poison\nRENV_PROFILE=poison\n\
             RENV_PATHS_ROOT=${{PRIVATE_VALUE}}\n"
        ),
    )
    .unwrap();
    fs::write(root.join(".Renviron"), "RENV_PATHS_LIBRARY=poison\n").unwrap();
    fs::write(root.join(".Rprofile"), "file.create('executed')").unwrap();
    let command = || {
        let mut cmd = cli(MAIN);
        isolated(&mut cmd, root)
            .env_remove("RENV_PATHS_ROOT")
            .env_remove("RENV_PATHS_CACHE")
            .env_remove("RENV_PATHS_SANDBOX")
            .env("R_ENVIRON", &site)
            .env("RENV_CACHE_RUNTIME", &base)
            .env_remove("RENV_CACHE_DEFAULT_ROOT")
            .env_remove("RENV_CACHE_DEFAULT_CACHE")
            .env_remove("RENV_CACHE_DEFAULT_LIBRARY_ROOT")
            .env_remove("RENV_CACHE_DEFAULT_SANDBOX")
            .env("PRIVATE_VALUE", "poison")
            .arg("--tool-library")
            .arg(env::var_os("RENV3_TEST_TOOL_LIBRARY").unwrap());
        cmd
    };
    let doctor = json(command().arg("doctor"), "complete");
    assert!(!doctor.to_string().contains("poison"));
    assert_eq!(doctor["root"], format!("{base}/state"));
    for (path, name) in [
        (&doctor["sandbox"], "sandbox"),
        (&doctor["library"], "library"),
        (&doctor["cache"][0], "cache"),
        (&doctor["cache"][1], "image"),
    ] {
        assert!(
            path.as_str()
                .unwrap()
                .starts_with(&format!("{base}/{name}/")),
            "{doctor}"
        );
    }
    let status = json(command().arg("status"), "complete");
    assert_eq!(status["library_context"], "ambient");
    assert_eq!(status["restore_target"], doctor["library"]);
    fs::write(
        &site,
        format!(
            "RENV_PATHS_ROOT={base}/site\nRENV_PATHS_CACHE={base}/site\n\
             RENV_PATHS_LIBRARY_ROOT=${{RENV_PATHS_LIBRARY_ROOT-{base}/libraries}}\n\
             RENV_PATHS_SANDBOX=${{RENV_PATHS_SANDBOX-{base}/sand}}\n"
        ),
    )
    .unwrap();
    let text = run(
        command()
            .env("RENV_PATHS_ROOT", format!("{base}/exported"))
            .env("RENV_PATHS_CACHE", format!("{base}/inherited"))
            .args(["doctor", "--cache", "explicit"]),
        0,
    );
    for name in ["exported", "explicit", "libraries", "sand"] {
        assert!(text.contains(name), "{text}");
    }
    assert!(!text.contains("inherited"));
    // R must not partially match the absent site field to site_profile.
    fs::write(&site, format!("RENV_PATHS_CACHE={base}/from-profile\n")).unwrap();
    let isolated_profile = json(
        command()
            .env_remove("R_ENVIRON")
            .env("R_PROFILE", &site)
            .arg("doctor"),
        "complete",
    );
    assert!(!isolated_profile.to_string().contains("from-profile"));
    assert!(!root.join("executed").exists());
}

#[test]
fn status_and_doctor_leave_the_project_untouched() {
    let dir = tempfile::Builder::new()
        .prefix("a user's data & ")
        .tempdir()
        .unwrap();
    let root = dir.path();
    let path = root.join("project");
    fs::create_dir(&path).unwrap();
    fs::write(path.join("analysis.R"), "library(missingFixture)").unwrap();
    fs::create_dir(root.join("empty")).unwrap();
    let status = json(
        project(MAIN, root).args(["status", "--library", "empty"]),
        "complete",
    );
    assert_eq!(status["packages"][0]["package"], "missingFixture");
    assert_eq!(status["packages"][0]["discovered"], true);
    assert_eq!(status["comparison"], "no_lock");
    assert_eq!(status["packages"][0]["version_match"], "missing");
    assert_eq!(status["packages"][0]["loadability"], "not_checked");
    assert_eq!(status["packages"][0]["source_availability"], "not_checked");
    assert!(status["packages"][0]["installed"].is_null());
    fs::write(path.join(".Rprofile"), "stop('unexpected startup')").unwrap();
    let doctor = json(
        project(ALIAS, root).args(["doctor", "--rscript", "Rscript"]),
        "complete",
    );
    assert_eq!(doctor["versions"]["renvvv"], env!("CARGO_PKG_VERSION"));
    assert_eq!(fs::read_dir(root.join("project")).unwrap().count(), 2);
    assert_eq!(doctor["cache_access"][0]["path"], doctor["cache"][0]);
    assert_eq!(doctor["cache_access"][0]["exists"], false);
    assert!(!root.join("shared cache").exists());
    let cache = Path::new(doctor["cache"][0].as_str().unwrap());
    fs::create_dir_all(cache).unwrap();
    let ready = json(project(MAIN, root).arg("doctor"), "complete");
    for key in ["exists", "readable", "writable"] {
        assert_eq!(ready["cache_access"][0][key], true);
    }
    let check_unusable = |exists: bool| {
        let report = json(project(MAIN, root).arg("doctor"), "complete");
        let access = &report["cache_access"][0];
        assert_eq!(access["exists"], exists);
        assert_eq!(access["readable"], false);
        assert_eq!(access["writable"], false);
    };
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let permissions = cache.metadata().unwrap().permissions();
        fs::set_permissions(cache, fs::Permissions::from_mode(0o666)).unwrap();
        // Privileged users can still search the directory.
        if !cache.join(".").exists() {
            check_unusable(true);
        }
        fs::set_permissions(cache, permissions).unwrap();
    }
    fs::remove_dir(cache).unwrap();
    fs::write(cache, "").unwrap();
    check_unusable(false);
    fs::remove_file(cache).unwrap();
    let missing = json(
        isolated(&mut cli(MAIN), root).args(["doctor", "--tool-library", "empty"]),
        "error",
    );
    assert!(
        missing["message"]
            .as_str()
            .unwrap()
            .contains("tool library")
    );
    json(project(MAIN, root).arg("restore"), "error");
    json(project(MAIN, root).args(["restore", "--exact"]), "error");
    for args in [
        &["populate"][..],
        &["populate", "--packages", "cliFixture"],
        &["restore", "--relaxed"],
    ] {
        let err = json(
            project(MAIN, root).args(args).args(["--bioc", "3.20"]),
            "error",
        );
        assert!(
            err["message"]
                .as_str()
                .unwrap()
                .contains("Bioconductor migration requires a lockfile")
        );
    }
    let blocked = json(project(MAIN, root).arg("upgrade"), "error");
    assert!(blocked["message"].as_str().unwrap().contains("project"));
    assert!(!path.join("renv.lock").exists());
}

fn restore_fixture(root: &Path, args: &[&str]) {
    let path = root.join("project");
    fs::create_dir_all(&path).unwrap();
    run(
        isolated(&mut Command::new("Rscript"), root)
            .args([
                "--vanilla",
                concat!(env!("CARGO_MANIFEST_DIR"), "/tests/fixture.R"),
            ])
            .args(args),
        0,
    );
}

fn verify_fixture(root: &Path, target: &Path) {
    verify_fixture_version(root, target, "1.2.3");
}

fn verify_fixture_version(root: &Path, target: &Path, version: &str) {
    let probe = "lib <- commandArgs(TRUE)[1]
                     library(cliFixture, lib.loc = lib)
                     stopifnot(probe() == 42L, packageVersion('cliFixture', lib.loc = lib) == commandArgs(TRUE)[2])";
    run(
        isolated(&mut Command::new("Rscript"), root)
            .args(["--vanilla", "-e", probe])
            .arg(target)
            .arg(version),
        0,
    );
}

#[test]
fn exact_restore_uses_saved_profile_for_policy_lock_and_library() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let path = root.join("project");
    let dev = path.join("renv/profiles/dev");
    fs::create_dir_all(&dev).unwrap();
    let lock = path.join("renv.lock");
    let bytes = fs::read(&lock).unwrap();
    fs::write(dev.join("renv.lock"), &bytes).unwrap();
    let mut records: Value = serde_json::from_slice(&bytes).unwrap();
    records["Packages"]["cliFixture"]["Version"] = "9.0.0".into();
    let original = serde_json::to_vec(&records).unwrap();
    fs::write(&lock, &original).unwrap();
    fs::write(path.join("renv/profile"), "dev\n").unwrap();
    let rules = json!({"profiles":{"dev":{"pins":{"cliFixture":{"version":"locked"}}}}});
    fs::write(path.join("renvvv.json"), rules.to_string()).unwrap();

    let result = json(project(MAIN, root).args(["restore", "--exact"]), "complete");
    let target = Path::new(result["packages"][0]["library"].as_str().unwrap());
    assert!(
        target
            .canonicalize()
            .unwrap()
            .starts_with(dev.canonicalize().unwrap())
    );
    assert_eq!(
        result["policy_sources"]["pins"]["cliFixture"]["version"],
        "renvvv.json.profiles.dev"
    );
    verify_fixture(root, target);
    assert!(!path.join("renv/library").exists());
    assert_eq!(fs::read(lock).unwrap(), original);
    assert_eq!(fs::read(dev.join("renv.lock")).unwrap(), bytes);
}

#[test]
fn locked_restores_honor_repository_overrides_before_delegation() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let lock = root.join("project/renv.lock");
    let bytes = fs::read(&lock).unwrap();
    let mirror = root.join("mirror");
    fs::create_dir(&mirror).unwrap();
    fs::rename(root.join("repo"), mirror.join("repo")).unwrap();
    let selected = format!("CRAN={}", fixture_repo(&mirror));
    for name in ["ordinary", "strict"] {
        let target = root.join(name);
        let mut cmd = project(MAIN, root);
        cmd.env_remove("RENV_CONFIG_PAK_ENABLED").arg("restore");
        if name == "ordinary" {
            cmd.env("RENV_CONFIG_REPOS_OVERRIDE", &selected);
        } else {
            // The explicit mirror must beat the now unavailable ambient URL.
            cmd.args(["--exact", "cliFixture", "--repo"]).arg(&selected);
        }
        let result = json(cmd.arg("--library").arg(&target), "complete");
        assert_eq!(result["selected_backend"], "native", "{result}");
        if name == "strict" {
            assert_eq!(result["scope"]["roots"], json!(["cliFixture"]));
        }
        verify_fixture(root, &target);
        assert_eq!(fs::read(&lock).unwrap(), bytes);
    }
}

#[test]
fn discovery_commands_use_verified_pak_engine() {
    let Some(engine) = env::var_os("RENVVV_TEST_PAK_ENGINE").filter(|p| !p.is_empty()) else {
        eprintln!("Skipping pak discovery without RENVVV_TEST_PAK_ENGINE");
        return;
    };
    for args in [
        &["populate"][..],
        &["populate", "--packages", "cliFixture"],
        &["restore", "--relaxed"],
    ] {
        let dir = tempdir().unwrap();
        let root = dir.path();
        restore_fixture(root, &["discovery"]);
        let lock = root.join("project/renv.lock");
        let bytes = fs::read(&lock).unwrap();
        let target = root.join("pak library");
        let result = json(
            project(MAIN, root)
                .env_remove("RENV_CONFIG_PAK_ENABLED")
                .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
                .env("RENVVV_PROVISION_RENV", "true")
                .env("RENVVV_TOOL_DIR", &engine)
                .args(args)
                .arg("--library")
                .arg(&target),
            "complete",
        );
        assert_eq!(result["scan"]["planned"], "cliFixture", "{result}");
        assert_eq!(result["provisioner"]["backend"], "pak", "{result}");
        assert_eq!(
            result["packages"][0]["backends"],
            json!(["pak"]),
            "{result}"
        );
        verify_fixture(root, &target);
        assert_eq!(fs::read(lock).unwrap(), bytes);
    }
}

#[test]
fn provisioning_commands_let_r_select_the_verified_worker() {
    let Some(engine) = env::var_os("RENVVV_TEST_PAK_ENGINE").filter(|p| !p.is_empty()) else {
        eprintln!("Skipping worker comparison without RENVVV_TEST_PAK_ENGINE");
        return;
    };
    for args in [
        &["install", "cliFixture"][..],
        &["install", "cliFixture", "excluded", "--exclude", "excluded"],
        &["update"],
        &["restore", "--update"],
        &["prewarm"],
    ] {
        let dir = tempdir().unwrap();
        let root = dir.path();
        restore_fixture(root, &[]);
        let lock = root.join("project/renv.lock");
        let bytes = fs::read(&lock).unwrap();
        let target = root.join("target");
        let mut cmd = project(MAIN, root);
        cmd.env_remove("RENV_CONFIG_PAK_ENABLED")
            .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
            .env("RENVVV_PROVISION_RENV", "true")
            .env("RENVVV_TOOL_DIR", &engine)
            .args(args);
        if args[0] != "prewarm" {
            cmd.arg("--library").arg(&target);
        }
        let result = json(&mut cmd, "complete");
        assert_eq!(result["provisioner"]["backend"], "pak", "{args:?} {result}");
        assert!(
            result["effective_backends"]
                .as_array()
                .unwrap()
                .contains(&json!("pak")),
            "{args:?} {result}"
        );
        if args.contains(&"--exclude") {
            assert_eq!(
                result["policy_sources"]["effective"]["packages"],
                json!(["cliFixture"])
            );
            assert_eq!(result["packages"].as_array().unwrap().len(), 1);
        }
        if args[0] == "prewarm" {
            assert_eq!(result["packages"][0]["state"], "exact");
            assert!(!root.join("project/renv/library").exists());
            let cache = json(
                project(MAIN, root).args(["cache", "list", "cliFixture"]),
                "complete",
            );
            assert_eq!(cache["entries"][0]["version"], "1.2.3");
        } else {
            verify_fixture(root, &target);
        }
        assert_eq!(fs::read(lock).unwrap(), bytes);
    }
}

#[test]
fn provisioning_commands_preserve_session_cache_and_external_lock() {
    let Some(engine) = env::var_os("RENVVV_TEST_PAK_ENGINE").filter(|p| !p.is_empty()) else {
        eprintln!("Skipping worker comparison without RENVVV_TEST_PAK_ENGINE");
        return;
    };
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let eligible = || {
        let mut cmd = project(MAIN, root);
        cmd.env_remove("RENV_CONFIG_PAK_ENABLED")
            .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
            .env("RENVVV_PROVISION_RENV", "true")
            .env("RENVVV_TOOL_DIR", &engine);
        cmd
    };
    for args in [
        &["prewarm"][..],
        &["install", "cliFixture"],
        &["install", "cliFixture", "--exclude", "unrelated"],
        &["update"],
    ] {
        let forced = json(
            eligible()
                .env("RENV_CACHE_VERSION", "v99")
                .args(args)
                .args(["--backend", "pak"]),
            "error",
        );
        assert!(
            forced["message"]
                .as_str()
                .unwrap()
                .contains("cache version"),
            "{args:?} {forced}"
        );
    }
    let prewarm = json(
        eligible().env("RENV_CACHE_VERSION", "v99").arg("prewarm"),
        "complete",
    );
    assert!(prewarm["provisioner"].is_null(), "{prewarm}");
    assert_eq!(prewarm["packages"][0]["state"], "exact");
    let cache = json(
        project(MAIN, root)
            .env("RENV_CACHE_VERSION", "v99")
            .args(["cache", "list", "cliFixture"]),
        "complete",
    );
    assert_eq!(cache["entries"][0]["version"], "1.2.3", "{cache}");

    // Restore always lets R select the backend.
    let restored = json(
        eligible()
            .env("RENV_CACHE_VERSION", "v99")
            .args(["restore", "--library", "restored"]),
        "complete",
    );
    assert_eq!(restored["selected_backend"], "native", "{restored}");
    verify_fixture(root, &root.join("restored"));

    let source = root.join("cliFixture").to_string_lossy().replace('\\', "/");
    // R may supply tool dependencies from its default user library even when
    // the parent process has no R_LIBS_USER environment variable.
    let user_libs = run(
        isolated(&mut Command::new("Rscript"), root).args([
            "--vanilla",
            "-e",
            "cat(Sys.getenv('R_LIBS_USER'))",
        ]),
        0,
    );
    let with_user_library = |user: &Path| {
        let mut cmd = eligible();
        let paths = std::iter::once(user.to_path_buf()).chain(env::split_paths(&user_libs));
        cmd.env("R_LIBS_USER", env::join_paths(paths).unwrap());
        cmd
    };
    for args in [&["install", source.as_str()][..], &["restore", "--update"]] {
        for exists in [false, true] {
            let target = root.join(format!("{}-{exists}", args[0]));
            if exists {
                fs::create_dir(&target).unwrap();
            }
            let mut cmd = with_user_library(&target);
            // Native update looks up candidates in the session repositories.
            // Leave installs eligible for the worker until the target check.
            if args[0] == "restore" {
                cmd.env("RENV_CONFIG_REPOS_OVERRIDE", fixture_repo(root));
            }
            let result = json(cmd.args(args).arg("--library").arg(&target), "complete");
            assert!(result["provisioner"].is_null(), "{args:?} {result}");
            if args[0] == "restore" {
                assert_eq!(result["packages"][0]["outcome"], "already_current");
            }
            verify_fixture(root, &target);
        }
    }

    let assert_protected = |cmd: &mut Command| {
        let progress = root.join("protected.log");
        let result = json(cmd.stderr(fs::File::create(&progress).unwrap()), "complete");
        assert!(result["provisioner"].is_null(), "{result}");
        let log = fs::read_to_string(progress).unwrap();
        assert!(
            log.contains("worker protects libraries on the search path"),
            "{log}"
        );
    };
    // Exercise combined delegation without a repository override or a live update lookup.
    let profile = root.join("project/renv/profiles/empty");
    fs::create_dir_all(&profile).unwrap();
    let mut lock: Value =
        serde_json::from_slice(&fs::read(root.join("project/renv.lock")).unwrap()).unwrap();
    lock["Packages"] = json!({});
    fs::write(profile.join("renv.lock"), lock.to_string()).unwrap();
    let protected = root.join("protected");
    assert_protected(
        with_user_library(&protected)
            .args(["--profile", "empty", "restore", "--update", "--library"])
            .arg(&protected),
    );

    let user = root.join("user");
    fs::create_dir(&user).unwrap();
    assert_protected(with_user_library(&user).args([
        "install",
        source.as_str(),
        "--library",
        "user/dev",
    ]));
    verify_fixture(root, &user.join("dev"));

    // The caller has 1.2.3, while the project has a different checkout at 2.3.4.
    restore_fixture(&root.join("project"), &["update"]);
    for backend in ["auto", "native"] {
        let target = root.join(backend);
        let result = json(
            eligible()
                .args(["install", "./cliFixture", "--backend", backend, "--library"])
                .arg(&target),
            "complete",
        );
        assert!(result["provisioner"].is_null(), "{result}");
        verify_fixture(root, &target);
    }

    let lock = root.join("external.lock");
    fs::rename(root.join("project/renv.lock"), &lock).unwrap();
    let bytes = fs::read(&lock).unwrap();
    let target = root.join("target");
    let install = json(
        eligible()
            .env("RENV_PATHS_LOCKFILE", &lock)
            .arg("install")
            .arg(source)
            .arg("--library")
            .arg(&target),
        "complete",
    );
    assert!(install["provisioner"].is_null(), "{install}");
    verify_fixture(root, &target);
    assert_eq!(fs::read(lock).unwrap(), bytes);
}

#[test]
fn provisioning_commands_keep_opt_outs_and_repository_controls_native() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let lock = root.join("project/renv.lock");
    let bytes = fs::read(&lock).unwrap();
    let prewarm = json(
        project(MAIN, root)
            .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
            .env("RENVVV_PROVISION_RENV", "true")
            .arg("prewarm"),
        "complete",
    );
    assert!(prewarm["provisioner"].is_null());
    assert_eq!(prewarm["effective_backends"], json!(["renv"]));
    assert_eq!(prewarm["packages"][0]["state"], "exact");
    assert!(!root.join("project/renv/library").exists());
    let install = json(
        project(MAIN, root)
            .env_remove("RENV_CONFIG_PAK_ENABLED")
            .env("RENVVV_PROVISION_RENV", "true")
            .args(["install", "cliExact", "--library", "native", "--repo"])
            .arg(format!("CRAN={}", fixture_repo(root))),
        "complete",
    );
    assert!(install["provisioner"].is_null());
    assert_eq!(install["effective_backends"], json!(["renv"]));
    assert_eq!(install["packages"][0]["after"]["version"], "1.2.3");
    assert_eq!(fs::read(lock).unwrap(), bytes);
}

#[test]
fn locked_restores_use_verified_pak_engine() {
    let Some(engine) = env::var_os("RENVVV_TEST_PAK_ENGINE").filter(|p| !p.is_empty()) else {
        eprintln!("Skipping pak restore without RENVVV_TEST_PAK_ENGINE");
        return;
    };
    for flags in [&[][..], &["--exact"]] {
        check_pak_restore(Path::new(&engine), flags);
    }
}

fn check_pak_restore(engine: &Path, flags: &[&str]) {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &["subset"]);
    let profile = root.join("project/renv/profiles/fast");
    fs::create_dir_all(&profile).unwrap();
    let lock = profile.join("renv.lock");
    fs::rename(root.join("project/renv.lock"), &lock).unwrap();
    let bytes = fs::read(&lock).unwrap();
    let progress = root.join("restore.log");
    let target = root.join("pak library");
    let result = json(
        project(MAIN, root)
            .env_remove("RENV_CONFIG_PAK_ENABLED")
            .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
            .env_remove("RENVVV_PROVISION_RENV")
            .env("RENVVV_TOOL_DIR", engine)
            .args(["--profile", "fast", "restore", "cliFixture"])
            .args(flags)
            .arg("--library")
            .arg(&target)
            .stderr(fs::File::create(&progress).unwrap()),
        "complete",
    );
    assert_eq!(result["scope"]["roots"], json!(["cliFixture"]));
    assert_eq!(result["packages"].as_array().unwrap().len(), 1);
    assert_eq!(result["selected_backend"], "pak", "{result}");
    assert_eq!(
        result["provisioner"]["commit"],
        "1ca554e79ff7d075de9742ad777ce3f698098f6e"
    );
    let log = fs::read_to_string(progress).unwrap();
    assert!(log.contains("restore cliFixture via pak"), "{log}");
    verify_fixture(root, &target);

    assert_eq!(fs::read(&lock).unwrap(), bytes);
    // With only the cache left, neither mode needs a worker.
    fs::remove_dir_all(root.join("repo")).unwrap();
    let warm = root.join("warm library");
    let result = json(
        project(ALIAS, root)
            .env_remove("RENV_CONFIG_PAK_ENABLED")
            .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
            .env_remove("RENVVV_PROVISION_RENV")
            .env("RENVVV_TOOL_DIR", engine)
            .args(["--profile", "fast", "restore", "cliFixture"])
            .args(flags)
            .arg("--library")
            .arg(&warm),
        "complete",
    );
    assert!(result["provisioner"].is_null(), "{result}");
    assert_eq!(result["attempts"], 0);
    verify_fixture(root, &warm);
    assert_eq!(fs::read(lock).unwrap(), bytes);
}

#[test]
fn default_restore_substitutes_only_unresolved_pins_and_exact_never_substitutes() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &["mixed"]);
    // Seed a same-origin 1.2.3 cache entry before asking for unavailable 1.0.0.
    let progress = root.join("restore.log");
    let seed = json(
        project(MAIN, root)
            .args(["--quiet", "restore", "--exact", "--library", "seed"])
            .stderr(fs::File::create(&progress).unwrap()),
        "complete",
    );
    assert!(fs::read(&progress).unwrap().is_empty());
    assert_eq!(seed["packages"][0]["restore_outcome"], "exact");
    let lock = root.join("project/renv.lock");
    let bytes = fs::read(root.join("mixed.lock")).unwrap();
    fs::write(&lock, &bytes).unwrap();

    for (mode, flags) in [("exact_then_newer", &[][..]), ("exact", &["--exact"])] {
        let target = root.join(mode);
        let result = json(
            project(MAIN, root)
                .arg("restore")
                .args(flags)
                .arg("--library")
                .arg(&target)
                .stderr(fs::File::create(&progress).unwrap()),
            "partial",
        );
        assert_eq!(fs::read(&lock).unwrap(), bytes);
        assert_eq!(result["recovery"]["mode"], mode, "{result}");
        assert!(result.get("scan").is_none());
        let log = fs::read_to_string(&progress).unwrap();
        assert!(log.contains("renv3: Selected native renv"), "{log}");
        let row = |name: &str| {
            result["packages"]
                .as_array()
                .unwrap()
                .iter()
                .find(|row| row["package"] == name)
                .unwrap()
        };
        let strict = mode == "exact";
        for (package, outcome) in [
            ("cliExact", "exact"),
            ("cliFixture", if strict { "failed" } else { "substituted" }),
            ("cliMissing", "failed"),
            ("cliBlocked", "blocked"),
        ] {
            assert_eq!(row(package)["restore_outcome"], outcome, "{result}");
            assert!(
                log.contains(&format!("renv3: {outcome} {package}")),
                "{log}"
            );
        }
        assert_eq!(row("cliExact")["usability"]["loadability"], "loadable");
        assert_eq!(row("cliExact")["actual_version"], "1.2.3");
        assert_eq!(row("cliBlocked")["recovery"]["blocked_by"], "cliMissing");
        assert_eq!(
            log.contains(
                "Checking compatible newer versions and required prerequisites for 3 unresolved"
            ),
            !strict,
            "{log}"
        );
        if strict {
            assert!(!target.join("cliFixture").exists());
        } else {
            assert_eq!(row("cliExact")["attempts"], 1);
            assert_eq!(row("cliExact")["recovery"]["publication"], "installed");
            assert_eq!(row("cliFixture")["requested_version"], "1.0.0");
            assert_eq!(row("cliFixture")["actual_version"], "1.2.3");
            assert_eq!(row("cliFixture")["acquisition"], "cache");
            // The mirror has no exact archive. Checking it and linking the
            // verified cache substitute require no installer invocation.
            assert_eq!(row("cliFixture")["attempts"], 0, "{result}");
            verify_fixture(root, &target);
        }
    }

    let rules = root.join("one off.json");
    fs::write(
        &rules,
        r#"{"limit":"minor","limits":{"cliMissing":"patch"},"pins":{"cliFixture":{"version":"1.2.3"}}}"#,
    )
    .unwrap();
    let subset = json(
        project(MAIN, root).args([
            "restore",
            "--policy",
            "one off.json",
            "--packages",
            "cliFixture",
            "cliMissing",
            "--limit",
            "cliFixture=minor",
            "--pin",
            "cliFixture=1.2.3",
            "--exclude",
            "cliMissing",
            "--library",
            "subset",
        ]),
        "complete",
    );
    let sources = &subset["policy_sources"];
    assert_eq!(sources["limits"]["cliMissing"], "policy", "{subset}");
    assert_eq!(sources["limits"]["cliFixture"], "argument");
    assert_eq!(sources["effective"]["limits"]["cliFixture"], "minor");
    assert_eq!(sources["effective"]["limits"]["cliMissing"], "patch");
    assert_eq!(subset["environment_status"], "complete");
    assert_eq!(subset["lockfile_fidelity"], "different");
    assert_eq!(subset["policy_compliance"], "compliant");
    assert_eq!(subset["snapshot_outcome"], "skipped");
    assert_eq!(subset["scope"]["roots"], json!(["cliFixture"]));
    assert_eq!(subset["scope"]["excluded"], json!(["cliMissing"]));
    assert_eq!(subset["packages"].as_array().unwrap().len(), 1);
    assert_eq!(subset["packages"][0]["restore_outcome"], "substituted");
    verify_fixture(root, &root.join("subset"));
    assert!(!root.join("subset/cliExact").exists());
    fs::write(&rules, r#"{"bad": "fake-secret""#).unwrap();
    let invalid = json(
        project(MAIN, root).args([
            "restore",
            "--policy",
            "one off.json",
            "--library",
            "invalid",
        ]),
        "error",
    );
    assert!(invalid["message"].as_str().unwrap().contains("--policy"));
    assert!(!invalid.to_string().contains("fake-secret"));
    json(
        project(MAIN, root).args(["restore", "--exact", "absent", "--library", "invalid"]),
        "error",
    );
    assert!(!root.join("invalid/cliExact").exists());

    let target = root.join("configured-exact");
    let result = json(
        project(MAIN, root)
            .env("RENVVV_RESTORE_POLICY", "exact")
            .args(["restore", "--library"])
            .arg(&target),
        "partial",
    );
    assert_eq!(result["recovery"]["mode"], "exact", "{result}");
    assert!(!target.join("cliFixture").exists());
    assert_eq!(fs::read(lock).unwrap(), bytes);
}

#[test]
fn update_holds_unverified_enterprise_refs_before_lookup() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let lock = root.join("project/renv.lock");
    let mut data: Value = serde_json::from_slice(&fs::read(&lock).unwrap()).unwrap();
    for host in ["fixture.invalid:8443", "user:fake-secret@fixture.invalid"] {
        data["Packages"]["cliFixture"] = json!({
            "Package": "cliFixture", "Version": "1.2.3", "Source": "GitHub",
            "RemoteType": "github", "RemoteHost": host, "RemoteUsername": "org",
            "RemoteRepo": "mono", "RemoteSubdir": "packages/cliFixture",
            "RemoteRef": "main", "RemoteSha": "a".repeat(40)
        });
        let bytes = serde_json::to_vec_pretty(&data).unwrap();
        fs::write(&lock, &bytes).unwrap();
        let result = json(
            project(MAIN, root).env("GIT_ALLOW_PROTOCOL", "file").args([
                "update",
                "--backend",
                "native",
                "--library",
                "target",
            ]),
            "failed",
        );
        assert_eq!(result["attempts"], 0);
        assert_eq!(result["packages"][0]["outcome"], "held_back");
        assert!(!result.to_string().contains("fake-secret"));
        assert!(!root.join("target/cliFixture").exists());
        assert_eq!(fs::read(&lock).unwrap(), bytes);
    }
}

#[test]
fn update_check_reads_candidates_without_upgrading() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let lock = root.join("project/renv.lock");
    let before = fs::read(&lock).unwrap();
    json(
        project(MAIN, root).args(["restore", "--exact", "--library", "target"]),
        "complete",
    );
    restore_fixture(root, &["update"]);
    let result = json(
        project(MAIN, root).args([
            "update",
            "--check",
            "--library",
            "target",
            "--backend",
            "pak",
        ]),
        "complete",
    );
    assert_eq!(result["preview"], true);
    assert!(result["provisioner"].is_null());
    assert_eq!(result["attempts"], 0);
    assert_eq!(result["packages"][0]["candidate"], "2.3.4");
    assert_eq!(result["packages"][0]["outcome"], "would_update");
    verify_fixture(root, &root.join("target"));
    assert_eq!(fs::read(lock).unwrap(), before);
}

#[test]
fn native_prefer_cache_restores_the_selected_project_offline() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    json(
        project(MAIN, root).args(["restore", "--library", "seed"]),
        "complete",
    );
    let cache = json(
        project(MAIN, root).args(["cache", "list", "cliFixture"]),
        "complete",
    );
    fs::remove_dir_all(root.join("repo")).unwrap();
    let lock = root.join("project/renv.lock");
    let mut records: Value = serde_json::from_slice(&fs::read(&lock).unwrap()).unwrap();
    records["Packages"]["cliFixture"]["Hash"] = cache["entries"][0]["hash"].clone();
    let bytes = serde_json::to_vec(&records).unwrap();
    fs::write(&lock, &bytes).unwrap();
    let restore = || {
        let mut cmd = project(MAIN, root);
        cmd.env("RENVVV_RESTORE_POLICY", "prefer_cache");
        cmd.arg("restore");
        cmd
    };
    let exact = json(&mut restore(), "complete");
    assert_eq!(exact["selected_backend"], "native", "{exact}");
    let row = &exact["packages"][0];
    assert_eq!(row["restore_outcome"], "exact", "{exact}");
    assert_eq!(row["after"]["source"], "CRAN", "{exact}");
    let library = Path::new(row["library"].as_str().unwrap());
    let project_dir = root.join("project").canonicalize().unwrap();
    let restored = library.canonicalize().unwrap();
    assert!(restored.starts_with(project_dir), "{exact}");
    verify_fixture(root, library);
    assert_eq!(fs::read(&lock).unwrap(), bytes);

    records["Packages"]["cliFixture"]["Version"] = "1.0.0".into();
    records["Packages"]["cliFixture"]
        .as_object_mut()
        .unwrap()
        .remove("Hash");
    let bytes = serde_json::to_vec(&records).unwrap();
    fs::write(&lock, &bytes).unwrap();
    let result = json(restore().args(["--library", "target"]), "complete");
    let row = &result["packages"][0];
    assert_eq!(row["outcome"], "cache_hit_alternative", "{result}");
    assert_eq!(row["restore_outcome"], "substituted", "{result}");
    assert_eq!(row["after"]["source"], "CRAN", "{result}");
    assert_eq!(row["usability"]["loadability"], "loadable", "{result}");
    verify_fixture(root, &root.join("target"));
    assert_eq!(fs::read(lock).unwrap(), bytes);
}

#[test]
fn exact_restore_reuses_cache_and_partial_snapshot_preserves_lock() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    let path = root.join("project");
    restore_fixture(root, &[]);
    let lock = path.join("renv.lock");
    let bytes = fs::read(&lock).unwrap();
    let startup = "stop('project startup ran')";
    let activation = path.join("renv/activate.R");
    fs::create_dir_all(activation.parent().unwrap()).unwrap();
    fs::write(&activation, startup).unwrap();
    fs::write(root.join(".Rprofile"), startup).unwrap();
    fs::write(path.join(".Rprofile"), startup).unwrap();
    fs::write(
        path.join("analysis.R"),
        "library(missingFixture)\nlibrary(cliExact)",
    )
    .unwrap();
    let unrelated = path.join("cliFixture");
    fs::create_dir(&unrelated).unwrap();
    fs::write(unrelated.join("work.txt"), "preserve").unwrap();
    json(
        project(MAIN, root).args(["restore", "--library", "project"]),
        "error",
    );
    assert_eq!(
        fs::read_to_string(unrelated.join("work.txt")).unwrap(),
        "preserve"
    );
    let pin = root.join("first library/renv/DESCRIPTION");
    let before = fs::read(&pin).unwrap();
    let blocked = json(
        project(MAIN, root)
            .arg("upgrade")
            .env("RENV_PATHS_LIBRARY", root.join("first library")),
        "error",
    );
    assert!(
        blocked["message"]
            .as_str()
            .unwrap()
            .contains("project-local"),
        "{blocked}"
    );
    assert_eq!(fs::read(&pin).unwrap(), before);
    assert_eq!(fs::read(&lock).unwrap(), bytes);

    for library in ["first library", "fresh library"] {
        let target = root.join(library);

        let progress = root.join("restore.log");
        let result = json(
            project(MAIN, root)
                .args(["restore", "--library"])
                .arg(&target)
                .stderr(fs::File::create(&progress).unwrap()),
            "complete",
        );
        assert_eq!(result["packages"][0]["package"], "cliFixture");
        assert!(!target.join("missingFixture").exists());
        assert!(!target.join("cliExact").exists());
        verify_fixture(root, &target);
        if library == "first library" {
            let log = fs::read_to_string(&progress).unwrap();
            assert!(log.contains("restore cliFixture via renv"), "{log}");
            assert!(log.contains("Checking installed packages"), "{log}");
            assert!(log.contains("Verifying staged packages"), "{log}");
            assert!(log.contains("exact cliFixture 1.2.3"), "{log}");
            let relaxed = || {
                let mut cmd = project(MAIN, root);
                cmd.args(["restore", "--relaxed", "--library"]).arg(&target);
                cmd
            };
            let partial = json(&mut relaxed(), "partial");
            assert_eq!(partial["operation"], "restore_relaxed");
            assert_eq!(partial["scan"]["planned"], "cliExact", "{partial}");
            assert!(target.join("cliExact/DESCRIPTION").is_file());
            assert!(
                partial["scan"]["unresolved"]["missingFixture"].is_string(),
                "{partial}"
            );
            let text = run(
                relaxed()
                    .arg("--quiet")
                    .stderr(fs::File::create(&progress).unwrap()),
                2,
            );
            assert!(fs::read(progress).unwrap().is_empty());
            assert!(text.contains("missingFixture"), "{text}");
            assert!(text.contains("cliFixture  1.2.3  exact"), "{text}");
            assert!(text.contains("cliExact  1.2.3  added"), "{text}");
            let cache = json(
                project(MAIN, root).args(["cache", "list", "cliFixture"]),
                "complete",
            );
            assert_eq!(cache["entries"].as_array().unwrap().len(), 1);
            fs::remove_dir_all(root.join("repo")).unwrap();
        } else {
            assert_eq!(result["packages"][0]["acquisition"], "cache");
        }
        assert_eq!(fs::read(&lock).unwrap(), bytes);
        assert_eq!(fs::read_to_string(path.join(".Rprofile")).unwrap(), startup);
        assert_eq!(fs::read_to_string(&activation).unwrap(), startup);
    }

    let profile = path.join("renv/profiles/work");
    fs::create_dir_all(&profile).unwrap();
    let snapshot = |bin| {
        let mut cmd = project(bin, root);
        cmd.args([
            "--profile",
            "work",
            "snapshot",
            "--library",
            "first library",
            "--library",
            "fresh library",
            "cliFixture",
        ]);
        cmd
    };
    json(&mut snapshot(MAIN), "complete");
    let profile_lock = profile.join("renv.lock");
    let good = fs::read(&profile_lock).unwrap();
    let parsed: Value = serde_json::from_slice(&good).unwrap();
    assert_eq!(parsed["Packages"]["cliFixture"]["Version"], "1.2.3");
    let partial = json(snapshot(ALIAS).arg("missingFixture"), "partial");
    assert!(partial["omitted"].get("missingFixture").is_some());
    assert_eq!(fs::read(&profile_lock).unwrap(), good);
    assert_eq!(fs::read(&lock).unwrap(), bytes);
    assert_eq!(fs::read(&pin).unwrap(), before);

    // Use the same repository record in a profile with no existing library or root lock.
    let offline = path.join("renv/profiles/offline");
    fs::create_dir(&offline).unwrap();
    let profile_lock = offline.join("renv.lock");
    fs::rename(lock, &profile_lock).unwrap();
    let restored = json(
        project(ALIAS, root).args(["--profile", "offline", "restore"]),
        "complete",
    );
    assert_eq!(restored["packages"][0]["acquisition"], "cache");
    assert_eq!(fs::read(profile_lock).unwrap(), bytes);
    assert!(offline.join("renv/library").is_dir());
    let demo = Path::new(restored["packages"][0]["library"].as_str().unwrap()).join("demo.R");
    fs::write(demo, "library(onlyInPackageDemo)").unwrap();
    let status = json(
        isolated(&mut cli(MAIN), root)
            .current_dir(&path)
            .arg("--tool-library")
            .arg(env::var_os("RENV3_TEST_TOOL_LIBRARY").unwrap())
            .args(["--profile", "offline", "status"]),
        "complete",
    );
    assert!(!status.to_string().contains("onlyInPackageDemo"));
}

#[test]
fn setup_snapshots_updates_unless_disabled() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    #[cfg(unix)]
    let root = &{
        let alias = root.join("alias");
        fs::create_dir(root.join("real")).unwrap();
        std::os::unix::fs::symlink("real", &alias).unwrap();
        alias
    };
    restore_fixture(root, &[]);
    let path = root.join("project");
    let lock = path.join("renv.lock");
    let bytes = fs::read(&lock).unwrap();
    #[cfg(unix)]
    {
        let lock: Value = serde_json::from_slice(&bytes).unwrap();
        assert_eq!(lock["R"]["Repositories"][0]["URL"], fixture_repo(root));
    }
    fs::write(path.join("analysis.R"), "library(cliExact)").unwrap();
    fs::create_dir_all(path.join("renv")).unwrap();
    let activate = path.join("renv/activate.R");
    fs::write(&activate, "# keep this activation script").unwrap();
    let log = root.join("progress");
    let setup = json(
        project(ALIAS, root)
            .args([
                "setup",
                "--no-snapshot",
                "--update",
                "--library",
                "target",
                "--quiet",
            ])
            .stderr(fs::File::create(&log).unwrap()),
        "complete",
    );
    assert!(fs::read(&log).unwrap().is_empty());
    assert_eq!(setup["snapshot"], false);
    let phases = &setup["phases"];
    assert!(phases.get("snapshot").is_none());
    assert_eq!(
        phases["restore"]["packages"][0]["restore_outcome"], "exact",
        "{setup}"
    );
    assert_eq!(phases["populate"]["status"], "complete");
    assert_eq!(phases["update"]["status"], "complete");
    assert_eq!(phases["verify"]["status"], "complete");
    assert_eq!(phases["verify"]["verified"], 2);
    assert!(phases.get("upgrade").is_none());
    verify_fixture(root, &root.join("target"));
    assert!(root.join("target/cliExact/DESCRIPTION").exists());
    assert_eq!(fs::read(&lock).unwrap(), bytes);

    restore_fixture(root, &["update"]);
    let updated = json(
        project(MAIN, root)
            .env("R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE", "0")
            .args(["setup", "--update", "--library", "target"])
            .arg("--repo")
            .arg(format!("CRAN={}", fixture_repo(root)))
            .stderr(fs::File::create(&log).unwrap()),
        "complete",
    );
    let phases = &updated["phases"];
    let restored = &phases["restore"]["packages"][0];
    assert_eq!(restored["restore_outcome"], "exact");
    assert_eq!(restored["after"]["version"], "1.2.3");
    let changes = phases["update"]["packages"].as_array().unwrap();
    assert!(
        changes.iter().any(|row| row["package"] == "cliFixture"
            && row["outcome"] == "updated"
            && row["after"]["version"] == "2.3.4"),
        "{updated}"
    );
    verify_fixture_version(root, &root.join("target"), "2.3.4");
    let progress = fs::read_to_string(log).unwrap();
    assert!(progress.contains("Setup complete"), "{progress}");
    assert!(!progress.contains("exact cliFixture 1.2.3"), "{progress}");
    assert_eq!(updated["snapshot"], true);
    assert_eq!(phases["snapshot"]["written"], true);
    let saved: Value = serde_json::from_slice(&fs::read(lock).unwrap()).unwrap();
    assert_eq!(saved["Packages"]["cliFixture"]["Version"], "2.3.4");
    assert_eq!(saved["Packages"]["cliExact"]["Version"], "1.2.3");
    assert_eq!(
        fs::read_to_string(activate).unwrap(),
        "# keep this activation script"
    );
}

#[test]
fn setup_adds_an_unpinned_dependency_from_the_cache() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    json(
        project(MAIN, root).args(["restore", "--library", "seed"]),
        "complete",
    );

    let path = root.join("project");
    fs::rename(&path, root.join("seed-project")).unwrap();
    fs::create_dir(&path).unwrap();
    fs::write(path.join("analysis.R"), "library(cliFixture)").unwrap();
    let setup = json(
        project(MAIN, root)
            .env("RENV_PATHS_LOCKFILE", "./other.lock")
            .args(["setup", "--extra", "cliExact", "--repo"])
            .arg(format!("CRAN={}", fixture_repo(root))),
        "complete",
    );
    let row = setup["phases"]["populate"]["packages"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["package"] == "cliFixture")
        .unwrap();
    assert_eq!(row["package"], "cliFixture", "{setup}");
    assert_eq!(row["outcome"], "cache_hit_unverified", "{setup}");
    assert_eq!(row["restore_outcome"], "added", "{setup}");
    assert_eq!(setup["phases"]["verify"]["status"], "complete");
    verify_fixture(root, Path::new(setup["library"].as_str().unwrap()));
    assert_eq!(setup["snapshot"], true);
    assert!(!path.join("renv.lock").exists());
    let saved: Value = serde_json::from_slice(&fs::read(path.join("other.lock")).unwrap()).unwrap();
    assert_eq!(saved["Packages"]["cliFixture"]["Version"], "1.2.3");
    assert!(saved["Packages"].get("cliExact").is_none());
    assert!(
        Path::new(setup["library"].as_str().unwrap())
            .join("cliExact/DESCRIPTION")
            .is_file()
    );
}

#[test]
fn partial_setup_adds_verified_dependencies_and_keeps_unresolved_pins() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &["subset"]);
    let path = root.join("project");
    let lock = path.join("renv.lock");
    let before: Value = serde_json::from_slice(&fs::read(&lock).unwrap()).unwrap();
    fs::write(path.join("analysis.R"), "library(cliExact)").unwrap();
    let result = json(
        project(MAIN, root)
            .args(["setup", "--repo"])
            .arg(format!("CRAN={}", fixture_repo(root))),
        "partial",
    );
    assert_eq!(result["phases"]["snapshot"]["written"], true, "{result}");
    let saved: Value = serde_json::from_slice(&fs::read(lock).unwrap()).unwrap();
    assert_eq!(saved["Packages"]["cliExact"]["Version"], "1.2.3");
    assert_eq!(
        saved["Packages"]["cliMissing"],
        before["Packages"]["cliMissing"]
    );
}

#[test]
fn cache_list_ignores_invalid_relocated_profile() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    fs::create_dir_all(root.join("project/custom")).unwrap();
    fs::write(root.join("project/custom/profile"), "../invalid\n").unwrap();
    let cache = json(
        project(MAIN, root)
            .env("RENV_PATHS_RENV", "custom")
            .args(["cache", "list"]),
        "complete",
    );
    assert_eq!(cache["operation"], "cache_list");
    assert!(cache["entries"].as_array().unwrap().is_empty());
}

#[test]
fn relocated_saved_profile_selects_the_status_and_install_target() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let path = root.join("project");
    let lock = fs::read(path.join("renv.lock")).unwrap();
    let profiles = path.join("custom/profiles");
    for name in ["dev", "prod"] {
        let profile = profiles.join(name);
        fs::create_dir_all(&profile).unwrap();
        fs::write(profile.join("renv.lock"), &lock).unwrap();
    }
    fs::write(path.join("custom/profile"), "dev\n").unwrap();
    fs::create_dir_all(path.join("renv")).unwrap();
    fs::write(path.join("renv/profile"), "other\n").unwrap();
    fs::write(path.join(".Rprofile"), "stop('unexpected startup')").unwrap();

    let command = || {
        let mut cmd = project(MAIN, root);
        cmd.env("RENV_PATHS_RENV", "custom");
        cmd
    };
    let status = json(command().arg("status"), "complete");
    let Some(lockfile) = status["lockfile"].as_str() else {
        panic!("Missing saved profile lockfile in {status}");
    };
    let selected_lock = Path::new(lockfile);
    assert!(
        selected_lock.ends_with("custom/profiles/dev/renv.lock"),
        "{status}"
    );
    let target = Path::new(status["libraries"][0].as_str().unwrap());
    assert!(target.starts_with(selected_lock.parent().unwrap()));
    let selected_root = json(
        command()
            .env("RENV_PROFILE", "prod")
            .args(["--profile", "default", "status"]),
        "complete",
    );
    assert_eq!(selected_root["profile"], "");
    assert_eq!(
        fs::canonicalize(selected_root["lockfile"].as_str().unwrap()).unwrap(),
        path.join("renv.lock").canonicalize().unwrap()
    );
    let sibling = json(
        command().env("RENV_PROFILE", "prod").arg("status"),
        "complete",
    );
    assert!(
        sibling["lockfile"]
            .as_str()
            .unwrap()
            .ends_with("/prod/renv.lock")
    );
    let explicit = json(
        command()
            .env("RENV_PROFILE", "prod")
            .args(["--profile", "dev", "status"]),
        "complete",
    );
    assert_eq!(explicit["libraries"], status["libraries"]);
    assert_eq!(explicit["lockfile"], status["lockfile"]);

    if let Some(engine) = env::var_os("RENVVV_TEST_PAK_ENGINE").filter(|p| !p.is_empty()) {
        let other = path.join("renv/profiles/dev");
        fs::create_dir_all(&other).unwrap();
        let mut wrong: Value = serde_json::from_slice(&lock).unwrap();
        wrong["R"]["Repositories"][0]["URL"] = json!(format!("{}/unused", fixture_repo(root)));
        fs::write(other.join("renv.lock"), wrong.to_string()).unwrap();
        let result = json(
            command()
                .env_remove("RENV_CONFIG_PAK_ENABLED")
                .env_remove("RENV_CONFIG_REPOS_OVERRIDE")
                .env("RENVVV_PROVISION_RENV", "true")
                .env("RENVVV_TOOL_DIR", engine)
                .arg("install")
                .arg(root.join("cliFixture").to_string_lossy().replace('\\', "/")),
            "complete",
        );
        assert!(result["provisioner"].is_null(), "{result}");
        verify_fixture(root, target);
    }
    json(
        command()
            .args(["install", "cliFixture", "--backend", "native", "--repo"])
            .arg(format!("CRAN={}", fixture_repo(root))),
        "complete",
    );
    verify_fixture(root, target);
    assert!(!Path::new(sibling["libraries"][0].as_str().unwrap()).exists());
    assert_eq!(
        fs::read_to_string(path.join("custom/profile")).unwrap(),
        "dev\n"
    );
    assert_eq!(
        fs::read_to_string(path.join("renv/profile")).unwrap(),
        "other\n"
    );
    assert_eq!(fs::read(path.join("renv.lock")).unwrap(), lock);
    for name in ["dev", "prod"] {
        assert_eq!(
            fs::read(profiles.join(name).join("renv.lock")).unwrap(),
            lock
        );
    }
}

#[test]
fn initialising_a_profile_keeps_the_saved_selection() {
    for args in [&["restore", "--relaxed"][..], &["setup"]] {
        let dir = tempdir().unwrap();
        let root = dir.path();
        fs::create_dir_all(root.join("project/renv")).unwrap();
        let selector = root.join("project/renv/profile");
        fs::write(&selector, "work\n").unwrap();
        let result = json(project(MAIN, root).args(args), "complete");
        if args == ["setup"] {
            assert_eq!(result["phases"]["init"]["status"], "complete", "{result}");
            for phase in ["restore", "upgrade", "update"] {
                assert!(result["phases"].get(phase).is_none(), "{result}");
            }
        }
        assert_eq!(fs::read_to_string(selector).unwrap(), "work\n");
        assert!(!root.join("project/renv.lock").exists());
        assert_eq!(
            root.join("project/renv/profiles/work/renv.lock").exists(),
            args == ["setup"]
        );
    }
}

#[cfg(unix)]
#[test]
fn setup_rejects_linked_lockfiles_before_installing() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    let path = root.join("project");
    fs::create_dir(&path).unwrap();
    let shared = root.join("shared.lock");
    fs::write(&shared, "{}").unwrap();
    std::os::unix::fs::symlink(&shared, path.join("renv.lock")).unwrap();
    let result = json(project(MAIN, root).arg("setup"), "error");
    assert_eq!(
        result["message"],
        "Unsafe linked project infrastructure path."
    );
    std::os::unix::fs::symlink(root, path.join("linked")).unwrap();
    let result = json(
        project(MAIN, root)
            .env("RENV_PATHS_LOCKFILE", "./linked/other.lock")
            .arg("setup"),
        "error",
    );
    assert_eq!(
        result["message"],
        "Unsafe linked project infrastructure path."
    );
    assert!(!root.join("other.lock").exists());
    assert_eq!(fs::read_to_string(shared).unwrap(), "{}");
    assert!(!path.join("renv").exists());
}

#[cfg(unix)]
#[test]
fn initialisation_does_not_follow_a_shared_startup_file() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    fs::create_dir(root.join("project")).unwrap();
    let shared = root.join("shared.R");
    fs::write(&shared, "options(width = 100)\n").unwrap();
    std::os::unix::fs::symlink(&shared, root.join("project/.Rprofile")).unwrap();
    for args in [
        &["init"][..],
        &["populate"],
        &["restore", "--relaxed"],
        &["setup"],
        &["setup", "--upgrade"],
    ] {
        json(project(MAIN, root).args(args), "error");
        assert_eq!(
            fs::read_to_string(&shared).unwrap(),
            "options(width = 100)\n"
        );
        assert!(!root.join("project/renv").exists());
    }
}

#[test]
fn status_reports_a_missing_configured_library_without_creating_it() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    let path = root.join("project");
    fs::create_dir(&path).unwrap();
    fs::write(path.join(".Rprofile"), "source('renv/activate.R')").unwrap();
    fs::write(path.join("renv.lock"), r#"{"R":{"Version":"4.6.2"},"Packages":{"cli":{"Package":"cli","Version":"3.6.6","Source":"Repository","Repository":"CRAN","Requirements":["missingPin"]}}}"#).unwrap();
    let libraries = root.join("empty-root");
    for configured in [false, true] {
        let mut cmd = project(MAIN, root);
        if configured {
            cmd.env("RENV_PATHS_LIBRARY_ROOT", &libraries);
        }
        let result = json(cmd.arg("status"), "complete");
        let expected = if configured {
            libraries.clone()
        } else {
            path.join("renv")
        };
        let actual = Path::new(result["libraries"][0].as_str().unwrap());
        // R expands short Windows user names and resolves /var on macOS.
        // The expected library root itself must not exist yet.
        let parent = expected.parent().unwrap().canonicalize().unwrap();
        assert!(
            actual.ancestors().any(|dir| {
                dir.file_name() == expected.file_name()
                    && dir.parent().and_then(|p| p.canonicalize().ok()).as_ref() == Some(&parent)
            }),
            "{result}"
        );
        let cli = result["packages"]
            .as_array()
            .unwrap()
            .iter()
            .find(|x| x["package"] == "cli")
            .unwrap();
        assert!(cli["installed"].is_null());
        let issue = result["issues"]["cli"].as_str().unwrap();
        assert!(issue.contains("missingPin"), "{result}");
        assert!(!expected.exists());
    }
}

#[test]
fn status_reads_a_relative_branch_lock_with_an_empty_saved_profile() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let path = root.join("project");
    fs::create_dir_all(path.join("custom")).unwrap();
    fs::write(path.join("custom/profile"), "").unwrap();
    fs::write(path.join(".Rprofile"), "stop('no startup')").unwrap();
    let branch = path.join("branch.lock");
    fs::copy(path.join("renv.lock"), &branch).unwrap();
    fs::write(path.join("renv.lock"), "unrelated lock").unwrap();
    let before = fs::read(&branch).unwrap();
    let sibling = root.join("sibling");
    fs::create_dir(&sibling).unwrap();
    fs::write(sibling.join("branch.lock"), "sibling lock").unwrap();
    let run = || {
        let mut cmd = project(MAIN, root);
        cmd.env("RENV_PATHS_RENV", "custom")
            .env("RENV_PATHS_LOCKFILE", "branch.lock");
        cmd
    };
    let status = json(run().arg("status"), "complete");
    assert!(
        status["lockfile"]
            .as_str()
            .unwrap()
            .ends_with("/project/branch.lock")
    );
    assert_eq!(status["profile"], "");
    json(
        run()
            .args(["install", "cliFixture", "--backend", "native", "--repo"])
            .arg(format!("CRAN={}", fixture_repo(root))),
        "complete",
    );
    let loaded = json(run().args(["status", "--load"]), "complete");
    assert_eq!(status["libraries"], loaded["libraries"]);
    let row = loaded["packages"]
        .as_array()
        .unwrap()
        .iter()
        .find(|p| p["package"] == "cliFixture")
        .unwrap();
    assert_eq!(row["loadability"], "loadable");
    assert_eq!(row["version_match"], "match");
    assert_eq!(fs::read(&branch).unwrap(), before);
    assert_eq!(fs::read_to_string(path.join("custom/profile")).unwrap(), "");
    assert_eq!(
        fs::read_to_string(path.join("renv.lock")).unwrap(),
        "unrelated lock"
    );
    assert_eq!(
        fs::read_to_string(sibling.join("branch.lock")).unwrap(),
        "sibling lock"
    );
}

#[test]
fn managed_snapshots_include_only_required_system_recommendations() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    let path = root.join("project");
    fs::create_dir(&path).unwrap();
    let libraries = root.join("libraries");
    let fixture = r#"
        .libPaths(c(commandArgs(TRUE)[1], .libPaths()))
        stopifnot(file.exists(file.path(.Library, "MASS", "DESCRIPTION")))
        project <- normalizePath("project", winslash = "/")
        writeLines(c("Package: demo", "Version: 1.0", "Imports: MASS"), "project/DESCRIPTION")
        renv::settings$snapshot.type("explicit", project = project)
        dir.create(renv::paths$library(project = project), recursive = TRUE)
        cat(read.dcf(file.path(.Library, "MASS", "DESCRIPTION"), "Version")[1, 1])
    "#;
    // Pass multiline R code as a file. Windows Rscript may crash when it
    // parses this fixture as a long, quoted -e argument.
    fs::write(root.join("recommended.R"), fixture).unwrap();
    let version = run(
        isolated(&mut Command::new("Rscript"), root)
            .env("RENV_PATHS_LIBRARY_ROOT", &libraries)
            .args(["--vanilla", "recommended.R"])
            .arg(env::var_os("RENV3_TEST_TOOL_LIBRARY").unwrap()),
        0,
    );
    let snapshot = || {
        let mut cmd = project(MAIN, root);
        cmd.env("RENV_PATHS_LIBRARY_ROOT", &libraries)
            .arg("snapshot");
        cmd
    };
    let first = json(&mut snapshot(), "complete");
    assert_eq!(first["packages"]["MASS"]["Version"], version.trim());
    let lock = path.join("renv.lock");
    let before = fs::read(&lock).unwrap();
    let second = json(&mut snapshot(), "complete");
    assert_eq!(first["packages"], second["packages"]);
    assert_eq!(fs::read(&lock).unwrap(), before);
    assert!(!fs::read_dir(&path).unwrap().any(|entry| {
        entry
            .unwrap()
            .file_name()
            .to_string_lossy()
            .starts_with("renv-incomplete-")
    }));
    json(
        snapshot()
            .arg("--library")
            .arg(first["libraries"][0].as_str().unwrap()),
        "failed",
    );
    assert_eq!(fs::read(&lock).unwrap(), before);
}

#[test]
fn standalone_status_separates_ambient_packages_from_the_restore_target() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let ambient = root.join("ordinary");
    json(
        project(MAIN, root)
            .args(["restore", "--exact", "--library"])
            .arg(&ambient),
        "complete",
    );
    let path = root.join("project");
    fs::remove_file(path.join("renv.lock")).unwrap();
    fs::write(path.join("analysis.R"), "library(cliFixture)").unwrap();
    let command = || {
        let mut cmd = project(MAIN, root);
        cmd.env("R_LIBS", &ambient);
        cmd
    };
    json(command().arg("snapshot"), "complete");
    let lock = fs::read(path.join("renv.lock")).unwrap();
    let result = json(command().arg("status"), "complete");
    assert_eq!(result["library_context"], "standalone_lock", "{result}");
    let row = &result["packages"][0];
    assert_eq!(row["package"], "cliFixture");
    assert_eq!(row["version_match"], "missing");
    assert_eq!(row["ambient"]["version"], "1.2.3");
    let text = run(command().arg("status"), 0);
    assert!(text.contains("ordinary R 1.2.3"), "{text}");
    let explicit = run(command().args(["status", "--library"]).arg(&ambient), 0);
    let target = result["restore_target"].as_str().unwrap();
    assert!(explicit.contains("ordinary"), "{explicit}");
    assert!(
        explicit.contains(&format!("Default restore target  {target}")),
        "{explicit}"
    );
    assert_eq!(fs::read(path.join("renv.lock")).unwrap(), lock);
    assert!(!path.join("renv").exists());
}

#[test]
fn invocation_roots_override_saved_install_selection_and_update_preflights() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &[]);
    let policy = root.join("project/renvvv.json");
    let lock = root.join("project/renv.lock");
    let bytes = fs::read(&lock).unwrap();
    fs::write(&policy, r#"{"operations":{"install":{"packages":["different"]},"update":{"pins":{"cliFixture":{"commit":"locked"}}}}}"#).unwrap();
    let invalid = json(
        project(MAIN, root).args(["restore", "--update", "--library", "invalid"]),
        "error",
    );
    assert!(
        invalid["message"]
            .as_str()
            .unwrap()
            .contains("commit evidence for package pin cliFixture"),
        "{invalid}"
    );
    assert!(!root.join("invalid/cliFixture").exists());
    for args in [
        &["install", "cliFixture"][..],
        &["install", "--packages", "cliFixture"],
    ] {
        let lib = root.join(format!("target{}", args.len()));
        let result = json(
            project(MAIN, root)
                .args(args)
                .args(["--backend", "native", "--library"])
                .arg(&lib),
            "complete",
        );
        assert_eq!(result["policy_sources"]["packages"], "argument", "{result}");
        verify_fixture(root, &lib);
    }
    assert_eq!(fs::read(lock).unwrap(), bytes);
}

#[test]
fn update_only_skip_preserves_partial_restore() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    restore_fixture(root, &["subset"]);
    let lock = root.join("project/renv.lock");
    let bytes = fs::read(&lock).unwrap();
    fs::write(
        root.join("project/renvvv.json"),
        r#"{"operations":{"update":{"skip":["cliMissing"]}}}"#,
    )
    .unwrap();
    let result = json(
        project(MAIN, root).args(["restore", "--update", "--library", "target"]),
        "partial",
    );
    let phases = &result["phases"];
    assert_eq!(phases["restore"]["status"], "partial", "{result}");
    assert_eq!(phases["update"]["status"], "complete", "{result}");
    let missing = |report: &Value| {
        report["packages"]
            .as_array()
            .unwrap()
            .iter()
            .find(|row| row["package"] == "cliMissing")
            .unwrap()["outcome"]
            .clone()
    };
    assert_eq!(missing(&phases["update"]), "skipped", "{result}");
    assert_eq!(missing(&result), missing(&phases["restore"]), "{result}");
    assert!(!root.join("target/cliMissing").exists());
    verify_fixture(root, &root.join("target"));
    assert_eq!(fs::read(lock).unwrap(), bytes);
}
