# Where renvvv adds to renv and pak

**Delegate by default. Verify the result. Recover selectively.**

Use renv for project selection, dependency discovery, lockfile records and
installation. Give ordinary resolution, binary choice and parallel transfers
to its cache-aware pak backend before acquiring archives. After each attempt
check the resulting target library. A failed batch can leave usable packages,
and a successful command can leave unmet requirements.

This is a maintenance guide. The roadmap describes intended changes, including
work after v0.16.0. Upstream issue links describe use cases and historical
failures. A link alone does not establish a bug in the installed version.

## Development roadmap

1. [Delegate development resolution](https://github.com/MiguelRodo/renvvv/issues/173)
   after [early backend selection](https://github.com/MiguelRodo/renvvv/issues/165).
   Compare cold, warm and disconnected runs against the same repository.
   Count index requests, archive downloads and repeated planning separately.
2. [Repair blocking prerequisites](https://github.com/MiguelRodo/renvvv/issues/179).
   An exact success is the preferred starting point. Move it only when a
   requested solution requires that change. Check both the new client and
   every affected working dependant, including dependants outside the request.
   Restore stays within the lock. Strict restore never substitutes. A broader
   setup update requires `--update`.
3. [Remove duplicate metadata reads](https://github.com/MiguelRodo/renvvv/issues/174)
   and [simplify provider selection](https://github.com/MiguelRodo/renvvv/issues/176).
   Measure the remaining native path after delegation. Prefer passing along
   evidence already read. Avoid a persistent index or another download pool.
4. [Unify constraint parsing](https://github.com/MiguelRodo/renvvv/issues/175)
   and [include required system recommendations](https://github.com/MiguelRodo/renvvv/issues/177).
   Preserve library order, explicit restrictions and the last good lockfile.
   Test both R entry points and the CLI.

## Exceptions to reassess

The reference combination for this review was R 4.6.2, renv 1.3.1 and pak
0.11.2. The isolated test engine used renv 1.3.1.9000 at
[1ca554e](https://github.com/rstudio/renv/commit/1ca554e79ff7d075de9742ad777ce3f698098f6e).
Look for capabilities in the actual loaded namespaces. Project pins and
provisioning tools can differ. Re-run the indicated checks before deleting
a guard or changing an upstream pin.

### Engine and project selection

- [Backend selection](../R/backend.R) and [worker provisioning](../R/provisioner.R)
  check for installed-package cache support and isolate the tool library.
  Released renv 1.3.1 lacked the integration tested in
  [renv #2518](https://github.com/rstudio/renv/issues/2518).
  Keep session-only hooks and policies in the caller when a worker cannot
  reproduce them. Remove the bootstrap when supported releases handle
  cache reuse and the caller's repository, authentication and cache rules.
  Check cold acquisition, an offline repeat and opt-outs in the backend tests.
- [Project renv](../R/populate-renv.R), [upgrade](../R/upgrade.R) and
  [setup](../R/setup.R) separate the activation version from the installer.
  An available tool namespace cannot prove that a project can load its own
  renv. See [renv #1066](https://github.com/rstudio/renv/issues/1066).
  Retire the extra checks once upstream can validate a target pin or an
  unpinned project installation without activating it or changing a pin.
  Exercise both a missing pin and a client that imports a newer project renv.
- The [CLI dispatcher](../cli/dispatch.R) isolates startup and reports
  effective storage. Vanilla R omits site configuration used in containers
  ([renv #2078](https://github.com/rstudio/renv/issues/2078)). Keep explicit
  library and profile choices ahead of trusted defaults. Drop special path
  handling when ordinary R and the isolated CLI agree without executing
  project startup code. Compare connected, mounted and plain Linux storage.

### Dependency and source selection

- [Project discovery](../R/explicit_restore.R) and [remote declarations](../R/populate-remotes.R)
  supplement renv's scan with direct bounds, held Git requests and per-package
  failures. A list of names alone loses constraints. For the discovery use
  case see [renv #647](https://github.com/rstudio/renv/issues/647). Prefer
  recorded Requirements for dependency names. Keep version checks where
  records lack bounds. Remove the separate walk once an upstream plan can
  preserve existing pins, ignored roots, shared dependencies and partial
  results. Exercise malformed declarations, version floors and stale locks.
- [Version policy](../R/policy.R) and [exact-first restore](../R/restore-first.R)
  separate exact successes, verified substitutions and blocked clients.
  An unrestricted solver update can change unrelated packages
  ([renv #2659](https://github.com/rstudio/renv/issues/2659)).
  Drop candidate selection once a constrained upstream plan preserves the
  smallest necessary changes and scoped recovery. Check vctrs with rlang,
  processx with ps, a reverse dependency with an upper bound and strict mode.
- [Binary providers](../R/providers.R), [release assets](../R/release-catalogue.R)
  and [archive recovery](../R/archive-source.R) cover explicit mirrors,
  pinned releases and selected archives. A package name and version cannot
  establish the build platform, repository or archive digest
  ([renv #1052](https://github.com/rstudio/renv/issues/1052)).
  Remove each special transport once the upstream backend can consume the
  same verified artifact and respect credential scope. Test a corrupt digest,
  wrong platform and a good second provider.
- [Bioconductor](../R/populate-bioc.R) checks branch identity and permits
  release migration only by request. A current repository cannot establish
  an older release's identity. See [renv #2170](https://github.com/rstudio/renv/issues/2170).
  Remove the mapping when supported renv versions recognise equivalent
  official sources while rejecting mismatched releases and mirrors. Run
  the population and provider tests with both branches.
- [Git and update handling](../R/update-sources.R) and [local recovery](../R/local-source.R)
  retain host, repository, subdirectory and commit identity. A matching
  package version or movable branch is insufficient
  ([renv #1883](https://github.com/rstudio/renv/issues/1883)).
  Delegate record creation when available. Retire custom ref checks once
  the supported upstream API proves the intended origin and resolved SHA.
  Test an enterprise port, annotated tag, conflicting destination and offline commit.

### Publication and reporting

- [Recovery](../R/recovery.R) stages installation, checks loadability,
  distinguishes blocked clients and preserves independent successes
  ([renv #2077](https://github.com/rstudio/renv/issues/2077)). Older renv
  without `restore(strict, retry)` cannot use the same staged path. Remove
  splitting and rollback when upstream returns per-request results with
  equivalent isolation. Exercise a broken source beside a working client
  and an interrupted replacement.
- [Cache inspection](../R/cache.R) and recovery verify paths, identity
  and link targets across writable and shared caches. Directory presence
  does not prove usability ([renv #1946](https://github.com/rstudio/renv/issues/1946)).
  Reuse evidence only while the library is unchanged. Retire enumeration
  once upstream exposes matching candidates across roots with provenance.
  Check a changed link, a newly published entry and a cache-disabled project.
- [Snapshot](../R/snapshot.R), [unification](../R/unify.R) and setup use
  renv's records and protect the prior lock on incomplete discovery.
  A snapshot of installed packages alone cannot preserve omitted pins
  ([renv #2031](https://github.com/rstudio/renv/issues/2031)).
  Remove the merge and staging code when upstream can retain unresolved
  records and provenance while publishing verified changes atomically.
  Test missing dependencies, a stale writer, pinned Git metadata and a
  required recommended package present only in the system library.
- [Strategy](../R/strategy.R), [results](../R/results.R) and
  [status](../R/status.R) distinguish selected and actual backends,
  substitutions and failure causes. Backend console output cannot establish
  final loadability ([renv #1834](https://github.com/rstudio/renv/issues/1834)).
  Replace translation code when upstream provides credential-safe structured
  progress and per-package outcomes. Check quiet mode, JSON, partial exits
  and cancellation.

When changing an exception, update its rationale, upstream reference or
tested limitation, removal condition and regression coverage in the same PR.
