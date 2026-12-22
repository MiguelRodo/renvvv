# Decisions about renv, pak and custom behaviour

**Delegate by default. Verify the result. Recover selectively.**

Prefer public renv and pak interfaces where they work well. A custom
implementation can be a lasting advantage when measured performance,
reliability, reproducibility, recoverability, functionality or usability
justifies its maintenance cost. Consider who will diagnose failures and
which inputs can invalidate the evidence.

Use renv for project selection, dependency discovery and lockfile records.
Offer ordinary resolution, binary choice and parallel transfers to its
cache-aware pak backend before acquiring archives. After each attempt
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

5. [Apply a shared package policy](https://github.com/MiguelRodo/renvvv/issues/185)
   in R, the CLI and each setup phase. Keep policy outside renv.lock. The
   [projr integration](https://github.com/SATVILab/projr/issues/1529) can
   pass the same list without making either package depend on the other.

## Policy and reporting decisions

A package's origin alone does not decide whether the user wants it updated.
A Git data package may be required for restore and protected during updates.
Use `packages` to select roots and `exclude` to remove roots while allowing
dependencies. A `skip` forbids writes. A compatible installed package can
still serve its clients. Combine identity, version, source, commit and
artifact constraints where evidence is available. Report conflicts before
changing the library. Exercise both a missing protected dependency and a
compatible one across two profiles.

| Operation | Starting policy |
|---|---|
| Strict restore | Exact locked identities |
| Restore | Exact first, followed by targeted compatible repairs |
| Setup | Restore, then populate for development |
| Populate and relaxed restore | Permit compatible patch and minor changes immediately |
| Update and the explicit setup update phase | Permit major changes |

For a client that needs B 2.0 or later, keeping B 1.x can make the
environment unusable. Permit the necessary transitive major move across an
implicit default. Explicit limits, pins, skips and exact restoration remain
binding. Recheck working dependants before committing a change. Reassess
the default if real projects show avoidable churn or frequent unsatisfied
requests.

Report usability, original lockfile fidelity, compliance and snapshot
outcome independently. A working compliant substitution counts as success.
A partial lock or an unverified dependency must remain visible. Compare
against the starting lock even after setup snapshots. Test exit codes and
JSON alongside the R result, including a failed snapshot after successful
provisioning. Reassess this split when integration clients need a different
success criterion.

## Evidence and trade-offs

In a 12-package loopback trial with 3.6 seconds of added latency per binary,
the native path took 43.5 seconds for transfers and 62.2 seconds overall.
Delegating through cache-aware renv and pak took 7.4 seconds for transfers
and 48.3 seconds overall. On three small archives the extra worker startup
made the delegated run slower. A warm, reusable library should bypass both
bootstrap and network work. Repeat this comparison when startup costs or
upstream cache behaviour change.

In a native restore, planning 226 requests took 739 seconds before
installation. A previous interrupted run had already verified 31 binaries.
In a loopback trial with eight responses delayed by 250 ms each, serial
transfers took 2.64 seconds and a single batch took 0.95 seconds.
For exact pins, use libcurl through vectorized `download.file()` after
local checks, in groups of up to eight. Keep alternative selection ordered.
Only reuse HTTPS transfers with a matching URL and index checksum within
one R session. This costs temporary disk space until R exits. Custom
download hooks keep individual transfers. Recheck every archive before
use. Keep staged and published load checks separate because the two
libraries can resolve different dependencies. Reassess batching when
upstream supports equivalent verified transfers and retry reporting.

Filtering two 25,121-row indexes to 121 requested names took 0.014 seconds
including subsequent row searches, compared with 0.264 seconds for repeated
full searches in a local microbenchmark. A small filter keeps duplicate
versions and provider order without the cost of a second persistent index.
The cache planning tests also reduced repeated DESCRIPTION reads from 21 to
12 for a warm three-package fixture. Elapsed times varied. Reassess on
network filesystems before adding more caching or invalidation rules.

## Implementation choices

The reference combination for this review was R 4.6.2, renv 1.3.1 and pak
0.11.2. The isolated test engine used renv 1.3.1.9000 at
[1ca554e](https://github.com/rstudio/renv/commit/1ca554e79ff7d075de9742ad777ce3f698098f6e).
Look for capabilities in the actual loaded namespaces. Project pins and
provisioning tools can differ. Use the indicated checks to compare approaches when changing a guard or
an upstream pin.

### Engine and project selection

- [Backend selection](../R/backend.R) and [worker provisioning](../R/provisioner.R)
  check for installed-package cache support and isolate the tool library.
  Released renv 1.3.1 lacked the integration tested in
  [renv #2518](https://github.com/rstudio/renv/issues/2518).
  Keep session-only hooks and policies in the caller when a worker cannot
  reproduce them. Reassess worker provisioning when supported releases handle
  cache reuse and the caller's repository, authentication and cache rules.
  Check cold acquisition, an offline repeat and opt-outs in the backend tests.
  In [#191](https://github.com/MiguelRodo/renvvv/issues/191) the installed
  0.16.0 CLI forced native prewarming where R used the verified pak worker.
  Let the R selector decide for install, update, combined restore and update,
  and prewarm. Expose private tools during worker launch only so native
  recovery cannot count them as project dependencies.
- [Project renv](../R/populate-renv.R), [upgrade](../R/upgrade.R) and
  [setup](../R/setup.R) separate the activation version from the installer.
  An available tool namespace cannot prove that a project can load its own
  renv. See [renv #1066](https://github.com/rstudio/renv/issues/1066).
  Reassess these checks when upstream can validate a target pin or an
  unpinned project installation without activating it or changing a pin.
  Exercise both a missing pin and a client that imports a newer project renv.
- The [CLI dispatcher](../cli/dispatch.R) isolates startup and reports
  effective storage. Vanilla R omits site configuration used in containers
  ([renv #2078](https://github.com/rstudio/renv/issues/2078)). Keep explicit
  library and profile choices ahead of trusted defaults. Revisit path handling when ordinary R and the isolated CLI agree without executing
  project startup code. Compare connected, mounted and plain Linux storage.

### Dependency and source selection

- [Project discovery](../R/explicit_restore.R) and [remote declarations](../R/populate-remotes.R)
  supplement renv's scan with direct bounds, held Git requests and per-package
  failures. A list of names alone loses constraints. For the discovery use
  case see [renv #647](https://github.com/rstudio/renv/issues/647). Prefer
  recorded Requirements for dependency names. Keep version checks where
  records lack bounds. Revisit the separate walk when an upstream plan can
  preserve existing pins, ignored roots, shared dependencies and partial
  results. Exercise malformed declarations, version floors and stale locks.
- [Configured cellar archives](../R/explicit_restore.R) can be the only
  source on a disconnected machine. With an activation script but no
  project library, ordinary installation can bring in an unrequested renv.
  Keep the selected source tarball local through staged verification.
  For lockless discovery without custom rules or Git requests, renv 1.3.1's
  internal `renv_cellar_database` supplies configured paths. Check that the
  helper is available and fall back to normal discovery if it is absent.
  Recheck this integration when renv exposes an archive lookup API or changes
  the index format. The offline test in `test-discovery-routing.R` checks
  both a fresh project and one with an existing activation script.
- [Version policy](../R/policy.R) and [exact-first restore](../R/restore-first.R)
  separate exact successes, verified substitutions and blocked clients.
  Run the local checks with the same version policy as the pending pass.
  Searching native binary providers first removed otherwise eligible
  packages from the pak batch. The [exact restore regression](../tests/testthat/test-pak-exact.R)
  checks pak before native discovery, fallback at the locked version and
  an explicit pak opt-out. Recheck published packages before planning the
  remaining requests because a successful batch can leave missing pins.
  An unrestricted solver update can change unrelated packages
  ([renv #2659](https://github.com/rstudio/renv/issues/2659)).
  Reassess candidate selection when a constrained upstream plan preserves the
  smallest necessary changes and scoped recovery. Check vctrs with rlang,
  processx with ps, a reverse dependency with an upper bound and strict mode.
- [Binary providers](../R/providers.R), [release assets](../R/release-catalogue.R)
  and [archive recovery](../R/archive-source.R) cover explicit mirrors,
  pinned releases and selected archives. A package name and version cannot
  establish the build platform, repository or archive digest
  ([renv #1052](https://github.com/rstudio/renv/issues/1052)).
  Reassess each transport when the upstream backend can consume the
  same verified artifact and respect credential scope. Test a corrupt digest,
  wrong platform and a good second provider.
- [Bioconductor](../R/populate-bioc.R) checks branch identity and permits
  release migration only by request. A current repository cannot establish
  an older release's identity. See [renv #2170](https://github.com/rstudio/renv/issues/2170).
  Revisit the mapping when supported renv versions recognise equivalent
  official sources while rejecting mismatched releases and mirrors. Run
  the population and provider tests with both branches.
- [Git and update handling](../R/update-sources.R) and [local recovery](../R/local-source.R)
  retain host, repository, subdirectory and commit identity. A matching
  package version or movable branch is insufficient
  ([renv #1883](https://github.com/rstudio/renv/issues/1883)).
  Delegate record creation when available. Reassess ref verification when
  the supported upstream API proves the intended origin and resolved SHA.
  Test an enterprise port, annotated tag, conflicting destination and offline commit.

### Publication and reporting

- [Recovery](../R/recovery.R) stages installation, checks loadability,
  distinguishes blocked clients and preserves independent successes
  ([renv #2077](https://github.com/rstudio/renv/issues/2077)). Older renv
  without `restore(strict, retry)` cannot use the same staged path. Reassess batch splitting and rollback when upstream returns per-request results with
  equivalent isolation. Exercise a broken source beside a working client
  and an interrupted replacement.
- [Cache inspection](../R/cache.R) and recovery verify paths, identity
  and link targets across writable and shared caches. Directory presence
  does not prove usability ([renv #1946](https://github.com/rstudio/renv/issues/1946)).
  Reuse evidence only while the library is unchanged. Revisit enumeration when upstream exposes matching candidates across roots with provenance.
  Check a changed link, a newly published entry and a cache-disabled project.
- [Snapshot](../R/snapshot.R), [unification](../R/unify.R) and setup use
  renv's records and protect the prior lock on incomplete discovery.
  A snapshot of installed packages alone cannot preserve omitted pins
  ([renv #2031](https://github.com/rstudio/renv/issues/2031)).
  Revisit merging and staging when upstream can retain unresolved
  records and provenance while publishing verified changes atomically.
  Test missing dependencies, a stale writer, pinned Git metadata and a
  required recommended package present only in the system library.
- [Strategy](../R/strategy.R), [results](../R/results.R) and
  [status](../R/status.R) distinguish selected and actual backends,
  substitutions and failure causes. Backend console output cannot establish
  final loadability ([renv #1834](https://github.com/rstudio/renv/issues/1834)).
  Reassess result translation when upstream provides credential-safe structured
  progress and per-package outcomes. Check quiet mode, JSON, partial exits
  and cancellation.

When revisiting a decision, record the evidence, trade-offs, tests and
circumstances that would warrant a further review. A comparable upstream
feature is a reason to compare outcomes. A well-supported local solution
can remain the better choice.
