<!-- SPECKIT START -->
Use `.specify/memory/constitution.md` as durable project memory and the active
concise feature plan as the implementation brief. Default Spec Kit workflow:
the active plan is `specs/068-reference-coverage-and-transfer/plan.md`;
create or update one `plan.md` under `specs/<feature>/`; keep it under 100
nonblank lines and target 1,500 words, with goals, requirements, technical
decisions, package surfaces, a short work checklist, verification, and open
questions. Close a plan to unrelated refinements once implementation is done
except for maintainer, CI, or post-push work. Do not create separate
`spec.md`, `tasks.md`, research, data-model, contract, quickstart, or checklist
artifacts unless explicitly requested.

For this R package, do not edit generated `NAMESPACE`, `man/*.Rd`, or pkgdown
HTML directly; update roxygen or package metadata and regenerate with the
configured R tooling version. Inspect generated diffs immediately and treat
unexpected authorship, reference, alias, or export changes as source/toolchain
failures. Center `OpenSpecy` object structure (`wavenumber`, `spectra`,
`metadata`) and object attributes in function flows and examples.
Review public APIs before implementation: infer derived state, avoid speculative
flags, prefer input-triggered optional steps, keep one-caller helpers internal,
and preserve base-pipe composability.
For same-output function improvements, keep old comparison code in
`benchmarks/`, add or update a repeated benchmark that flags material
regressions, and keep `tests/` focused on current package behavior. Run focused
tests before full tests, documentation, and package checks. Classify the current
tranche as presentation-only, bundled-app behavior, package/scientific, or
hosted/release; run only the smallest invalidated gate during iteration and run
triggered broad gates once on the final candidate. Reuse passing evidence while
its covered files, inputs, dependencies, and contracts are unchanged. After two
failures in the same broad stage, isolate a focused reproducer before rerunning.
Network tests must
guard the actual download host. Keep long-running tests manual or GitHub Actions
guarded. For reference-library or other long-running external workflows, run
raw dataset intake through `openspecy-ingest-reference-datasets`: keep
`rawrefdata/` ignored, never write within a directory receiving an active
transfer, use one folder/cleaner and exact `Processed/CleanedOS_raw.rds` output
per dataset, distinguish source-declared licenses from maintainer use
assumptions, and require verified FTIR/Raman type, faithful intensity units and
transmission mode, an approved diagnostic plot, warning-free
`check_OpenSpecy()`, and a serialization recheck before saving. Preclean massive
sources out of core (QMe14S at 6 cm^-1 with cross-chunk hash deduplication), and
curate class tables only after the validated cleaned object exists. Then run
subset probes and staged temp-output/logged rebuilds before a full run; define
representative kernel dimensions, expected time/memory, progress boundaries,
checkpoint behavior, and a stop/restart threshold before production scale; compare
rebuilt artifacts against available legacy IDs, wavenumber axes, metadata
counts/names, warnings, and representative `OpenSpecy` joins or matches before
claiming completion. Apply `openspecy-rebuild-reference-library` for official
rebuilds: persist and freeze the exact source/code/artifact hashes, pruning and
reassignment policy, cross-class enablement plus threshold/operator, model
method, signature/reuse policy, budgets, and output target. Separately freeze
source-local near-duplicate cohort keys, threshold/operator, survivor order,
and placement after exact hashes; do not pool distinct identities merely by a
broad class. Inventory cohort sizes before production and explicitly select
bounded correlation blocks unless a measured dense allocation fits the budget;
record the largest block and avoided/accepted square allocation. Bound source
hashing end to end, including its missing-value scan and current/legacy hash
transforms; freeze the maximum column block and record per-source chunk
telemetry. When file-backed source records do not fit together, use path-backed
  two-pass staging: capture source-local hash/correlation removals in quarantine,
  persist only retained normalized metadata plus bounded spectral blocks, release
  each first-pass matrix, plan global exclusions/hashes from staged IDs or
  streamed keys before allocating the metadata union, capture removals from
  source-local shards, bind retained metadata rows only, and then merge only
  staged blocks. Never subset or copy a nearly all-retained full metadata table
  merely to apply those filters or drop blank columns. Allocate a dense target only when its modeled
bytes plus measured baseline stay under the frozen threshold; otherwise write
target-axis-complete blocks directly to temporary HDF5, consume that target
blockwise during recipe staging, and remove it after success or failure. Prove
exact same/variable-axis values, unique names, NA envelopes, alignment, and
cleanup; record storage mode plus modeled/staged bytes. Drop approved/globally empty
metadata early and compact repeated non-key character fields only losslessly;
restore public metadata values, classes, and order before return. Freeze separate
hash/merge blocks, release superseded source references before replacement
matrices, and freeze a bounded merge garbage-collection cadence when temporary
heap retention can breach the budget. Verify unchanged files between passes, prove output
equivalence on same/variable axes, and record prefilter/compaction/merge
  telemetry, including pre-bind/retained rows and copy-free blank removal. Once the merged target is available in memory or file-backed, join only output metadata columns
in frozen row blocks without copying the full table; update hierarchy and count
retention in place/on minimum projections, swap only recipe-specific metadata
columns for serialization, and record block/copy telemetry. Bound unmatched or
missing-value diagnostics to representative values while preserving exact
aggregate and explicit collapsed-row counts, and coalesce colliding lookup
columns in the same join pass. If a production
target crosses its stop threshold, preserve it,
isolate the exact read/hash/merge/recipe kernel, prove an output-identical
bounded replacement, refreeze, and restart into a fresh target. Balance retained, reassigned, ordinary
removals, cross-class removals, and other exclusions; preserve every removed
ingested spectrum in quarantine with its stable ID, source, removal stage, rule,
and reason. When simultaneous recipe or quarantine matrices exceed the budget,
process one file-backed recipe/block at a time, promote ordinary RDS recipes
sequentially, and store removed spectra in hashed `OpenSpecy` shards whose
counts balance the ledger. Freeze the large-build trigger and global
`prune_lib()` enablement separately from source-local identity deduplication;
and restate those settings in the handoff. Canonical app-facing dataset
metadata must come from a tracked slug-keyed dictionary: every released row
has a descriptive nonblank `library_name` plus exact `Observed`/`Computed`
provenance while detailed origin remains available. Metadata-only corrections
may create a signed immutable child release without spectral rebuilding only
when parent/artifact/mapping/code hashes are frozen, target-only deltas and
exact spectra/axes/IDs/attributes/untouched metadata are proved, all outputs
re-read cleanly, and no filtering, pruning, medoid, or model work occurs. Add
each patch rule at the dataset-local artifact boundary before the next full
build; the regular final join validates but never repairs it, and retire the
release-specific migration once all dataset artifacts are native. Supervised
training parents, search and fallback references, fitted output classes and all
active holdout roles require named classes. Apply signed source corrections
first and preserve catch-all or unresolved assignments, including mixed-answer
rubrics, in a separate exclusion ledger. Compare candidates on identical
eligible rosters. Frozen holdout work must
pin inputs, truth, artifacts, and output-determining controls, return through
compatibility/probe gates after
any invalidating change, and never tune a candidate on the same holdout. The
Shiny application may be bundled in this repository
under `inst/`; when porting from `wincowgerDEV/OpenSpecy-shiny`, keep app code
there, compress/downsample images, remove orphaned/duplicate/raw/generated
assets, report package-size impact, test helpers/server modules headlessly where
feasible, verify installed app paths/assets, and use manual or CI-guarded app
smoke tests. Apply `openspecy-develop-shiny-app` for local app work: feed plots,
summaries, identification, quantification, metadata, and downloads from one
canonical final spectral reactive (`OpenSpecy`, or a plan-approved compact
`Specs` map with bounded indexed conversion); gate child inputs behind owner controls;
preserve native downloads; and verify affected no-upload/processed/identified
states with genuine files plus console/screenshot review. Routine app iteration
does not require R CMD check unless explicitly requested or release-facing.
When an analysis action changes, define one owner and explicit no-input, dirty,
running, current, and error/retry transitions; CSS and browser bridges may
reflect that state but must not compete to determine it.
Treat `.specify/memory/pipeline-diagram.html` as the canonical map of that
pipeline: do not deviate from it outside an explicit plan naming the diagram
component changed, and update the diagram in the same change.
For non-obvious scientific or processing controls, provide adjacent guidance
that names each input, its units or scale, the effect of choices or higher/lower
values, and important rejection, no-op, or interpretation consequences.
Package functionality and CRAN readiness take precedence over app convenience.
Locate symbols with `rg` and read bounded source/diff regions before whole large
files. Select only skills required by the affected surface, use compact test
reporters and decision-relevant failure excerpts, and keep complete verbose logs
in task-specific ignored `.codex-*` or OS temporary paths, never as loose files in the
repository root. Before handoff, reconcile every plan checkbox with evidence,
state deferred gates, inspect owned processes and `git status`, and clean task
scratch artifacts. Do not claim completion while promised long work is active
unless the user explicitly accepts a partial handoff. If routine app work exceeds 30 minutes
or reveals a higher change class, report and re-baseline that scope expansion.
The hosted Shinylive/WebAssembly app should be generated from the
bundled app by GitHub Actions, use the repo's wasm CRAN-like package repository
from a hardcoded package version/commit pin plus pinned app dependency closure,
stage only the small medoid/model libraries with guarded `get_lib()` workflows,
and verify startup, assets, dependency resolution, and library matching without
hand-editing generated web artifacts. Keep GitHub's `README.md` free of the
interactive embed. Maintain the pure HTML/CSS/JS landing and app shell in
`site/` at `/`, keep its iframe on relative `app/`, and build conventional
README-driven pkgdown docs at `/pkgdown/`. Treat
`Moore-Institute-4-Plastic-Pollution-Res/openspecy` as the hosting bridge and
keep workflows fork-portable while this package remains canonical. For
hosted UI work, preserve upload/download app mode with page-owned viewport
state, debounce brief Shiny busy transitions, and run the action-equivalent
preflight plus nested-frame browser smoke when a matching wasm artifact exists.
Every plan must classify hosted impact. Changes to `R/`, `DESCRIPTION`,
`inst/shiny/`, `site/`, README/pkgdown inputs, `tools/wasm/`, or deployment
workflows must run the fast `-HostedAppStatic` gate; add an exact-artifact
preflight for hosted runtime/route/interaction/assembly changes and reserve the
full clean-commit wasm rebuild for dependency/image/driver/pin or release-facing
changes. Hosted smoke fixtures must explicitly set output-determining controls
instead of relying on incidental defaults.
Remote synchronization is maintainer-owned by default: do not run `git push`,
`git pull`, or `git pull --rebase` unless the user explicitly authorizes that
specific operation in the current request. Earlier permission does not carry
forward to later operations.
<!-- SPECKIT END -->
