<!--
Sync Impact Report
Version change: 3.26.0 -> 3.27.0
Modified principles/sections:
- Reference Library and External Workflow Verification: require named material targets in supervised reference and holdout data
Added sections:
- None
Removed sections:
- None
Dependent guidance:
- Plan template, reference coverage plan and v1 library constitution, plan, and roadmap: synchronized
Follow-up TODOs:
- None
-->

# OpenSpecy Constitution

## Core Principles

### I. Scientific Spectral Integrity
OpenSpecy changes MUST preserve the scientific meaning of Raman and FTIR spectral
data. Public functions MUST keep wavenumber axes, intensity values, metadata,
identifiers, object classes, object attributes, and units coherent through
reading, processing, matching, plotting, and export workflows. Any algorithmic
change that can alter spectral interpretation MUST document the intended effect,
expected numerical tolerance, and user-visible consequences before
implementation.

Rationale: This package supports spectroscopy workflows where small processing
or metadata errors can change material identification results and lead to
incorrect scientific conclusions.

### II. OpenSpecy Object Contract
The `OpenSpecy` object structure MUST stay central to package design, function
interfaces, tests, and examples. Canonical `OpenSpecy` objects are three-part
lists with names `wavenumber`, `spectra`, and `metadata`; `wavenumber` is the
shared spectral axis, `spectra` is a two-dimensional matrix with one row per
wavenumber and one column per spectrum, and `metadata` is a `data.table` with
one row per spectrum. Column names in `spectra` MUST remain unique and aligned
with rows in `metadata`; function changes MUST preserve or deliberately update
that alignment through `as_OpenSpecy()`, `OpenSpecy()`, or documented conversion
helpers.

When an explicit feature plan introduces a compact `Specs` representation for a
hyperspectral map, that `Specs` object MAY be the canonical full-map analysis
state. Representation-aware accessors MUST preserve source order, metadata,
coordinates, background state, and transformation provenance without requiring
the complete dense map to be decompressed. A consumer that requires
`OpenSpecy` MUST materialize only its documented boundary, such as one selected
spectrum or a genuinely collapsed set of analysis units.

Filtering, joining, splitting, reducing, and model-preparation code MUST keep
`spectra` columns and `metadata` rows in the same order and length. Logical
filters derived from metadata MUST handle `NA` values deliberately, usually by
treating them as `FALSE`, and tests MUST cover this path when missing metadata
values are plausible.

Object attributes attached through `attr()` or constructor attributes MUST be
treated as part of the long-term object contract. Attributes such as intensity
unit, derivative order, baseline state, spectra type, processing history, and
future compatibility fields MUST be preserved when valid, updated when a
function changes the object's properties, and checked when they can prevent
misuse. When attributes indicate incompatibility, functions MUST provide helpful
warnings or errors if users attempt operations that are incompatible with an
object's format, prior processing, units, or spectral type.

Examples, vignettes, and public workflows MUST demonstrate use with `OpenSpecy`
objects unless a lower-level vector, matrix, data frame, `Specs`, or helper
interface is the explicit subject of the function. Compressed `Specs` workflows
MUST explain their relationship to `OpenSpecy` conversion, matching, and
decompression boundaries.

Rationale: The object structure is the spine of package workflows. Centering it
keeps reading, processing, matching, plotting, external application
compatibility, and documentation behavior consistent for users.

### III. R Package Interface and CRAN Readiness
The package MUST remain a maintainable R package centered on `R/`,
`tests/testthat/`, `vignettes/`, `inst/`, `DESCRIPTION`, `NEWS.md`, and generated
documentation. User-facing functions and objects MUST remain stable unless a
breaking change is explicitly specified, tested, documented, and recorded in
`NEWS.md`.

New dependencies, R version requirements, authorship changes, URLs, package
metadata, and roxygen configuration changes MUST be reflected in `DESCRIPTION`.
Features MUST be compatible with the current package baseline: R >= 4.3.0,
testthat edition 3, roxygen markdown, knitr/rmarkdown vignettes, pkgdown docs,
and multi-platform R CMD check.

Bundled Shiny application changes MUST preserve CRAN readiness. App code and
assets under `inst/` MUST be kept small, portable, and installable without
network access. Large media assets, especially images, MUST be compressed,
downsampled, deduplicated, or moved out of the package with a documented
download/cache strategy before they are accepted into the release surface.

Hosted Shinylive/WebAssembly application work MUST preserve package release
quality while treating generated web artifacts and wasm package repositories as
deployment output. The source package SHOULD NOT carry generated Shinylive build
products or wasm package repository artifacts unless a feature plan explicitly
scopes them into the package and accounts for CRAN size, portability, dependency
reproducibility, and generated-file review.

Commands that generate package artifacts MUST use the tool versions configured
in `DESCRIPTION`, such as `Config/roxygen2/version`. A version mismatch MUST be
resolved before regeneration rather than accepted as incidental generated-file
churn.

Rationale: OpenSpecy is distributed as an R package and is used through CRAN,
GitHub, vignettes, examples, and downstream tools.

### IV. Tests Track Current Behavior
Every behavior change MUST include or update tests in `tests/testthat/` unless
the plan documents why automated testing is impossible. Tests MUST cover the
public function contract, important edge cases, error handling, and
representative spectral data paths. Bug fixes MUST add a test that fails without
the fix. Changes that touch examples, data readers, object methods, processing,
matching, external Shiny compatibility, or object attributes MUST include tests
that exercise the affected workflow.

`tests/` MUST test current package functionality only. Previous implementations
kept for comparison MUST live in `benchmarks/`, not in `tests/`, because they
are not part of the package functions or CRAN submission surface.

Long-running tests MUST be opt-in locally or run through GitHub Actions
automation. They MUST NOT make routine local `devtools::test()` runs
substantially slower unless explicitly requested for the current task. Long
tests that depend on network resources, large libraries, or heavy computation
MUST use clear testthat skips or CI-only guards.

Network-dependent tests MUST guard the actual host and resource used by the
download, including redirects when relevant. An offline environment MUST cause
a clear skip, not a routine test or package-check failure.

Bundled Shiny app changes MUST include tests proportional to the changed app
surface. Testable app helpers SHOULD live in package functions or sourceable app
helper files and be covered by normal `testthat` tests. Shiny module and server
logic SHOULD use headless tests such as `shiny::testServer()` when feasible.
Tests that verify installed app paths, static assets, and launchability SHOULD
load the app through `system.file()` or the same package helper users call, so
missing `inst/` files are caught before release. User-visible interaction work
MUST exercise the affected transitions among no-upload, uploaded/processed,
identification-enabled, batch/map, and optional quantification states. Changes
to downloads MUST create and inspect genuine files; changes to reactivity MUST
prove muted child settings remain inert; and layout/theme changes MUST include
visual inspection at representative desktop and mobile sizes. Browser,
snapshot, or long-running end-to-end app tests MUST be manual, optional, or
CI-guarded and MUST skip clearly when optional test backends or network
resources are missing. Browser evidence MUST capture severe console/server
errors and inspect screenshots rather than relying only on DOM assertions.

Hosted Shinylive/WebAssembly changes MUST verify the generated app and the
CRAN-like wasm package repository together. Verification SHOULD check that the
package repository index is produced, the repository contains the intended
OpenSpecy package plus the hosted app's required non-base runtime dependency
closure, the hosted app points to the intended pinned package version or commit,
required small reference libraries are available to the app, and browser smoke
tests cover startup plus at least one library-matching path. These checks MAY
run in GitHub Actions or guarded manual smoke tests when local WebAssembly
tooling is impractical.

The expected verification command for local feature work is `devtools::test()`.
Release-sensitive work MUST also pass `devtools::check()` or equivalent R CMD
check coverage before release.

Rationale: The package already has broad testthat coverage, and tests are the
main protection against silent spectral-processing errors.

### V. Documentation Is Part of the Change
Every user-visible change MUST update the documentation surface it affects.
Roxygen comments in `R/*.R` MUST be updated with the code they describe.
Vignettes in `vignettes/` MUST be updated when workflows, examples, recommended
parameters, external application compatibility, or scientific interpretation
change. `README.md` and pkgdown-oriented content MUST stay consistent with the
package's current installation, getting-started, citation, and workflow
guidance. `NEWS.md` MUST record user-visible features, fixes, breaking changes,
dependency changes, and documentation-only updates that matter to users.

`README.md` SHOULD remain directly readable on GitHub and MUST NOT carry the
hosted app iframe or its interactive controls unless a feature plan explicitly
reopens that presentation decision. The dependency-free public landing/app
shell belongs in `site/`; pkgdown SHOULD use README-driven conventional package
content under `/pkgdown/` instead of duplicating the marketing page. Package
prose duplicated across README, pkgdown, and landing sources MUST stay aligned.

Bundled application controls that expose non-obvious scientific or processing
choices MUST provide adjacent or readily discoverable help that names every
adjustable input and explains its purpose, units or scale, how modes and
higher/lower values change the analysis, and any material rejection, no-op, or
interpretation consequence. A generic restatement of the control title is not
substantive guidance.

Examples and workflow documentation MUST prefer representative `OpenSpecy`
objects and MUST show how the object structure and meaningful attributes move
through function flows when that helps users understand package behavior.

Rationale: OpenSpecy users rely on examples, vignettes, help pages, and release
notes to reproduce scientific workflows.

### VI. Benchmark-Governed Performance Work
Performance improvement is a standing priority. Any function update described as
an improvement, refactor, cleanup, vectorization, memory optimization, or speed
change that is intended to keep the same output MUST add or update a benchmark
under `benchmarks/`. The benchmark MUST keep the relevant previous
implementation in `benchmarks/`, compare it with the current package function on
representative data, verify identical or tolerance-defined equivalent output,
and flag a substantial slowdown. A change that keeps the same output MUST NOT be
accepted when the new implementation is more than approximately 10 percent
slower on representative benchmark cases unless the plan documents an explicit
scientific, correctness, or maintainability reason.

Benchmarks with subsecond timings MUST use warmup and repeated measurements or
another stable timing method. Setup, file loading, documentation, and unrelated
work SHOULD be kept outside the measured expression. Benchmark scripts MUST
signal material regressions instead of only printing timings.

Long-running or production-scale changes MUST define stage-level runtime and
memory expectations before the full run, benchmark the highest-risk kernel at
representative dimensions, and report dimensions plus elapsed time at useful
stage boundaries. If a stage materially exceeds its budget or performs
avoidable work with worse scaling than an available package path, execution
MUST stop at a safe checkpoint for a focused reproducer and benchmark before a
replacement full run. Blocking or chunking MUST be justified by measured
memory constraints; it MUST NOT repeatedly compute against data that are
ineligible for the result when a complete optimized operation fits.

Speed improvement recommendations are welcome when they preserve package scope,
avoid unnecessary dependency growth, and include benchmark evidence. Benchmarks
MUST remain outside formal package tests and CRAN obligations; they are
development evidence for comparing old and current implementations.

Rationale: OpenSpecy often works with large spectral datasets. Faster analysis
matters, but speed work must preserve identical scientific output.

### VII. Generated Artifacts Stay Generated
`NAMESPACE`, `man/*.Rd`, and other roxygen-generated package artifacts MUST NOT
be edited directly. Update the source roxygen comments, package metadata, and
`DESCRIPTION`, then regenerate generated documentation with
`devtools::document()`. Generated pkgdown output in `docs/` MUST be produced by
the appropriate pkgdown build process rather than manual HTML edits.

Generated files may be inspected and committed when appropriate, but direct hand
edits are prohibited because they disconnect package behavior from source
documentation.

Authorship, contributor roles, references, aliases, and exports MUST NOT change
as incidental generator output. After regeneration, their diffs MUST be
reviewed. Unexpected changes MUST be corrected in `DESCRIPTION`, roxygen source,
or the configured toolchain and regenerated; generated files MUST NOT be
restored or patched as a substitute for fixing the source.

Rationale: Hand-editing generated files makes documentation drift likely and
breaks the normal R package maintenance workflow.

### VIII. Public API Restraint and Composability
Public functions MUST expose arguments only for required inputs, demonstrated
common policy choices, or stable advanced options owned by an underlying
function. Derived state SHOULD be inferred, and speculative switches MUST NOT be
added without a current workflow that needs them. Input presence SHOULD trigger
optional operations when that is unambiguous, rather than pairing the input with
a second boolean flag.

Standard workflows SHOULD have concise defaults that reproduce the maintainer's
normal package use. Advanced operations SHOULD remain independently composable
with base `|>` unless they are integral to the standard workflow. Helpers used by
one caller SHOULD remain internal until they have a stable, reusable contract;
broadly reusable helpers SHOULD be exported, documented, and tested directly.
Public interfaces MUST prefer `OpenSpecy` objects and domain-general terminology
over table-only pathways or one dataset's taxonomy.

Rationale: Small, evidence-based APIs reduce maintenance burden, documentation
churn, and repeated breaking redesign while preserving advanced composition.

### IX. Proportional Evidence and Efficient Execution
Work MUST be organized around the current change tranche rather than all
historical scope in a long-lived plan. Before editing, the tranche MUST be
classified by its highest affected surface: presentation only, bundled-app
behavior, package or scientific behavior, or hosted/release behavior. Every
changed behavior still MUST receive a direct regression or explicit manual
acceptance check, and an unexpected package, scientific, download, or hosted
runtime effect MUST escalate the class rather than be treated as a minor UI
detail.

Verification MUST be dependency-aware and evidence-reusing. Iteration MUST
begin with the smallest parse, unit, benchmark, or browser check that directly
covers the change. A passing result remains valid while its covered source,
dependencies, inputs, and contract remain unchanged. Full affected browser
workflows, full package tests, documentation generation, and package checks
SHOULD run no more than once for a coherent final candidate and only when their
trigger is present. Broad gates MUST NOT be used as diagnosis loops: after the
same broad stage fails twice, work MUST isolate a smaller reproducer and report
the scope or harness problem before another broad attempt.

Accuracy-critical context MUST be loaded, but context unrelated to the current
tranche SHOULD NOT be repeatedly loaded. Agents SHOULD locate symbols and
consumers before reading bounded source regions, inspect changed diff hunks
before whole diffs, select only the skills required by the affected surface,
and use parallel workers only for nonoverlapping investigations. Command output
SHOULD report decision-relevant summaries and failure excerpts; complete logs
MUST remain available in a temporary or ignored evidence location whenever
console output is filtered.

Before any completion handoff, every plan checkbox MUST be reconciled with
current evidence: completed work is checked, while incomplete or deferred work
remains unchecked with its blocker, owner, and required gate stated. A task
MUST NOT be described as complete while a user-requested long-running process
is still active unless the user explicitly accepts that partial handoff.
For output-determining policy choices, the handoff MUST state the effective
setting, threshold and comparison operator where relevant, and enabled/disabled
status directly; it MUST NOT require the maintainer to infer policy from a log,
artifact filename, empty output, or implementation default.
Agents MUST inspect processes they launched, repository status, and working
directories before handoff; stop or record owned processes and remove completed
scratch scripts, logs, and generated diagnostics. Temporary work MUST use an
OS temporary directory or a task-specific ignored evidence directory rather
than the repository root. Any intentionally retained temporary artifact MUST
be named in the handoff with its purpose and cleanup condition.

Plans SHOULD target at most 1,500 words as well as 100 nonblank lines. A plan
whose implementation is complete except for maintainer, CI, or post-push work
SHOULD be closed to new unrelated refinements; the next tranche SHOULD use a
new concise plan or an explicitly bounded delta so old release gates do not
silently become requirements for every minor follow-up.

Every plan MUST classify its hosted Shinylive/WebAssembly impact, including an
explicit `N/A` when no source consumed by the hosted build changes. Changes to
shared hosted inputs MUST schedule the fast hosted-source gate; matching-artifact
and full rebuild gates MUST be selected only when their inputs or contracts are
invalidated, as defined by the Hosted Shinylive/WebAssembly Application Boundary.

Rationale: Direct evidence protects scientific correctness. Dependency-aware
staging, targeted context, and bounded diagnostics preserve that evidence while
reducing feedback time, repeated computation, and token consumption.

### X. Data Analysis Pipeline Fidelity
`.specify/memory/pipeline-diagram.html` MUST be treated as the canonical map of
the bundled Shiny app's data analysis pipeline: every stage from file upload
through processing, particle partitioning, identification, quantification, and
every rendered plot, table, and download, plus every point where data shape or
a user setting sends processing down a materially different function path. The
diagram MUST stay synchronized with `inst/shiny/server.R`, `inst/shiny/global.R`,
and the `R/` functions each stage wraps. It MUST visually distinguish
user-triggered recomputation (the Run button and any dedicated recompute
control, e.g. a histogram preview's own refresh action) from passive settings
and from reactives that are live but not yet visible until such a trigger
commits them, and it MUST make each terminal output's true upstream dependency
legible without requiring a reader to already know the source.

The pipeline it documents MUST NOT be deviated from incidentally. Any change
that adds, removes, reorders, or reroutes a pipeline stage, branch condition, or
the function(s) a stage calls MUST be an explicit part of a feature plan. That
plan MUST name the specific diagram box(es) or decision(s) it changes and MUST
update `pipeline-diagram.html` in the same change, including revised hover
detail wherever a box's short label no longer captures the nuance needed to
interpret the path.

Rationale: The app's analysis pipeline spans thousands of lines across
`server.R`/`global.R` and dozens of `R/` functions, with several branch points
that materially change scientific output (collapse strategy, identification,
quantification, and signal/noise or correlation thresholds). A single diagram
that stays accurate is cheaper to keep correct than re-deriving the pipeline
from source on every review, and it protects the Bundled Shiny Application
Boundary's "one canonical reactive" rule from silent pipeline drift.

## R Package Standards

The repository is governed as the OpenSpecy R package. Plans and pull requests
MUST identify the affected package surfaces:

- R source files in `R/`
- testthat tests in `tests/testthat/`
- benchmark comparisons in `benchmarks/`
- reference-library and other reproducible maintenance workflows in `workflows/`
- vignettes and supporting assets in `vignettes/`
- package metadata in `DESCRIPTION`
- release notes in `NEWS.md`
- generated roxygen outputs from `devtools::document()`
- optional pkgdown output from the package website build process
- GitHub Actions workflows and deployment metadata under `.github/workflows/`
- bundled data and examples in `inst/` and package data files
- bundled Shiny application code and optimized assets under `inst/` when
  affected
- generated Shinylive application, wasm CRAN-like repository, and pinned hosted
  app dependency deployment outputs when their source workflows are affected

Concise feature plans and pull requests MUST call out whether each surface is
changed, unchanged, or intentionally not applicable. A change that alters public
behavior without tests, roxygen documentation, and NEWS consideration is
non-compliant. A same-output function improvement without benchmark
consideration is non-compliant.

## Reference Library and External Workflow Verification

General-purpose default reference identification MUST use one versioned
preprocessing and matching configuration for both FTIR and Raman and for both
full and medoid libraries. The default MUST accept an upload without a technique
label or a user-selected library or recipe. Any automatic eligibility or
technique inference MUST use the same rule for both library sizes without
switching preprocessing or matching settings. Dataset-local corrections to
verified physical units precede this shared search configuration. Acceptance
MUST hide query technique until scoring is complete, offer both techniques as
candidates, and measure material accuracy and abstention separately by
technique and artifact. Modality-specific experiments remain development
comparators.

The official reference-library workflow and other long-running external-data
workflows SHOULD be straight-line, version-controlled scripts that use package
functions and small curated data files. Large source data and generated library
artifacts SHOULD remain external to the package unless a feature plan explicitly
scopes them into `inst/`, package data, or release artifacts.

Raw reference-library downloads, dataset-specific cleaners, diagnostics, and
cleaned objects MUST remain in ignored `rawrefdata/`. Intake MUST use a local
manifest and one independent dataset folder plus one root cleaner per dataset;
the only admitted output path is
`<dataset>/Processed/CleanedOS_raw.rds`. The version-controlled workflow MUST
select exact admitted manifest entries rather than recursively executing or
ingesting arbitrary legacy files. A directory known to be receiving an active
transfer MUST remain a no-create/no-modify/no-rename/no-delete boundary until
the maintainer releases it; unrelated intake work MAY continue elsewhere.

Before `CleanedOS_raw.rds` is promoted, every spectrum MUST have a
source-verified lowercase `ftir` or `raman` type and faithful intensity units;
transmittance MUST remain labeled `transmittance` with transmission mode rather
than being relabeled absorbance. The candidate MUST pass `check_OpenSpecy()`
without warnings, preserve aligned IDs/axis/metadata/attributes and release
provenance, produce a deterministic full-range diagnostic plot that receives
explicit human approval, and pass the same checks after temporary serialization
and re-read. Source-declared licensing MUST be recorded separately from a
maintainer use assumption. An unclear source grant MUST remain marked
`not_source_verified`; a noncommercial/fair-use or CC-BY-NC-like assumption MUST
NOT be represented as a publisher-issued license.

Sources too large for safe in-memory cleaning MUST be conformed, deduplicated,
and checkpointed out of core before constructing the final `OpenSpecy` object.
The QMe14S intake uses a fixed 6 cm^-1 axis and a stable cross-chunk content-hash
ledger unless a later approved plan changes that policy. Exact and regex class
references MUST be curated only from identities in a saved, validated cleaned
object: exact mappings precede narrow regex fallbacks, terminal numeric file
extensions are normalized, and duplicate keys or regex clashes block admission.

Changes that can affect official library identifiers, wavenumber axes, metadata
joins, filtering, range restriction, reduction, model libraries, or artifact
shape MUST include compatibility evidence against the current or legacy library
artifact when one is available. The evidence SHOULD report spectrum counts,
shared and missing identifiers, wavenumber-axis compatibility, metadata column
count/name deltas, important warnings, and at least one representative
`OpenSpecy` operation such as `c_spec()` or matching across old and new
artifacts.

Before an official rebuild or artifact comparison begins, its build contract
MUST record the exact source inventory and fingerprints, output target,
per-artifact pruning and reassignment policies, model method and hierarchy,
selection policy, random seed and holdout where used, checkpoint signature and
reuse policy, and the legacy artifact used for comparison. Cross-class
correlation policy MUST state whether it is enabled, its numeric threshold, and
whether the comparison is strict or inclusive. Every output-determining field
MUST participate in the build or evidence signature and remain machine-readable
in the saved release evidence.

Source-local near-duplicate policy MUST separately state whether it is enabled,
its cohort keys, correlation threshold and operator, stable-survivor rule, and
position relative to exact content hashes. It MUST NOT pool distinct source
identities or molecules merely because they share a broad canonical class.
Production-scale correlation work MUST inventory cohort cardinalities first and
use bounded query/candidate blocks unless a recorded preflight proves a dense
allocation is both smaller and within the declared memory budget. The official
driver MUST make its allocation mode explicit; telemetry MUST report the
largest comparison block and the square allocation avoided or intentionally
accepted. Chunking that only changes memory use MUST preserve deterministic
decisions and exact threshold semantics.

Production source hashing MUST also bound every column-scaled intermediate,
including missing-value/envelope discovery and current plus legacy identifier
transforms; labeling only the final transform as chunked is insufficient. The
official contract MUST freeze the maximum source-hash block, and assessments
MUST report source dimensions, block count, and largest block. A same-output
hash-memory refactor MUST prove identical current and legacy identifiers across
complete axes, staggered leading/trailing gaps, internal missing values, and a
no-common-range fallback, then benchmark a representative large source before
a fresh production target is launched.

When explicit file-backed sources cannot all remain live within the frozen
memory budget, the production merge MUST use path-backed two-pass staging. The
first pass MUST validate and hash one source, apply frozen source-local exact
and near-duplicate policy before global allocation, persist every removal to
quarantine immediately, write only retained normalized metadata and bounded
spectral blocks, then release its matrix. The second pass MUST verify that each
source file is unchanged and merge only the staged blocks; it MUST NOT reread a
whole large source. A dense final target MAY be allocated only when its modeled
allocation plus the measured baseline remains within the frozen budget.
Otherwise each bounded, target-axis-complete block MUST be written directly to
a temporary file-backed target and read blockwise by recipe staging, without
ever materializing the complete merged matrix in R. Known global
exclusions and cross-source exact hashes MUST likewise be captured and removed
from the staged descriptors before target allocation. The contract MUST freeze
separate source-hash and merge-block maxima; assessments MUST report per-source
input/removal/retained counts, chunks, largest blocks, target-axis size,
storage mode, modeled dense bytes, and staged bytes.

At production scale, global exclusions and cross-source exact-hash decisions
MUST be planned from staged IDs or streamed key columns before the metadata
union is allocated. Removed spectra MUST be captured from their source-local
metadata and spectral shards, and the union MUST bind retained rows only. A
nearly all-retained filter MUST NOT create a second complete metadata table;
globally blank columns MUST be removed by reference on an exclusively owned
table. Assessments MUST record pre-bind and retained row counts plus the
pre-bind/copy-free modes, and the old post-bind path MUST remain in a repeated
same-output allocation benchmark.

Fields already designated for final removal and globally empty fields SHOULD
be dropped before the metadata union is allocated. Repeated character fields
MAY use a lossless factor-like staging representation when protected identity,
source, material, and spectral-type keys stay character. Such compaction MUST
record columns and bytes saved, MUST be reversed before public in-memory or
released `OpenSpecy` metadata is returned, and MUST NOT change column order,
values, missingness, or classes in the public contract. The staged path MUST
prove identical source order, identifiers, wavenumbers, spectra, public
metadata, unit conversion, and relevant attributes against the retained-record
path on same- and variable-axis fixtures, and keep the frozen retained
implementation in a repeated benchmark. These are storage transformations, not
scientific transformations.

The staged merger MUST release the original path/source-list reference before
allocating or opening the exact-filter replacement target. A temporary
file-backed merged core MUST preserve unique column names, `NA` range envelopes,
metadata alignment, and ordinary `OpenSpecy` values exactly when materialized;
it MUST be deleted after all recipe artifacts are durably closed or after an
error. When repeated bounded blocks can
leave reclaimed vectors in the R heap long enough to cross the frozen system
budget, the official contract MUST set an explicit garbage-collection cadence;
the merger MUST collect at that bounded interval and at each source boundary,
and telemetry MUST record it. A transient observed threshold crossing counts as
a threshold crossing even when the next collection recovers memory: stop the
candidate before promotion, verify the bounded-lifetime replacement, refreeze,
and restart in a new output target.

Once the retained spectral target is available in memory or file-backed,
metadata enrichment MUST be
treated as a production-scale memory boundary rather than a lightweight
epilogue. The official path MUST NOT copy the complete metadata table for each
lookup, hierarchy update, retention count, or recipe serialization. Exact
lookups MUST update only their output columns in bounded row blocks; hierarchy
updates and retention summaries MUST operate by reference or on the minimum
projected columns; and recipe serialization MUST temporarily swap only the
recipe-specific metadata column before restoring it. Public helpers MAY retain
copy-on-call semantics, but production telemetry MUST distinguish that path and
record rows, chunks, the largest block, and whether a full metadata copy was
made. The contract MUST freeze the maximum metadata-join block, and a restart
after an enrichment-stage memory stop MUST prove identical values plus a lower
representative allocation before launch.

Diagnostic evidence for production-scale metadata keys MUST also be cardinality
bounded. Exact aggregate row counts MUST be retained, along with a frozen limit
on representative distinct values and an explicit count of rows collapsed
beyond that limit; a diagnostic MUST NOT materialize one row per unmatched or
missing high-cardinality value unless a measured preflight proves that exact
detail fits the declared budget. When lookup columns collide with existing
metadata, the production path SHOULD coalesce them during the bounded join pass
rather than allocating suffixed full columns and copying them afterward.
Telemetry MUST state the report limit, represented values, collapsed rows, and
whether collisions were coalesced in pass. Public diagnostic helpers MAY keep
their complete-detail behavior when that remains their documented contract.

When a merged object, simultaneous recipe set, or quarantine payload would
exceed the frozen memory budget, production completion MUST keep raw,
derivative, and no-baseline spectra file-backed and process one recipe plus one
bounded block at a time through quality gates and type partitioning. The
contract MUST freeze the large-build trigger and block size. Medoid selection
MUST group by canonical source plus reviewed class and materialize no more than
one group at a time; final user-facing recipe RDS artifacts MUST be promoted one
at a time and retain ordinary `OpenSpecy` objects. The file-backed path MUST
prove the same small-fixture output and record its block/count/disk telemetry.
It MUST NOT silently substitute broad-class correlation pruning for the frozen
identity-local deduplication policy; global `prune_lib()` enablement or
disablement is an explicit scientific setting.

Official assessments MUST reconcile every input spectrum through named
dispositions that are mutually exclusive within each declared balance boundary,
including retained, reassigned, and removed. Reassignment MUST preserve its
source identity and reason; it is not a removal. Every successfully ingested
spectrum that is later removed--whether by cleanup, range, duplicate, quality,
threshold, cross-class conflict/closure, whole-source, or downstream policy--
MUST be preserved in the quarantine artifact with its stable identifier,
source, removal stage, rule, and human-readable reason. Threshold or similarity
removals MUST also retain the relevant cutoff, operator, comparison identity,
and observed value when available. A source record that cannot be ingested as a
valid spectrum MUST still be recorded as a source failure with its reason, but
it is not falsely represented as a quarantined spectrum.

Quarantine is the complete removal archive, not only cross-class conflict
evidence. Counts in its reason ledger MUST equal the number of quarantined
spectra at each declared balance boundary, without double-counting a spectrum
removed once. An empty quarantine is valid only when no successfully ingested
spectrum was removed. The handoff MUST summarize removals by stage and reason
and reconcile retained plus removed spectra to the corresponding stage input.
When one quarantine object would exceed the memory budget, each removal block
MUST be serialized as a valid `OpenSpecy` shard. A lightweight quarantine index
MUST record every shard's path, count, size, and strong hash; validation and
release promotion MUST prove that shard counts equal the unique removal ledger
and that every promoted hash is unchanged. Sharding changes storage only and
MUST NOT weaken spectrum values or removal provenance.

App-facing reference metadata MUST use a tracked dataset-keyed dictionary for
canonical fields that are constant within a source dataset. Every released
spectrum MUST have a nonblank, interpretable `library_name`; acronym-only or
unexpanded internal slugs are not sufficient display labels. Observed versus
computed provenance MUST be exposed through a controlled field whose public
values are exactly `Observed` or `Computed`, while retaining any more detailed
source-origin field. Dictionary coverage, key uniqueness, allowed values, and
agreement with the admitted intake manifest MUST be validated before release.

Verified material identities MUST keep their reviewed class regardless of class
size. A correlation pruning floor limits removals and MUST NOT serve as a reason
to rename or discard a reviewed class. Exact source-identity decisions MUST be
applied to dataset-local recipes before the final join. Preserve a populated
material name when its reviewed class already agrees with the source decision.
When repairing a stale class or missing material name, use the exact identity
lookup's material if its hierarchy agrees with the reviewed class. Medoid and
model candidates MUST keep reviewed classes searchable at low support. If a
fitted method cannot estimate a class, keep it available through reference
matching and report the validation coverage separately.

A small correction that changes only reference metadata MAY be delivered as an
immutable post-join child release without rerunning spectral cleaning or recipe
processing. Such a patch MUST freeze and sign the parent pointer, index and
artifact hashes, admitted manifest, tracked dictionary, consumed code, ordered
rules, output target, and resource blocks. It MUST write new artifacts
atomically rather than edit the parent in place; process one artifact at a time
within declared memory/disk limits; preserve row order; and prove exact equality
of wavenumbers, spectral values, identifiers, object attributes, and every
non-target metadata field before promotion. All typed artifacts and aggregate
recipe bundles MUST pass warning-free serialization rechecks, strong hashes,
and a balance audit. Metadata patches MUST NOT filter, reorder, reclassify,
reassign, prune, or create medoid/model artifacts.

Every rule introduced through a post-join metadata patch MUST also be applied
at the dataset-local artifact boundary before the next full build writes its
dataset manifest. The regular final join MUST validate these canonical fields
but MUST NOT synthesize or repair them. Post-join cleanup remains a migration
path for already released parents and later small metadata corrections, not a
permanent substitute for correct dataset-local outputs; a rule already native
in all source artifacts MUST be removed from the release-specific migration.

At production launch, the source files, lookup data, package code, and settings
consumed by the run MUST be treated as frozen. Parallel work MAY continue only
on surfaces excluded from that run contract. Promotion or comparison MUST
verify the launched hashes; a changed consumed input invalidates the candidate
unless the exact launched source snapshot remains recorded and reproducible.

Long-running external workflows SHOULD be verified in stages before a full
rerun: first a small representative or subset probe, then isolated expensive
stages with logs and temporary outputs, and only then the full workflow. Full
local rebuilds SHOULD write to a temporary output directory first unless the
user explicitly authorizes publishing or replacing generated artifacts.
Successful intermediate artifacts MAY be reused for diagnosis and comparison,
but each expensive stage MUST expose dimensions, elapsed time, and checkpoint
state sufficient to distinguish progress from a hang. Temporary diagnostics
and generated outputs MUST be cleaned up or clearly reported before handoff.

Active supervised reference libraries, training cohorts, classifier outputs and
holdouts (including diagnostic and confirmation cohorts) MUST use named material
classes. Apply reviewed source-specific corrections before screening. A catch-all
such as other, other plastic or other material, or a truth rubric accepting any
such alternative, requires independent evidence for a specific assignment. Route
unresolved rows to an addressable exclusion ledger before fitting, nomination,
or scoring. Preserve rare named classes and original source records. Verify the
vocabulary of every fitted head and fallback and compare candidates on identical
eligible cases. A no-call on an eligible case counts as a miss.

Frozen positive-control or external holdout validation MUST pin input, truth,
artifact, and output-determining setting hashes before the full run. It MUST use
a representative probe and restartable per-unit checkpoints. Once holdout
evaluation starts, its outcomes MUST NOT be used to tune the same candidate. If
implementation, artifact content, eligibility, truth, or an output-determining
setting changes, downstream evidence is invalid and the workflow MUST return
through its declared compatibility and probe gates before rerunning the full
comparison. Reports MUST include exclusions, warnings, runtime/memory bounds,
paired metrics with uncertainty when a paired comparator exists, and
decision-relevant class or particle confusion rather than macro accuracy alone.

## Bundled Shiny Application Boundary

The Shiny application SHOULD be managed in this package repository under
`inst/` once ported from `https://github.com/wincowgerDEV/OpenSpecy-shiny`.
During the transition, that repository is the source to import from; after the
port, the package copy is the canonical application surface unless a feature
plan explicitly states otherwise.

Shiny application code MUST live under `inst/` and MUST remain separable from
core package functions. Package correctness, scientific integrity,
maintainability, and CRAN readiness MUST take precedence over app convenience.
App code MAY call exported or internal package functions as appropriate, but it
MUST NOT require weakening `OpenSpecy` object contracts, generated-file policy,
testing expectations, or public API restraint.

For one app analysis state, the visible spectrum, summaries, identification,
quantification, metadata, and downloads MUST derive from the same final
processed spectral reactive object unless a deliberately different source is
named in the interface and plan. That object is normally `OpenSpecy`; an
explicitly planned compact-map workflow MAY keep canonical full-map state as
`Specs` when every consumer uses representation-aware accessors and any
`OpenSpecy` conversion is bounded to the selected spectrum or collapsed units.
This reactive chain is documented in
`.specify/memory/pipeline-diagram.html` per Principle X; keep the diagram
synchronized when it changes. Hidden duplicate preprocessing pipelines are
non-compliant because they make visible and exported results irreproducible.
Collision-prone UI functions MUST be namespace-qualified, and dynamically
rendered inputs MUST be handled safely while absent.

Owner controls MUST gate their dependent inputs before server code reads them.
Changing a disabled, hidden, or otherwise muted child setting MUST NOT
invalidate analysis, start network or reference-library work, or display the
analysis overlay. Long-running feedback MUST come from explicit analysis phases
in one accessible central display with actual elapsed time and staged progress;
brief reactive flushes and configuration-only changes MUST remain quiet.

Each user-facing action that commits analysis, preview, or download state MUST
have one explicit owner for its visibility, label, enabled state, dirty/current
status, running status, and error/retry behavior. The contract MUST distinguish
no-input, dirty, running, current, and failed states using committed input/run
revisions or an equivalent single state model. R observers, CSS, and browser
bridges MUST NOT independently compete to decide the same state; hosted bridges
may acknowledge mounting or decorate the authoritative app state. Tests MUST
exercise the affected transitions from input arrival through success, a new
invalidating change, and failure/retry when applicable.

Contextual downloads MUST preserve the native Shiny download binding, expose a
clear current label, validate nonempty server output, and be browser-tested with
representative file content when changed. Download configuration, plotting,
tables, sidebars, dialogs, and dynamic controls MUST participate in the same
theme and reactive state model as the main interface rather than being treated
as detached features.

Shiny app updates MUST include an asset audit before release-facing checks:
remove orphaned files, duplicate assets, raw source images, obsolete generated
outputs, and unused dependencies; compress or downsample images; and report
source-package and installed-package size impact when app assets change. Large
optional assets SHOULD be generated, cached, downloaded with offline guards, or
kept outside the package rather than bundled.

Routine package tests MUST NOT launch a long-running interactive app. App
changes SHOULD include focused noninteractive tests for package-side helpers,
server/module logic, installed paths, and required static assets, plus a manual
or CI-guarded Shiny smoke test that verifies the bundled app starts, loads
required assets, and does not rely on files outside the installed package.

## Hosted Shinylive/WebAssembly Application Boundary

The public Pages artifact MUST expose three sibling surfaces: a dependency-free
HTML/CSS/JavaScript landing page at `/`, the generated standalone app at
`/app/`, and conventional README-driven pkgdown documentation at `/pkgdown/`.
The root landing page MAY embed `/app/` and SHOULD carry project, tutorial,
publication, contact, funder, accessibility, and search-discovery content;
pkgdown MUST remain usable independently and MUST NOT duplicate the marketing
shell. GitHub's README remains a normal iframe-free document that links to both
surfaces. The bundled Shiny app under `inst/` is the canonical source for the
local and hosted app experience. The
`Moore-Institute-4-Plastic-Pollution-Res/openspecy` repository is the active
hosting bridge for `openanalysis.org/openspecy/`; deployment workflows MUST
remain fork-portable and SHOULD consume this package repository's canonical
source or generated artifact without maintaining a divergent app implementation.

The Shinylive application MUST be generated from package app source by GitHub
Actions or an equivalent reproducible command. Root landing source belongs in
`site/`; generated pkgdown, Shinylive site files, WebAssembly repository
contents, and assembled Pages output MUST NOT be hand-edited. Changes belong in
landing/package/`inst/` source, library staging code, workflow configuration,
or pinned deployment metadata.

The `.github/workflows/deploy-cran-repo.yml` workflow named "Build and deploy
wasm R package repository" is required infrastructure for the hosted app. It
MUST build a CRAN-like wasm repository from the checked-out package source and
the hosted app's complete non-base R runtime dependency closure, including
direct app dependencies and transitive dependencies not supplied by the
WebAssembly runtime. The repository MUST record package names, versions, and
available build identifiers through `PACKAGES`, lock metadata, manifest files,
or equivalent generated metadata so the app bundle remains a permanent artifact
that resolves to the same functionality at that time. The workflow MUST remain
green before a hosted Shinylive release is treated as ready. If this workflow
fails, fixing it is part of the hosted-app work rather than optional cleanup.

The Shinylive app MUST point to a hardcoded/pinned wasm package repository and
package version, commit, or equivalent immutable build identifier for the app
release. The pin SHOULD be refreshed from the most recently pushed package
source when the app is intentionally rebuilt, but it MUST NOT float to future
package or dependency versions automatically. The hosted app MUST NOT resolve
required app packages from floating external repositories at runtime. A package
or dependency update that affects the app requires an explicit Shinylive rebuild
or a documented decision to leave the hosted app on its previous pin.

Library spectra for the Shinylive app SHOULD be staged by GitHub Actions using
package functions such as `get_lib()` where feasible, with host guards,
reproducible cache paths, and size reporting. The WebAssembly app MAY use only
the smaller medoid and model libraries; the local bundled Shiny app MAY expose
full libraries as well. This small-library restriction SHOULD be the only major
functional difference between local and WebAssembly apps unless a plan documents
the reason, user impact, tests, and documentation update.

An expanded app view that is expected to survive file pickers, uploads, and
downloads MUST use page-owned viewport state rather than the browser Fullscreen
API, which browsers may dismiss for native UI. Browser verification MUST cover
entry, `Escape`, a file chooser, upload, download, and exit through the app's
explicit control. Global Shiny busy feedback SHOULD appear only for sustained
work; brief reactive flushes after results render MUST NOT flash a blocking
overlay. Shared local/hosted UI code MUST be tested as shared behavior.

Hosted app work MUST include verification proportional to the change: action
syntax and permissions, wasm package repository index and package availability,
dependency-closure availability, library artifact availability, pinned package
and dependency metadata, generated app startup, static asset loading, and a
browser or CI-guarded smoke path that exercises library matching. Size impact
and generated output location MUST be reported before handoff.

Hosted verification MUST use three dependency-aware tiers. First, changes to
source consumed by the hosted build--including `R/`, `DESCRIPTION`, `inst/shiny/`,
`site/`, README/pkgdown inputs, `tools/wasm/`, or deployment workflows--MUST run
the maintained fast hosted-source gate, which checks hosted contract tests and
JavaScript, R, and PowerShell syntax without Docker, downloads, a wasm artifact,
or a browser runtime. Second, changes to hosted routes, export/runtime behavior,
interactions, pins, libraries, or workflow assembly SHOULD run the
action-equivalent preflight with an exact matching action-built artifact when
one is available. Third, a clean-commit wasm rebuild rehearsal MUST run before a
release-facing push when package dependencies, the wasm package image or closure,
the build driver, pins, or equivalent high-risk build inputs change. Minor
shared-app changes MAY leave the third tier to GitHub Actions when their plan
records the deferral and the bundled-app, fast hosted-source, and directly
affected browser gates are green.

Hosted browser smoke fixtures MUST explicitly set every user-control value on
which their expected output depends. A smoke test MAY assert an application
default only when that default is itself the behavior under test; incidental
defaults MUST NOT serve as hidden fixture setup.

When a matching action-built wasm artifact is available, local handoff SHOULD
run `tools/wasm/test-shinylive-action.ps1` with that artifact's exact package
commit. The preflight MUST assemble `/`, `/app/`, and `/pkgdown/`, bundle the
pinned library image, run repository/export checks, and exercise startup,
upload, identification, download, console diagnostics, and desktop/mobile
screenshots. `_wasm/` outputs MUST remain ignored and MUST NOT be mistaken for
source changes.

## Development Workflow and Quality Gates

Feature work SHOULD start from one concise Spec Kit `plan.md` that combines the
former specification, planning, and task-review content. The plan MUST be short
enough for a maintainer to review in about five minutes, with a hard target of
no more than 100 nonblank lines and a soft target of 1,500 words. It MUST state
the current tranche and highest change class, user impact, affected
functions and objects, test expectations, documentation updates, benchmark
impact, generated artifact strategy, and a short implementation checklist.
Every plan MUST also state whether shared hosted inputs change and name the
triggered hosted verification tier, even when hosted work is not the highest
change class.

Separate `spec.md`, `tasks.md`, research, data-model, contract, quickstart, or
checklist files MUST NOT be required by default. They MAY be created only when
the user explicitly asks for a deeper artifact or when the plan documents why a
separate artifact is necessary for high-risk work. Detail that does not affect
review or implementation SHOULD live in code, tests, roxygen, vignettes, or
benchmarks instead of duplicated planning documents.

Before implementation is complete:

- Focused tests MUST pass before broader verification begins.
- The current tranche MUST declare the smallest gates that cover its changed
  dependency graph. A passed expensive gate SHOULD be reused until a covered
  file, dependency, input, or contract changes.
- Changes to shared hosted inputs MUST pass the fast hosted-source gate before
  handoff. Matching-artifact and clean-rebuild tiers MUST be added only when
  their hosted runtime, assembly, dependency, pin, or release triggers apply.
- Presentation-only app changes require affected source parsing, focused app
  assertions, and inspection of the changed state; app behavior changes add a
  targeted browser journey and genuine files when downloads change. Package or
  scientific changes add focused invariant tests, relevant benchmarks, and the
  full package suite. Hosted/release changes add their action-equivalent or
  release gates when matching inputs exist.
- Relevant benchmarks MUST run before full tests for same-output changes.
- `devtools::document()` MUST be run after roxygen, export, S3/S4 method, or
  package metadata changes that affect help pages or `NAMESPACE`, but only
  after configured generator versions are confirmed.
- Generated documentation diffs MUST be inspected immediately after
  regeneration, with attribution and export changes treated as blocking.
- `devtools::test()` MUST then pass for relevant local tests.
- `devtools::check()` or the GitHub Actions R CMD check matrix MUST pass before
  release or CRAN-facing work is considered ready.
- Routine bundled-app iteration MUST NOT repeat R CMD check. Run it only when
  the maintainer explicitly requests a full/package check or the active plan is
  release/CRAN-facing; record intentional deferral in the handoff.
- Vignettes MUST build or be validated when their examples or dependencies
  change.
- `NEWS.md` MUST include the change whenever users, downstream packages, or
  maintainers need to know about it.
- Benchmarks in `benchmarks/` MUST be added or updated for same-output function
  improvements and reviewed for output equivalence plus runtime regression.
- OpenSpecy object invariants and attributes MUST be checked when a change
  touches object creation, coercion, processing, matching, plotting, metadata,
  or examples.
- Long-running tests MUST be manual or GitHub Actions guarded, not a surprise
  cost in routine local test runs.
- Full browser workflows, full package tests, documentation generation, and
  package checks SHOULD each run once on the final candidate when triggered.
  After two failures in the same broad stage, isolate a focused reproducer
  before rerunning that stage.
- Official reference-library or other long-running external workflow changes
  MUST use staged subset/temp-output verification and report compatibility
  counts against available legacy artifacts before being treated as complete.
- Official reference-library rebuilds MUST use the
  `openspecy-rebuild-reference-library` workflow, persist the explicit build
  contract, preserve every removed spectrum plus its removal reason in
  quarantine, balance spectrum dispositions, and restate effective policy in
  the handoff. Frozen positive-control work MUST preserve its predeclared hashes,
  compatibility gate, probe, checkpoint, and no-tuning boundary.
- Official metadata-only reference child releases MUST prove complete canonical
  dataset-key coverage, exact target-only metadata deltas, spectral/axis/ID/
  attribute and untouched-metadata equality, warning-free re-read, immutable
  parent hashes, and dataset-local integration of each migration rule for the
  next full build.
- Raw measured or physically simulated reference datasets MUST first use
  `openspecy-ingest-reference-datasets`; class tables remain unchanged until a
  validated `CleanedOS_raw.rds` exists, and the production rebuild remains
  deferred until the maintainer reviews and freezes admitted data and mappings.
- Production-scale stages MUST have a representative kernel benchmark, an
  expected time/memory envelope, progress at meaningful boundaries, and a safe
  checkpoint/abort decision when observed scaling materially misses the plan.
  This includes enrichment after a large target has merged: lookup, hierarchy,
  retention, diagnostic cardinality, and recipe-metadata work MUST expose
  bounded/no-copy telemetry with exact aggregate diagnostic counts.
- Bundled Shiny app changes MUST apply the
  `openspecy-develop-shiny-app` workflow: parse the canonical app sources, run
  focused noninteractive tests, verify the affected app-state matrix, create
  genuine changed downloads, inspect browser console/screenshots when relevant,
  and report the `inst/shiny` asset inventory. Perform the full orphan,
  dependency, compression, and package-size audit when assets change or the work
  is release-facing.
- Hosted Shinylive/WebAssembly changes MUST verify the wasm package repository
  workflow, package and dependency pins, dependency closure, small-library
  staging, generated app startup, asset loading, and at least one
  library-matching smoke path before release-facing handoff.
- Hosted homepage or interaction changes MUST use the action-equivalent
  preflight when a matching wasm artifact is available and MUST verify app-mode
  persistence plus absence of post-result busy-overlay flashes.

On Windows, maintained project skills or scripts SHOULD resolve real executable
paths once and reuse them. Process-scoped PowerShell execution-policy bypasses
MAY be used for repository scripts; machine-wide policy changes and Store-stub
executables MUST NOT be used as workflow shortcuts. Expensive full tests,
documentation, and checks SHOULD each run once per final candidate unless a
failure requires another run.

Implementation tools SHOULD use symbol-first searches, bounded source and diff
windows, compact test reporters, targeted browser selection, and short
finding-oriented subagent returns. Full logs and screenshots remain evidence
artifacts but SHOULD enter conversational context only when a failure or visual
decision requires them. If a routine app tranche exceeds 30 minutes or reveals
a higher change class, the next user update MUST identify the expansion and
re-baseline the remaining verification rather than silently continuing under a
"minor" label.

The final candidate review MUST reconcile the plan checklist against evidence,
inspect owned background processes and `git status`, and leave the repository
root free of task-created scratch files. Incomplete release, CI, browser, or
maintainer-owned work MUST remain explicit rather than being hidden by checked
implementation boxes or a general completion claim.

Remote synchronization is maintainer-owned by default. Automated agents MUST
NOT run `git push`, `git pull`, or `git pull --rebase` unless the user explicitly
authorizes that specific remote operation in the current request. Earlier or
standing permission MUST NOT be treated as authorization for a later operation.
Agents SHOULD leave local changes, commits, and verification results ready for
maintainer review and synchronization.

Complexity MUST be justified in the plan when a simpler R package pattern would
work. New abstractions MUST protect repeated spectral workflows, package
function clarity, `OpenSpecy` object consistency, performance, or testability.
Plans MUST avoid repeating the same requirement in multiple sections.

## Governance

This constitution supersedes ad hoc practices for Spec Kit feature work in this
repository. Concise feature plans, code review, and release preparation MUST
check for compliance with the principles above.

Amendments require a change to this file, an updated Sync Impact Report, and
alignment updates to dependent Spec Kit templates. Versioning follows semantic
versioning:

- MAJOR: Removes or redefines a core principle or governance requirement.
- MINOR: Adds a new principle, required section, or materially expands
  compliance expectations.
- PATCH: Clarifies wording without changing obligations.

Reviewers MUST block changes that directly edit locked generated files, skip
required tests without justification, omit required documentation updates,
ignore `OpenSpecy` object invariants or attributes, add Shiny application code
outside `inst/`, bundle avoidable large or orphaned Shiny assets, or omit
required benchmarks for same-output function improvements. Reviewers MUST also
block bundled-app changes that split visible and exported results across
unexplained processing pipelines, let muted controls trigger analysis, replace
native download bindings without necessity, or claim changed downloads work
without genuine file evidence. Reviewers MUST also
block hosted Shinylive/WebAssembly changes that float to unpinned package or
dependency versions, bypass the wasm package repository workflow without
justification, resolve required app packages from floating external
repositories, or silently diverge from the local app beyond the documented
small-library constraint. They MUST also block hosted homepage changes that put
interactive app markup back into GitHub's README, commit generated `_wasm/`
outputs, or claim browser readiness without the required interaction evidence.
They MUST also block plans that omit hosted-impact classification or changes to
shared hosted inputs that omit the fast hosted-source gate without a documented
exception.
They MUST also block plans that change an app analysis pipeline stage, branch,
or function without naming the affected `pipeline-diagram.html` component and
updating that diagram in the same change.
They MUST also block an official reference-library release whose quarantine
omits any successfully ingested spectrum that was later removed, lacks its
stage/rule/reason provenance, or does not balance against the removal ledger.
They MUST also block an official reference-library release that enriches a
resident production-scale target by repeatedly copying its full metadata table,
or that lacks evidence for the frozen metadata block and no-copy production
path.
They MUST also block a metadata-only reference patch that edits its parent in
place, lacks complete canonical dataset-key coverage, changes spectra/axes/IDs/
attributes or untargeted metadata, performs filtering or scientific processing,
or leaves its rules only in post-join cleanup after a subsequent full build.
They MUST also block a production rebuild that binds all staged metadata before
applying known global exclusions or cross-source hashes, subsets a nearly
all-retained full table, or copies that table merely to remove globally blank
columns when retained-row binding and by-reference removal are available.
They MUST also block a production-scale metadata diagnostic that allocates one
record per distinct unmatched value without a measured safe exception, or that
caps detail without preserving exact aggregate and collapsed-row counts.
They MUST also block a production rebuild that allocates a dense merged spectral
target after its modeled allocation plus measured baseline cannot stay below
the frozen stop threshold, or substitutes a file-backed target without exact
same/variable-axis equivalence, bounded block telemetry, and verified cleanup.
They MUST also block admission of a cleaned reference dataset that lacks the
type/unit/plot/serialization/`check_OpenSpecy()` gate, writes into an active
transfer boundary, curates classes before a validated output exists, or records
a maintainer license assumption as though it were source-declared terms.
Temporary exceptions MUST be documented in the feature plan with the reason,
risk, and follow-up task.

**Version**: 3.27.0 | **Ratified**: 2026-05-21 | **Last Amended**: 2026-12-06
