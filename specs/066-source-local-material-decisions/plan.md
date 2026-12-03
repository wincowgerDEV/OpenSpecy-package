# Source-local material classification decisions

**Started** December 2, 2026, 21:56 PST. **Verified** December 2, 2026, 22:12:13 PST.  
**Change class** Scientific reference workflow. **Hosted impact** N/A for this workflow-only change.

## Goal and scope

- Give retained spectra a stable organic matter or mineral class when their source-scoped decision is verified. Keep original source identities and provenance.
- Apply the decisions at the typed dataset-artifact boundary so the normal join consumes finalized labels. Use a separate versioned source release, with the existing spectral processing signature, for future production runs.
- Isolate FTIR measurement-mode replay and later unified validation. Production promotion and app integration have their own gates.

## Requirements and decisions

- Store source slug, technique, stable source-local spectrum ID, original identity, assigned class and decision provenance together. Keep verified source identities and broad spectral inference distinct from the exact identity lookup.
- Retain specific existing labels for similarity-only decisions. Resolve the generic other-material class at applied IDs. Verified source identities may correct an existing incorrect recipe label. Stop when a retained stable ID has a different identity from the registered decision.
- Update material, material class, material type and material group using the tracked hierarchy routes. Preserve spectrum columns, axis, attributes, untouched rows and all other metadata. Record matched, changed and preserved counts per affected recipe.
- Fingerprint each source's scoped rules and hierarchy values in its staged metadata release. Keep the default behavior and previous signature when a dataset has no rules. Final integration validates the source decisions and keeps its existing no-reassignment policy.
- Use the admitted slug as the authoritative dictionary key during a single-source build. Preserve the native dataset name at this boundary. Validate joined rows by their recorded source slugs.
- Stage representative files in a fresh target. Use the existing strict same-identity >0.99 correlation policy, exact hash order, dataset-local pruning and native USGS handling. Preserve the prior release and its removals. The workflow makes no changes to the R package API, generated documentation, web app, or hosted build.

## Work checklist

- [x] Verify the source-scoped decision table and integrate it before typed recipe promotion.
- [x] Pass 66 focused workflow assertions and verify Kimmel and WURM spectra, axes, attributes and untargeted metadata across all six typed recipes.
- [x] Compare paired FTIR scores for the USGS mode boundary. Record the evidence and remaining full-integration and validation work. [Run report](../../rawrefdata/updatedv1/Processed/20261202-source-local-classes/report.md)
