# Preserve native USGS measurement modes in staged reference builds

**Started** December 2, 2026, 21:26 PST.  
**Change class** Reference workflow and scientific validation. **Hosted impact** N/A for this workflow-only change.

## Goal and scope

- Build raw, derivative and no-baseline USGS v7 references from source-declared intensity values. Preserve the separate native units and modes of each trace.
- Keep the generic R conversion policy for the other sources. Use the exact already-admitted cleaned input and compare the new source artifacts to the existing immutable versions.
- Stage the source in isolation. Release assembly, app matching by mode and independent validation of the global candidate have their own later gates.

## Requirements and decisions

- Apply the native intensity policy inside `reference_build_dataset()` for `usgs_v7`. Pass the existing `convert_intensity` argument and record it in the dataset manifest policy. The processing signature already includes this argument. Route measures by source row in subsequent compatibility comparisons.
- The input object marks its overall intensity attribute as a mixed reflectance/transmittance fraction and its 646 rows as 635 relative reflectance, 10 absolute reflectance and one transmittance. The generic builder's attribute precedence dispatches all 646 through the transmittance converter. The source rightfully retains native measures. Applying a default diffuse-reflectance model to relative reflectance lies outside the measured evidence.
- Source-local exact hashes, same-identity correlation strictly greater than 0.99, survivor ordering and dataset-local derivative and no-baseline pruning are inherited. No global pruning, cross-class rejection, medoid or model work occurs in this source build. Freeze paths and fingerprints before execution. Preserve disposition and compare output IDs, axes and counts against the last source manifest.
- Keep the normal `OpenSpecy` object contract and pass `check_OpenSpecy()` warning-free both before and after serialization. Match a representative native and prior wax spectrum and verify instrument mode and measured input units.
- Edit the first dataset node in `.specify/memory/build-lib-diagram.html` to record the source-mode boundary. Package functions, public APIs, examples, generated files, app, dependencies and hosting are outside this change.

## Work checklist

- [x] Pass native-mode option to the USGS source and record it in the dataset policy.
- [x] Verify the option, dataset manifest, rows and three recipes on the admitted source in an isolated build.
- [x] Verify the control workflow and existing staging tests. Prove the isolated build leaves the admitted input and production pointer hashes unchanged.
- [x] Add results and the next compatibility check to the v1 roadmap.

## Verification and open decision

Use the frozen source-local comparison at `rawrefdata/updatedv1/Processed/20261202-native-modes-and-raman-bands`. Check exact source hash, immutable old payloads, raw axes and stable IDs, representative numerical equivalence and output mode counts. Keep the production pointer unchanged. General use should distinguish absorbance, transmission and measured reflectance during comparison and independently demonstrate gains on mixed materials.
