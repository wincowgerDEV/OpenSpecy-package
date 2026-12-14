# Load the hosted package image before Shiny

GitHub's nested-frame smoke test on `03819cc` failed before the app rendered.
The wasm build included rlang 1.3.0, but the bootstrap loaded 1.2.0 before
mounting the app image. Loading dplyr then failed its dependency version check.

## Change and verification

- Mount the existing commit-pinned image during webR initialization and put
  it first on the library search path before Shiny imports its dependencies.
- Verify the exported bootstrap points to the image declared in the metadata.
- Send mounted-file names, sizes, types and the mount identifier in the
  custom Shiny input. Shiny 1.16 reserves `datapath` for its own uploads.
  Derive paths from validated names inside the mount in the R helper, retaining
  the path consistency check for earlier payloads. File selection stages the
  files and enables Run. Invalid metadata follows the existing reset path.
- Run the hosted static checks and replay the failing browser smoke with the
  exact action artifact and four reference libraries. Verify startup, file
  upload, matching and download through the landing-page frame.

The shared app helper and hosted export change together. The existing browser
smoke exercises both failures, and the helper tests cover path-free input.
