# Local startup with an unavailable Windows drive

Fix the bundled app's file picker when Windows reports an existing drive that
fails strict path normalization. Keep each usable drive under its existing
letter and retain the diagnostic when every candidate fails.

The change is confined to local root discovery in `inst/shiny/global.R`.
Hosted sessions skip discovery. The analysis pipeline and app assets are
unaffected.

## Verification

- Reproduce a device-not-ready error between two usable drives. Check both
  surviving names and paths, and check the all-unavailable case.
- Run the bundled app tests and fast hosted static checks.
- Install the Windows package and verify a local session can stage a spectrum
  from a usable drive while another drive fails normalization.
