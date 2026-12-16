# Restore presets selected during startup

Bundled Shiny behavior shared with the hosted app. A preset selected before
the first input flush must apply after the app records the initial controls.
Empty selections do nothing. Default must still restore the original values.
The MIPPR Thermo Fisher iN10 MX preset sets the pixel edge length to 25 µm
and the minimum particle area to 2 pixels.

Keep the existing settings and analysis flow. Show feedback beside the
selector and prompt for spectra when no file is staged. A later selection
must work even if the user chooses the same preset again.

Verify startup and ordinary selections in the installed Windows app, exercise
the browser regression and run the bundled and hosted static checks.
