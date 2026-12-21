## Submission summary

This is a minor release (0.3.0 -> 0.4.0). It

* adds path diagrams of lavaan models (`ob_path_diagram()`), with functions
  to restyle and rearrange them,
* adds new shapes (`ob_brace()`, `ob_function()`, `ob_star()`, and presets
  for structural equation models), shades, patterns, and shadows, and
  geometric transformations (`reflect()`, `stretch()`, `slant()`,
  `transform_shape()`),
* fixes many bugs, and
* includes some breaking changes, each listed in NEWS.md.

## Test environments

* Local: Windows 11 x64, R 4.6.2
* win-builder: R-devel (2026-12-18 r91115 ucrt): OK
* R-hub (GitHub Actions, R-devel): Linux, Windows, and macOS arm64: OK

## R CMD check results

0 errors | 0 warnings | 1 note

* Examples with elapsed time > 5 s (with `--as-cran`, which also runs the
  `\donttest{}` sections): `restyle_each` (7.3 s), `place_path_diagram`
  (6.9 s), `ob_function` (6.8 s), and `path_selectors` (5.1 s). The path
  diagram examples build a model from lavaan and draw it; their longer
  variants are in `\donttest{}`.

* The `ob_function` example can take more than 5 s on its first run in a
  session: the first label drawn along a curve makes geomtextpath set up its
  fonts (about 6 s here). Drawn again, the same plot takes under 1 s.
* On some platforms, the installed package size may be reported as about 10 Mb
  (the R directory is about 9 Mb). This comes from the number of S7 classes and
  methods the package defines. It contains no data or compiled code.

## Reverse dependencies

We checked 1 reverse dependency (arrowheadr), comparing R CMD check results
across CRAN and dev versions of this package (revdepcheck). We saw 0 new
problems. Its one error, in running its vignette, happens with both versions:
the vignette uses a font (Roboto Condensed) that is not installed on the
checking machine.
