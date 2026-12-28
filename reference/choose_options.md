# Choose ggdiagram's options one at a time

Asks about each option in the console: what it sets, its value now, and
the choices. A sample diagram shows the effect of each change. At the
end, it gives the code that sets what you chose, to put at the top of a
script or document.

## Usage

``` r
choose_options(preview = TRUE)
```

## Arguments

- preview:

  if `TRUE`, a sample diagram is drawn at the start and after each
  change

## Value

the code, as a string, invisibly

## Details

It first asks which topics to go through (text and labels, lines and
colors, arrows, path diagrams, or numbers). For each option, type the
number of a choice, or a value where one is asked for. Press Enter to
keep the option as it is, or type `d` for ggdiagram's default, or `q` to
skip the rest.

No file is changed. The choices last for the rest of the session only if
you say so at the end.

## See also

[ggdiagram_options](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md)
for all the options, and
[`diagram_settings()`](https://wjschne.github.io/ggdiagram/reference/diagram_settings.md)
to list their values

## Examples

``` r
if (FALSE) { # interactive()
choose_options()
}
```
