# Replace names of Greek letters with Greek letters

Names of Greek letters in text (e.g., `"eta_1"` or `"Sigma"`) become the
letters (`"η_1"`, `"Σ"`). Lowercase names give lowercase letters, and
capitalized names capital letters. `varepsilon`, `vartheta`, `varphi`,
and `varsigma` give the variant forms, as in LaTeX.

## Usage

``` r
replace_greek_text(text, italic = FALSE)
```

## Arguments

- text:

  character vector

- italic:

  if `TRUE`, each Greek letter is italicized with markdown (`*...*`), as
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  draws it. Most style guides (e.g., APA) set Greek letters upright, the
  default.

## Value

a character vector the length of `text`

## Details

A name is replaced only where it is not part of a longer word: it may
not follow a letter or be followed by a lowercase letter, with or
without an accent. So `"eta1"`, `"eta_1"`, and `"etaX"` change, but the
letters of `"Beta"` (other than the whole name), `"Capitals"` (`pi`),
and `"Stimulus"` (`mu`) do not, and `"theta"` and `"epsilon"` are read
whole, not as `"th"` and `"eta"` or `"e"` and `"psilon"`.

The function can be the `labels` of
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
(e.g., `ob_path_diagram(m, labels = replace_greek_text)`).

## See also

[`subscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md)
for subscripts, as in `"η<sub>1</sub>"`

## Examples

``` r
replace_greek_text(c("eta_1", "theta", "Sigma", "Capitals", "Stimulus"))
#> [1] "η_1"      "θ"        "Σ"        "Capitals" "Stimulus"
replace_greek_text("alpha + beta", italic = TRUE)
#> [1] "*α* + *β*"
```
