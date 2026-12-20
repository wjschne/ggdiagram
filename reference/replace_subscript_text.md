# Replace subscripts written with a separator by subscripts

Names with a subscript written after a separator (e.g., `"x_1"`,
`"x_12"`, or `"y_ij"`) become subscripts (`"x<sub>1</sub>"`,
`"x<sub>12</sub>"`, `"y<sub>ij</sub>"`), made with
[`subscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md).

## Usage

``` r
replace_subscript_text(
  text,
  sep = "_",
  output = c("markdown", "latex"),
  pattern = "[0-9]+|[A-Za-z]{1,2}"
)
```

## Arguments

- text:

  character vector

- sep:

  the separator before a subscript

- output:

  Can be `markdown` (default) or `latex`, as in
  [`subscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md)

- pattern:

  a regular expression the whole subscript must match (by default,
  digits or one or two letters). Use, e.g., `"[[:alnum:]]+"` for any
  letters and digits.

## Value

a character vector the length of `text`

## Details

A name is replaced only where it is one word of letters and digits, a
separator, and a subscript matching `pattern`, with no letter, digit, or
separator on either side. By default, a subscript is digits or one or
two letters, so `"reading_speed"`, `"grade_4_score"`, and `"x_1_2"` are
left alone. Text with no separator (e.g., `"x<sub>1</sub>"`) is left as
it is.

The function can be the `labels` of
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
alone or after
[`replace_greek_text()`](https://wjschne.github.io/ggdiagram/reference/replace_greek_text.md)
(e.g., `labels = \(x) replace_subscript_text(replace_greek_text(x))`,
which turns `"eta_1"` into `"η<sub>1</sub>"`).

## Examples

``` r
replace_subscript_text(c("x_1", "x_12", "y_ij", "reading_speed"))
#> [1] "x<sub>1</sub>"  "x<sub>12</sub>" "y<sub>ij</sub>" "reading_speed" 
replace_subscript_text("y_1 = b_0 + b_1 * x_1")
#> [1] "y<sub>1</sub> = b<sub>0</sub> + b<sub>1</sub> * x<sub>1</sub>"
replace_subscript_text("x.1", sep = ".", output = "latex")
#> [1] "x_{1}"
```
