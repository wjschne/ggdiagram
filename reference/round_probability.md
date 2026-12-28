# Probability rounding

Rounds to an increment (`accuracy`) or to significant digits (`digits`),
removing leading zeros.

## Usage

``` r
round_probability(
  p,
  accuracy = 10^-diagram_option("decimals"),
  digits = NULL,
  max_digits = NULL,
  remove_leading_zero = !diagram_option("leading_zero"),
  round_zero_one = TRUE,
  phantom_text = NULL,
  phantom_color = NULL
)
```

## Arguments

- p:

  numeric vector (or matrix) of probabilities, or other values that are
  mostly between \\-1\\ and 1 (e.g., correlations)

- accuracy:

  smallest increment, used if `digits` is `NULL`

- digits:

  significant digits, a whole number of at least 1

- max_digits:

  maximum rounding digits

- remove_leading_zero:

  remove leading zero

- round_zero_one:

  round 0 and 1

- phantom_text:

  invisible text inserted on the right

- phantom_color:

  color of phantom text

## Value

a character vector. Missing values are `NA`, or `""` if `digits` is
given.

## Details

With `digits`, a probability near 0 shows that many significant digits
(`.012` and `.010` with `digits = 2`), and one above .99 shows enough
decimals to tell it from 1 (`.992` and `.9997`). Values beyond 1 or
\\-1\\ (e.g., some standardized loadings) show `digits` decimals
(`1.05`).

## Examples

``` r
round_probability(c(0, 0.0012, 0.012, 0.12, 0.99, 0.992, 0.9997, 1), digits = 2)
#> [1] "0"     ".0012" ".012"  ".12"   ".99"   ".992"  ".9997" "1"    
```
