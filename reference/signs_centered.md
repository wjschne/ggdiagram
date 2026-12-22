# Centering signed numbers

A wrapper function for the signs::signs function. It adds a space to the
right side of numbers shown with a minus sign so that it appears as if
the minus sign does not affect the number's centering. A negative number
that rounds to 0 is shown without a minus sign, so it gets no space.

## Usage

``` r
signs_centered(x, space = NULL, encoding = "UTF-8", ...)
```

## Arguments

- x:

  a numeric vector

- space:

  a character to be added to negative numbers (defaults to a UTF-8
  figure space)

- encoding:

  type of encoding (defaults to UTF-8)

- ...:

  parameters passed to signs:signs

## Value

a vector of numbers converted to characters (`NA` where `x` is missing)

## Examples

``` r
signs_centered(c(-2, -1, 0, 1, 2))
#> [1] "−2 " "−1 " "0"   "1"   "2"  
# In a ggplot axis, the numbers stay centered on their tick marks:
#   scale_x_continuous(labels = signs_centered)
# The minus sign and figure space need a graphics device that supports
# Unicode (e.g., ragg::agg_png() or svg()); pdf() does not.
```
