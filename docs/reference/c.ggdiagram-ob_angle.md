# Combine angles

[`c()`](https://rdrr.io/r/base/c.html) of two or more values, the first
an angle, makes one angle of the class of the first (e.g.,
`c(degree(25), degree(120))` is `degree(c(25, 120))`). Other angles are
converted, and numbers are taken in the first angle's unit.
[`c()`](https://rdrr.io/r/base/c.html) of a single angle gives its value
in turns, as before.

## Usage

``` r
# S3 method for class '`ggdiagram::ob_angle`'
c(...)
```

## Arguments

- ...:

  angles (and numbers)

## Value

an angle, or a number in turns for a single angle
