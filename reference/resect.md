# resect

Shorten segments

## Usage

``` r
resect(x, distance, ...)
```

## Arguments

- x:

  object

- distance:

  resect distance

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

- resect:

  a numeric distance

## Value

object of same class as x

## Examples

``` r
s <- ob_segment(ob_point(0, 0), ob_point(4, 0))
# Shortened by 1 at each end
s_short <- resect(s, 1)
s_short@p1@x
#> [1] 1
s_short@p2@x
#> [1] 3
ggdiagram() + s + s_short@nudge(y = 0.5)
```
