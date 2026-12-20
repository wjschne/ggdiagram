# Get one or more points at positions from 0 to 1

It is possible to get more than one midpoint by specifying a position
vector with a length greater than 1. Position values outside 0 and 1
will usually work, but will be outside the object.

## Usage

``` r
midpoint(x, y, position = 0.5, ...)
```

## Arguments

- x:

  object

- y:

  object (can be omitted for segments and arcs)

- position:

  numeric vector. 0 is start, 1 is end. Defaults to 0.5

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_point

## Examples

``` r
p1 <- ob_point(0, 0)
p2 <- ob_point(4, 2)
midpoint(p1, p2)
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     2     1
# A quarter of the way from p1 to p2
midpoint(p1, p2, position = 0.25)
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     1   0.5
# Between the edges of two circles
c1 <- ob_circle(x = 0)
c2 <- ob_circle(x = 5)
ggdiagram() + c1 + c2 + midpoint(c1, c2)
```
