# intersection of 2 objects (e.g., lines)

intersection of 2 objects (e.g., lines)

## Usage

``` r
intersection(x, y, ...)
```

## Arguments

- x:

  object

- y:

  object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

shape object

## Examples

``` r
l1 <- ob_line(slope = 1, intercept = 0)
c1 <- ob_circle(radius = 2)
p <- intersection(l1, c1)
p
#> ── <ob_point> 
#> # A tibble: 2 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1  1.41  1.41
#> 2 -1.41 -1.41
ggdiagram() + c1 + l1 + p
```
