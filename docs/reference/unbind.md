# unbind

Converts an object with k elements into a list of k objects

## Usage

``` r
unbind(x, ...)
```

## Arguments

- x:

  object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  additional arguments (not used at this time)

## Value

a list of objects, each of length 1

## Examples

``` r
p <- ob_point(1:3, 0)
# A list of 3 points
unbind(p)
#> [[1]]
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <int> <dbl>
#> 1     1     0
#> 
#> [[2]]
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <int> <dbl>
#> 1     2     0
#> 
#> [[3]]
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <int> <dbl>
#> 1     3     0
#> 
# bind() puts them back together
bind(unbind(p))
#> ── <ob_point> 
#> # A tibble: 3 × 2
#>       x     y
#>   <int> <dbl>
#> 1     1     0
#> 2     2     0
#> 3     3     0
```
