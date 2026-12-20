# Move an object

Moves a shape, with its label, by `x` and `y`, or by an
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md).
Polygons, paths, and Bézier curves move every point. For an object
holding several shapes, give one distance for all of them or one per
shape (e.g., `nudge(p, x = c(0, 2))`).

## Usage

``` r
nudge(object, x, y, ...)
```

## Arguments

- object:

  object

- x:

  nudge right and left, or an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  giving both distances (then omit `y`)

- y:

  nudge up and down

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties of the moved object (e.g., `color`)

## Value

object of same class as `object`

## Examples

``` r
ob_circle() |> nudge(x = 2)
#> ── <ob_circle> 
#> # A tibble: 1 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     2     0     1
ob_circle() |> nudge(ob_point(2, 1), fill = "gold")
#> ── <ob_circle> 
#> # A tibble: 1 × 4
#>       x     y     r fill 
#>   <dbl> <dbl> <dbl> <chr>
#> 1     2     1     1 gold 
# Alternative to nudge:
ob_circle() + ob_point(2, 0)
#> ── <ob_circle> 
#> # A tibble: 1 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     2     0     1
```
