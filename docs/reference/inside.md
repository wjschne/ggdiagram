# is an ob_point inside a shape ?

is an ob_point inside a shape ?

## Usage

``` r
inside(x, y)
```

## Arguments

- x:

  object

- y:

  object

## Value

numeric vector where 1 = inside, 0 = on, -1 = outside

## Examples

``` r
e <- ob_ellipse(a = 2, b = 1)
p <- ob_point(c(0, 2, 3), c(0, 0, 0))
# 1 = inside, 0 = on the edge, -1 = outside
inside(p, e)
#> [1]  1  0 -1
ggdiagram() + e + p
```
