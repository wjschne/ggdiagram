# Automatic label for objects

Automatic label for objects

## Usage

``` r
label_object(object, ...)
```

## Arguments

- object:

  object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  additional arguments

## Value

string

## Examples

``` r
label_object(ob_point(1.234, 5))
#> [1] "(1.2,5)"
label_object(ob_point(1.234, 5), accuracy = 0.01)
#> [1] "(1.23,5)"
# Label points with their coordinates
p <- ob_point(c(1, 3), c(2, 1))
ggdiagram() +
  p +
  ob_label(label_object(p), center = p + ob_point(0, 0.3))
```
