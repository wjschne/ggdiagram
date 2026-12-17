# ob_shape_list

makes a heterogeneous list of different ggdiagram objects

## Usage

``` r
ob_shape_list(.data = list())
```

## Arguments

- .data:

  a list of objects

## Value

An object of `ob_shape_list` class. List of objects that can be
converted to geoms

## Examples

``` r
s <- ob_shape_list(list(ob_circle(), ob_rectangle(x = 3), ob_point(1.5, 2)))
ggdiagram() + s
```
