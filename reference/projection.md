# Find projection of a point on an object (e.g., line or segment)

Find projection of a point on an object (e.g., line or segment)

## Usage

``` r
projection(p, object, ...)
```

## Arguments

- p:

  ob_point

- object:

  object (e.g., line or segment)

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style object

## Value

ob_point

## Examples

``` r
l1 <- ob_line(slope = 0.5, intercept = 1)
p <- ob_point(c(0, 2, 4), c(3, 4, 1))
# The nearest point on the line to each point
p_proj <- projection(p, l1)
ggdiagram() +
  l1 +
  ob_segment(p, p_proj, linetype = "dashed") +
  p +
  p_proj
```
