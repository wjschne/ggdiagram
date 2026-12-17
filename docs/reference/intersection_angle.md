# Compute the angle of the intersection of two objects

Compute the angle of the intersection of two objects

## Usage

``` r
intersection_angle(x, y)
```

## Arguments

- x:

  an object (e.g.,
  [ob_point](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [ob_segment](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [ob_line](https://wjschne.github.io/ggdiagram/reference/ob_line.md))

- y:

  an object (e.g.,
  [ob_point](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [ob_segment](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [ob_line](https://wjschne.github.io/ggdiagram/reference/ob_line.md))

## Value

[ob_angle](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
object

## Examples

``` r
l1 <- ob_line(slope = 1, intercept = 0)
l2 <- ob_line(slope = -1, intercept = 2)
intersection_angle(l1, l2)
#> [1] "−90°"
```
