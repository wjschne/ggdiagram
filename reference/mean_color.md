# Average across colors

Averages colors in the OKLab color space, in which arrow gradients and
shades are blended, so the mean of two colors is the color halfway along
a gradient between them. Opacities are averaged as well.
[`mean()`](https://rdrr.io/r/base/mean.html) and the `@mean` property of
a
[class_color](https://wjschne.github.io/ggdiagram/reference/class_color.md)
give the same color.

## Usage

``` r
mean_color(x)
```

## Arguments

- x:

  colors (R color names, hex codes, or a
  [class_color](https://wjschne.github.io/ggdiagram/reference/class_color.md))

## Value

a hex code

## Examples

``` r
color_A <- "dodgerblue"
color_B <- "violet"
mean_color(c(color_A, color_B))
#> [1] "#A08EF7FF"
```
