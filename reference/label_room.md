# Make room for labels in a plot

Labels near the edge of an ordinary plot are cut off at the edge of its
panel, because a plot's axes come from its points, not from the size of
its text. Adding `label_room()` widens the axes just enough for the
boxes of the
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)s
in the plot. If all of them fit, nothing changes. Plots made with
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
make room for labels without it.

## Usage

``` r
label_room(pad = 1)
```

## Arguments

- pad:

  space (mm) between a label's box and the edge of the panel

## Value

an object to add to a plot

## Details

Add it last: it measures the panel of the plot it is added to, so what
is added later (e.g., a theme with larger text) is not counted. The room
is worked out for the size at which the plot is drawn, as a figure of
its own (not as a part of a larger figure, as with the patchwork
package). Text set along a curve is not counted. An axis with limits set
in the plot's coordinate system (e.g.,
`coord_cartesian(ylim = c(0, 40))`) keeps them.

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() +
  ob_label("The heaviest car in the data", ob_point(5.424, 12)) +
  label_room()
```
