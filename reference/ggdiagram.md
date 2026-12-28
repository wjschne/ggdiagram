# ggdiagram function

Starts a diagram, and sets the font, line width, and point size of
whatever is added to it without its own.

## Usage

``` r
ggdiagram(
  font_family = diagram_option("font_family"),
  font_size = diagram_option("font_size"),
  linewidth = diagram_option("linewidth"),
  point_size = diagram_option("point_size"),
  rect_linewidth = linewidth,
  theme_function = ggplot2::theme_void,
  paper = diagram_option("paper"),
  ...
)
```

## Arguments

- font_family:

  font family. Like the font size, line width, point size, and
  background color, its default can be changed with an option (see
  [ggdiagram_options](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md)).
  It is `"sans"` unless changed.

- font_size:

  font size in points (11 unless changed)

- linewidth:

  line width (0.5 unless changed)

- point_size:

  point size (1.5 unless changed)

- rect_linewidth:

  line width of rectangles

- theme_function:

  A complete [ggplot2
  theme](https://ggplot2.tidyverse.org/reference/ggtheme.html) function
  (e.g.,
  [ggplot2::theme_minimal](https://ggplot2.tidyverse.org/reference/ggtheme.html)).
  Defaults to
  [ggplot2::theme_void](https://ggplot2.tidyverse.org/reference/ggtheme.html)

- paper:

  background color, as in ggplot2's themes. `NULL` leaves the background
  of the theme, which is empty in
  [ggplot2::theme_void](https://ggplot2.tidyverse.org/reference/ggtheme.html).
  The labels of lines take the color of what is behind them. As in any
  ggplot with equal scales, the background covers the diagram, not the
  strips left beside it in a figure of another shape.
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  fills those too; with knitr, set the chunk option
  `dev.args = list(bg = "ivory")`, or choose a figure size that fits.

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  Arguments sent to
  [ggplot2::theme](https://ggplot2.tidyverse.org/reference/theme.html)

## Value

ggplot function

## Details

The defaults apply to this plot only: other diagrams and other ggplots
keep theirs. A plot started with
[`ggplot2::ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html)
has the defaults of the R session, which
[`ggplot2::update_geom_defaults()`](https://ggplot2.tidyverse.org/reference/update_defaults.html)
changes.

The plot has equal scales (as with
[`ggplot2::coord_equal()`](https://ggplot2.tidyverse.org/reference/coord_fixed.html)),
and its limits leave room for the text of labels
([`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
and the labels of shapes and connectors), whose size in data units is
known only when the plot is drawn. The labels' boxes are measured on the
device the plot is drawn on, so text near an edge fits the figure at its
size. The room is figured for a panel that fills the figure, so a title
or legend can still crowd it. Limits set with
`coord_equal(xlim = , ylim = )` are kept, and another coordinate system
added to the plot replaces this one.

## Examples

``` r
ggdiagram(font_size = 20, font_family = "serif", linewidth = 3) +
   ob_circle(label = "Circle") +
   ob_rectangle(label = "Rectangle", x = 3, width = 3)
```
