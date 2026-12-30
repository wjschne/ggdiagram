# List the problems in a drawn diagram

Finds mistakes that show only when a diagram is drawn, such as shapes
that overlap or text that is too long for its shape, and describes them
in words. It is for anyone who writes a diagram in code without looking
at each version of it, including AI assistants.

## Usage

``` r
check_diagram(
  plot = ggplot2::last_plot(),
  width = 7,
  height = 5,
  ignore = character(0)
)
```

## Arguments

- plot:

  a plot made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md).
  The default is the last plot made or shown.

- width, height:

  the size of the figure in inches

- ignore:

  the names of checks to leave out (e.g., `"overlap"` for a diagram
  whose shapes are meant to overlap)

## Value

a tibble with one row for each problem, which prints as a list of
sentences. Its columns are `problem` (the name of the check), `what` and
`with` (what the problem is about), `x` and `y` (where it is, in the
plot's units), `panel` (the panel of a plot with facets), and `message`.
It has no rows when no problems are found.

## Details

The plot is laid out for a figure of the given size, but no file is
kept. Text has the same size in a small figure as in a large one, so
give the `width` and `height` the figure will have.

The checks, by the names used in `problem` and `ignore`:

- `"overlap"`: two shapes overlap in part, or are in the same place. A
  shape inside a larger one is not a problem.

- `"hidden"`: a shape or text is covered by a filled shape drawn after
  it, or text cannot be seen because it has no color or the color of
  what is behind it.

- `"low_contrast"`: text is hard to read on what is behind it, because
  the contrast of their colors is under 3 to 1. What is behind the text
  is its box, the shapes that it is on, or the background of the plot's
  theme. For text that is not large, 4.5 to 1 or more is better (level
  AA of the Web Content Accessibility Guidelines).

- `"text_fit"`: text sticks out of the shape it is in.

- `"text_on_shape"`: text is partly on a shape that it is not in.

- `"text_on_text"`: two texts overlap, or the filled box of one covers
  part of the other.

- `"text_on_arrow"`: text is on an arrow or a line that it does not
  label, or nearly touches it (within a quarter of the text's height),
  or text and an arrowhead (even of the arrow it labels) cover each
  other.

- `"arrow_through_shape"`: an arrow or a line crosses a shape that it
  neither starts nor ends at.

- `"short_arrow"`: an arrow is too short to be drawn.

- `"off_figure"`: a shape or text runs past the edge of the figure.

Shapes have no names in a plot, so a shape is described by the text in
it, and an arrow by what is at its ends.

The scales of a diagram are equal, so a figure of another shape than the
diagram's has empty space, and may make the diagram smaller than it
could be. When the figure is much too tall or too wide, the printed
result mentions a size that the diagram would fill.
[`suggest_size()`](https://wjschne.github.io/ggdiagram/reference/suggest_size.md)
looks for a size with fewer problems.

No list of problems is complete. Text centered on an arrow or on the
edge of a shape is taken for its label. The lines of
[`ob_line()`](https://wjschne.github.io/ggdiagram/reference/ob_line.md)
and
[`ob_brace()`](https://wjschne.github.io/ggdiagram/reference/ob_brace.md)
and layers from other packages are not checked.

## See also

[`suggest_size()`](https://wjschne.github.io/ggdiagram/reference/suggest_size.md),
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)

## Examples

``` r
box <- redefault(ob_rectangle, width = 2, height = 1)
a <- box(label = "Start")
b <- box(x = 3, label = "Review by the committee")
d <- box(x = 6, label = "Done")
p <- ggdiagram() + a + b + d + connect(a, d)
check_diagram(p, width = 6, height = 3)
#> 2 problems in a figure of 6 x 3 inches
#> * Text "Review by the committee" does not fit in its shape (text 50 x 4 mm, shape 35 x 17 mm).
#> * Arrow from "Start" to "Done" runs through shape "Review by the committee".
#> The diagram would have less empty space around it in a figure of about 6 x 0.8 inches

# Leave out a check
check_diagram(p, width = 6, height = 3, ignore = "arrow_through_shape")
#> 1 problem in a figure of 6 x 3 inches
#> * Text "Review by the committee" does not fit in its shape (text 50 x 4 mm, shape 35 x 17 mm).
#> The diagram would have less empty space around it in a figure of about 6 x 0.8 inches
```
