# Colors that go together in a diagram

A color theme sets the colors of lines, text, the page, and shapes all
at once. To use one for every diagram, set the option `ggdiagram.theme`
to its name:

## Usage

``` r
color_theme(
  base = NULL,
  ink = NULL,
  paper = NULL,
  fill = NULL,
  second = NULL,
  third = NULL,
  colors = NULL
)
```

## Arguments

- base:

  the name of the theme to start from, or a theme. The default is the
  theme in use.

- ink:

  the color of lines, outlines, and text

- paper:

  the color of the page

- fill:

  the fill of most shapes

- second, third:

  fills for shapes that differ from most

- colors:

  colors for telling the parts of a diagram apart, such as the
  constructs of a path diagram. They are used for lines and text, and
  lighter versions (darker on a dark page) as fills. `character(0)` is
  none.

## Value

a color theme, with the properties `@name` (that of the theme it started
from), `@ink`, `@paper`, `@fill`, `@second`, `@third`, and `@colors`

## Details

    options(ggdiagram.theme = "ocean")

The themes are:

- `"temple"`: cream, pale blue, and cherry red on white

- `"gray"`: white and two grays, for printing in black and white

- `"ocean"`: blues on white

- `"warm"`: earth tones on a cream page

- `"slate"`: light lines on dark blue, for slides

A color given in the code is used instead of the theme's, and so are the
options `ggdiagram.ink`, `ggdiagram.paper`, and `ggdiagram.fill`.

With a theme,
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
colors variables by construct or by role (see its argument `color_by`),
and
[`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
gives exposures the `second` fill and outcomes the `third`. Other shapes
have the main `fill`. To give one another color of the theme, use the
theme's properties (e.g., `ob_circle(fill = color_theme()@second)`).

`color_theme()` with no arguments is the theme in use, or `"gray"` if
there is none. To make a theme of your own, start from one and change
some of its colors:
`options(ggdiagram.theme = color_theme("ocean", fill = "ivory"))`.

## See also

[ggdiagram_options](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md),
and
[`choose_options()`](https://wjschne.github.io/ggdiagram/reference/choose_options.md)
to try the themes

## Examples

``` r
old <- options(ggdiagram.theme = "ocean")
model <- "F =~ .8*x1 + .7*x2 + .6*x3
          G =~ .7*x4 + .8*x5 + .6*x6
          G ~ .5*F"
ggdiagram(font_size = 14) + ob_path_diagram(model)

options(old)
```
