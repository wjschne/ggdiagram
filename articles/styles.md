# Styles

A diagram reads well when its look is consistent: the same fill for
every variable, the same arrow for every path. ggdiagram lets you style
one shape, make a style the default for a kind of shape, or save a style
and give it to many shapes.

``` r

library(ggdiagram)
library(ggplot2)
bp <- ggdiagram(font_family = my_font, font_size = 16)
```

## Styling a shape

A shape can take any style that its underlying geom takes. A segment,
for example, takes `color`, `linewidth`, `linetype`, and `alpha`, along
with the arrow styles of
[`ggarrow::geom_arrow_segment()`](https://teunbrand.github.io/ggarrow/reference/geom_arrow_segment.html).
A shape’s `@aesthetics@style` lists the styles it takes:

``` r

s <- ob_segment(ob_point(-3, -1), ob_point(3, 1))
s@aesthetics@style
#>  [1] "alpha"            "arrow_head"       "arrow_fins"       "arrowhead_length"
#>  [5] "color"            "distort"          "force_arrow"      "gradient"        
#>  [9] "length_head"      "length_fins"      "lineend"          "linejoin"        
#> [13] "linewidth"        "linewidth_fins"   "linewidth_head"   "linetype"        
#> [17] "mark"             "resect"           "resect_fins"      "resect_head"     
#> [21] "stroke_color"     "stroke_width"
```

Styles can be set in three ways: when the shape is made, by assigning a
property, or with
[`set_props()`](https://rconsortium.github.io/S7/reference/props.html)
(re-exported from S7), which fits in a pipe. Like other properties,
styles are vectorized, so each shape in an object can have its own.

``` r

s1 <- ob_segment(ob_point(-3, 0), ob_point(3, 2), color = "#2B748E")

s2 <- s1 + ob_point(0, -1.5)
s2@color <- "#AD7422"
s2@linewidth <- 3

s3 <- (s1 + ob_point(0, -3)) |>
  set_props(color = "#A41E35", linetype = "dashed")

bp + s1 + s2 + s3
```

![Three parallel diagonal segments; the top one is thin and teal, the
middle one thick and gold, and the bottom one dashed and cherry
red.](styles_files/figure-html/fig-setstyle-1.png)

Figure 1: Three ways to set a style

## Changing the defaults with `redefault()`

To make many shapes the same way,
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
makes a copy of a function with new default arguments. Unlike
[`purrr::partial()`](https://purrr.tidyverse.org/reference/partial.html),
the new defaults can still be overridden. It works on any R function.

``` r

ob_squircle <- redefault(ob_ellipse, m1 = 4, color = NA, fill = "#A41E35")

bp +
  ob_squircle() +
  ob_squircle(x = 3, fill = "#2B748E")
```

![Two rounded squares side by side, the left one cherry red and the
right one teal.](styles_files/figure-html/fig-squircle-1.png)

Figure 2: A new shape function made with redefault()

## Saving a style with `ob_style()`

[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
holds a set of styles that any shape can take through its `style`
argument, so shapes of different kinds can share a look. Arguments given
directly to a shape take precedence over its `style`. Styles combine
with `+`, the one on the right winning where both set a value, so a
variant can be built from a base.

``` r

base_style <- ob_style(color = NA, fill = "#2B748E")
accent_style <- base_style + ob_style(fill = "#A41E35")

my_label <- redefault(ob_label, color = "white", fill = NA, size = 18)

bp +
  ob_circle(x = -3, style = base_style, label = my_label("Circle")) +
  ob_rectangle(width = 3, style = accent_style, label = my_label("Rectangle")) +
  ob_ellipse(x = 3, b = 1.5, style = base_style, label = my_label("Ellipse")) +
  ob_ngon(
    y = 2,
    n = 6,
    angle = 90,
    style = base_style,
    label = my_label("Hexagon")
  ) +
  ob_ngon(
    y = -2,
    n = 3,
    angle = 90,
    style = base_style,
    label = my_label("Triangle", nudge_y = -0.25)
  )
```

![Five dark teal shapes, a hexagon at the top, a circle, rectangle, and
ellipse across the middle, and a triangle at the bottom, each labeled in
white with its name; the rectangle is cherry
red.](styles_files/figure-html/fig-applystyles-1.png)

Figure 3: One saved style shared by five kinds of shapes

## Changing the default arrowhead

To change the arrowhead of every arrow, use
[`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md).
It lasts for the R session, and calling it with no argument restores the
original. To set the arrowhead of one arrow, and for other arrowheads to
choose from, see the
[segments](https://wjschne.github.io/ggdiagram/articles/segments.html#arrows)
article.

``` r

make_pair <- function(x) {
  circle <- ob_circle(x = x, radius = 0.6)
  box <- ob_rectangle(width = 1.2, height = 0.8) |>
    place(circle, "above", sep = 1.2)
  list(circle, box, connect(circle, box, resect = 0.1, linewidth = 1.5))
}

before <- make_pair(-2)
set_default_arrowhead(ggarrow::arrow_head_wings(offset = 30))
after <- make_pair(2)
set_default_arrowhead()

bp + before + after
```

![Two pairs of shapes, each a circle with an arrow up to a rectangle;
the left arrow has a long, narrow head, and the right arrow has a head
with swept-back wings.](styles_files/figure-html/fig-arrowhead-1.png)

Figure 4: The default arrowhead (left) and one set with
set_default_arrowhead() (right)

## Changing other defaults

Options change other defaults, such as the font, line width, and colors
of diagrams, the number of decimals, and how path diagrams draw
residuals. Set them at the top of a script, so that anyone who runs it
gets the same diagrams:

``` r

options(
  ggdiagram.font_family = "serif",
  ggdiagram.paper = "#FFF2E8",
  ggdiagram.residuals = "lisrel"
)
```

### Color themes

A color theme sets the colors of lines, text, the page, and shapes
together. There are five: `"temple"`, `"gray"` (for printing in black
and white), `"ocean"`, `"warm"`, and `"slate"` (for dark slides). Set
one for all the diagrams of a document with
`options(ggdiagram.theme = "slate")`:

``` r

old <- options(ggdiagram.theme = "slate")
theme <- color_theme()
circles <- ob_circle(
  center = ob_point(c(0, 3, 6), 0),
  label = c("Fill", "Second", "Third"),
  fill = c(theme@fill, theme@second, theme@third)
)
ggdiagram(font_size = 16) +
  circles +
  connect(circles[1:2], circles[2:3], resect = 2)
options(old)
```

![On a dark blue page, three circles joined by light arrows. The first
is a slightly lighter blue, the second teal, and the third gold, labeled
Fill, Second, and Third.](styles_files/figure-html/fig-theme-1.png)

Figure 5: Three shapes with the fills of the theme `"slate"`

Shapes have the main fill unless you give them another.
[`color_theme()`](https://wjschne.github.io/ggdiagram/reference/color_theme.md)
is the theme in use, so `color_theme()@second` is its second fill. Path
diagrams use the colors of a theme by themselves (see [Path
diagrams](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html#sec-colors)).

To make a theme of your own, change some colors of another:
`options(ggdiagram.theme = color_theme("ocean", fill = "ivory"))`.

### Listing and choosing options

Anything given in the code, such as `ggdiagram(font_family = "sans")`,
is used instead. All the options are listed in
[`ggdiagram_options`](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md).

To be asked about each option, run
[`choose_options()`](https://wjschne.github.io/ggdiagram/reference/choose_options.md)
in the console. It shows the effect of each change on a sample diagram,
and gives the code to put in your script.
[`diagram_settings()`](https://wjschne.github.io/ggdiagram/reference/diagram_settings.md)
lists the options and shows which have been changed.
