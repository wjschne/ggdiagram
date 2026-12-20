# Styles

## Styling an object

Objects in ggdiagram can be styled in any way that its underlying geom
can be styled. Let’s create a segment and its two endpoints.

``` r

p1 <- ob_point(-3, 2)
p2 <- ob_point(1, 5)
s1 <- ob_segment(p1, p2)
bp <- ggdiagram(theme_function = ggplot2::theme_minimal,
                font_size = 18)
bp +
  p1 +
  p2 +
  s1
```

![](styles_files/figure-html/s1-1.png)

The primary options for styling a segment are alpha, color, linetype,
and linewidth. However, it can take any style from
[`ggarrow::geom_arrow_segment`](https://teunbrand.github.io/ggarrow/reference/geom_arrow_segment.html)

If you are not sure which properties can be set, you an see them in the
`@aesthetics@style` slot.

``` r

s1@aesthetics@style
#>  [1] "alpha"            "arrow_head"       "arrow_fins"       "arrowhead_length"
#>  [5] "color"            "distort"          "force_arrow"      "gradient"        
#>  [9] "length_head"      "length_fins"      "lineend"          "linejoin"        
#> [13] "linewidth"        "linewidth_fins"   "linewidth_head"   "linetype"        
#> [17] "resect"           "resect_fins"      "resect_head"      "stroke_color"    
#> [21] "stroke_width"
```

Styles can be specified when the object is created.

``` r

s2 <- ob_segment(p1, p2, color = "green4")
bp + s2
```

![](styles_files/figure-html/fig-segcolor-1.png)

Figure 1: Styling an object

Styles can be modified after the segment is created:

``` r

s2@linewidth <- 3
bp + s2
```

![](styles_files/figure-html/fig-seglinewidth-1.png)

Figure 2: Changing an object’s style after it has been created.

A “pipe-friendly” way to modify any ggdiagram object is to use S7’s
`set_props` function, which has been re-exported to ggdiagram for the
sake of convenience.

``` r

bp +
  s1 |>
  set_props(color = "red",
            linetype = "dashed")
```

![](styles_files/figure-html/fig-setprops-1.png)

Figure 3: Setting styles in a ggplot pipeline.

## Making Styles Stick with `redefault`

To style an object the same way repeatedly, use the `redefault` function
to create an alternate version of an `ob_*` function with the default
arguments set differently. The `redefault` function is like
[`purrr::partial`](https://purrr.tidyverse.org/reference/partial.html)
except that preset arguments can still be modified. It can be used on
any R function.

``` r

ob_squircle <- redefault(
  .f = ob_ellipse,
  m1 = 4,
  color = NA,
  fill = "black")

ggdiagram() +
  ob_squircle() +
  ob_squircle(x = 3, fill = "dodgerblue")
```

![](styles_files/figure-html/fig-squircle-1.png)

Figure 4: The `redefault` function creates a copy of a function with new
defaults

## Apply Styles Across Shapes with `ob_style`

Suppose you want to create a list of styles that you want to pass to
multiple objects to create a cohesive style. The `ob_style` function can
contain styles that can be passed along to other functions.

``` r

style_shape <- ob_style(color = NA,
                        fill = "dodgerblue4",
                        family = "serif")

my_label <- redefault(
  ob_label,
  color = "white",
  fill = NA,
  family = "serif",
  size = 18
)

ggdiagram() +
  ob_circle(
    x = -3,
    style = style_shape,
    label = my_label("Circle")) +
  ob_rectangle(
    width = 3,
    style = style_shape,
    label = my_label("Rectangle")
  )  +
  ob_ellipse(
    x = 3,
    b = 1.5,
    style = style_shape,
    label = my_label("Ellipse")
  ) + 
  ob_ngon(
    y = 2,
    n = 6,
    angle = degree(90), 
    style = style_shape,
    label = my_label("Hexagon")) +
  ob_ngon(
    y = -2,
    n = 3,
    angle = degree(90),
    style = style_shape,
    label = my_label("Triangle", nudge_y = -0.25))
```

![](styles_files/figure-html/fig-applystyles-1.png)

Figure 5: The `ob_style` function creates a list of styles that can be
passed to other ggdiagram functions

## Changing the default arrowhead

Functions that can make arrows (e.g., `connect`, `ob_segment`, `ob_arc`,
`ob_path`, `ob_bezier`) use functions from the
[ggarrow](https://teunbrand.github.io/ggarrow/) package. The arrowheads
are [fully
customizable](https://teunbrand.github.io/ggarrow/articles/customisation.html).
The [arrowheadr](https://wjschne.github.io/arrowheadr/) package has
functions for many custom arrowheads and for creating new arrowheads.

The `arrowhead` function returns a matrix that draws the default
arrowhead.

``` r

arrowhead()
#> ── <class_arrowhead> 
#> A matrix with 2 columns and 200 rows. First 6 rows:
#>          x    y
#> [1,] -0.02 0.00
#> [2,] -0.02 0.02
#> [3,] -0.02 0.03
#> [4,] -0.02 0.04
#> [5,] -0.02 0.06
#> [6,] -0.02 0.07
```

The default arrowhead is an elongated deltoid shape (i.e.,
`arrowheadr::arrow_head_deltoid(d = 2.3)`). Specifying a different
arrowhead repeatedly is tedious.

Within the current R session, the default arrowhead can be changed to
anything desired. For example,

``` r

set_default_arrowhead(ggarrow::arrow_head_wings(offset = 30))
arrowhead()
#> ── <class_arrowhead> 
#> A matrix with 2 columns and 4 rows.
#>         x     y
#> [1,]  1.0  0.00
#> [2,] -0.5  0.87
#> [3,]  0.0  0.00
#> [4,] -0.5 -0.87
```

Now any function that uses the default arrow will use the new default.

``` r

x <- ob_circle()
y <- ob_rectangle() |>
  place(x, "above", sep = 0.5)

ggdiagram() +
  x +
  y +
  connect(x, y, resect = 2)
```

![](styles_files/figure-html/demonstratenewarrowhead-1.png)

The original default can be restored like so:

``` r

set_default_arrowhead()
arrowhead()
#> ── <class_arrowhead> 
#> A matrix with 2 columns and 200 rows. First 6 rows:
#>          x    y
#> [1,] -0.02 0.00
#> [2,] -0.02 0.02
#> [3,] -0.02 0.03
#> [4,] -0.02 0.04
#> [5,] -0.02 0.06
#> [6,] -0.02 0.07
```
