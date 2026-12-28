# Equations with LaTeX

## Setup

``` r

library(ggplot2)
library(ggdiagram)
library(tibble)
library(dplyr)
library(purrr)
library(ggarrow)
```

## Advantages of `ob_label` over `ob_latex`

The `ob_label` function uses
[`ggtext::geom_richtext`](https://wilkelab.org/ggtext/reference/geom_richtext.html)
to create labels. It’s primary advantage is that it is simple and
renders quickly. Wherever possible, it is the recommended way to create
labels. It understands basic markdown formatting (e.g., italics,
bolding, subscripts, and superscripts) as well as some HTML tags (e.g.,
`span` and `img`).

## Advantages of `ob_latex` over `ob_label`

If something more elaborate is needed than italics, bolding, subscripts,
and superscripts, we can use LaTeX instead. The `ob_latex` function can
place an image of a LaTeX equation in a ggplot diagram.

For example, suppose I want to label a latent variable’s variance with
the symbol $`\sigma_e^2`$. This symbol would be difficult to render in
pure HTML, so we can render it in LaTeX instead.

``` r

ggdiagram(font_family = "Roboto Condensed") +
  {l <- ob_circle(label = ob_label("*e*", size = 48))} +
  {lv <- ob_variance(l)} +
  ob_latex(tex = "\\sigma_e^2",
           center = lv@midpoint(), 
           width = 0.4) 
```

![](equations_files/figure-html/fig-latent-1.svg)

Figure 1: Latent variable with variance

If we want the symbol to be in the same font as the rest of the figure,
we can trick LaTeX into giving us any font we have installed on our
system. I often use [Roboto
Condensed](https://fonts.google.com/specimen/Roboto+Condensed):

``` r

ggdiagram(font_family = "Roboto Condensed") +
  {l <- ob_circle(label = ob_label("*e*", size = 48))} +
  {lv <- ob_variance(l)} +
  ob_latex(tex = r"(\text{\emph{σ}}_{\text{\emph{e}}}^{\text{2}})",
           center = lv@midpoint(), 
           width = 0.4, 
           family = "Roboto Condensed") 
```

![](equations_files/figure-html/fig-latentroboto-1.svg)

Figure 2: Latent variable with variance rendered in Roboto Condensed

If you need an equation in a plot that requires something other than a
1:1 aspect ratio, you can set the aspect ratio of the equation to be the
same as the aspect ratio as the plot.

``` r

mu <- 50
sigma <- 10
ratio <- (4 * sigma)  / dnorm(mu, mu, sigma)

ggplot() +
  coord_fixed(ratio = ratio) +
  theme_classic(base_family = "Roboto Condensed") +
  theme(axis.line = element_blank(), axis.title.x = element_markdown()) +
  stat_function(
    fun = \(x) dnorm(x, mean = mu, sd = sigma),
    geom = "area",
    n = 1000,
    fill = "dodgerblue",
    alpha = 0.5
  ) +
  scale_x_continuous(NULL,
                     breaks = mu + seq(-4 * sigma, 4 * sigma, sigma), 
                     limits = mu + c(-4 * sigma, 4 * sigma)) +
  scale_y_continuous(
    NULL,
    breaks = NULL,
    limits = c(0, dnorm(mu, mu, sigma)),
    expand = expansion()
  ) +
  ob_latex(
    r"(f(x) =
    \frac{1}{\sigma\sqrt{2\pi}}
    e^{-\frac{1}{2}
    \left(\frac{x-\mu}{\sigma}\right)^2})",
    width = sigma * 3,
    aspect_ratio = ratio,
    border = 1,
    filename = "zscore",
    density = 600
  ) |>
  place(ob_point(mu + sigma * 0.7, dnorm(mu + sigma * 0.7, mu, sigma)), 
        where = "right", 
        sep = 3) + 
  ob_label(label = paste0("*&mu;* = ", mu), 
           ob_point(mu, 0), 
           vjust = 0,
           fill = NA,
           color = "gray30") +
  connect(
    {p_mu <- ob_point(x = mu, y = dnorm(mu + sigma, mu, sigma))},
    {p_sigma <- p_mu + ob_point(sigma, 0)},
    label = ob_label(
      paste0("*&sigma;* = ", sigma),
      fill = NA,
      vjust = 0,
      color = "gray30"
    )
  )
```

![](equations_files/figure-html/fig-normal-1.svg)

Figure 3: Normal distribution’s probability density function

Alternatively, the density can be drawn with
[`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md),
which sets the curve’s height in plot units. The plot then keeps its 1:1
aspect ratio, so the equation needs no `aspect_ratio`. The `@area()`
function shades the region under the curve, and `@point_at()` gives
points on the curve without computing
[`dnorm()`](https://rdrr.io/r/stats/Normal.html) by hand.

``` r

nd <- ob_function(
  \(x) dnorm(x, mean = mu, sd = sigma),
  xlim = mu + c(-4, 4) * sigma,
  height = 4 * sigma
)

ggplot() +
  coord_equal() +
  theme_classic(base_family = "Roboto Condensed") +
  theme(axis.line = element_blank()) +
  nd@area(fill = "dodgerblue", alpha = 0.5) +
  scale_x_continuous(NULL,
                     breaks = mu + seq(-4 * sigma, 4 * sigma, sigma),
                     limits = mu + c(-4 * sigma, 4 * sigma)) +
  scale_y_continuous(NULL, breaks = NULL, expand = expansion()) +
  ob_latex(
    r"(f(x) =
    \frac{1}{\sigma\sqrt{2\pi}}
    e^{-\frac{1}{2}
    \left(\frac{x-\mu}{\sigma}\right)^2})",
    width = sigma * 3,
    border = 1,
    filename = "zscore_function",
    density = 600
  ) |>
  place(nd@point_at(mu + sigma * 0.7), where = "right", sep = 3) +
  ob_label(label = paste0("*&mu;* = ", mu),
           ob_point(mu, 0),
           vjust = 0,
           fill = NA,
           color = "gray30") +
  connect(
    {p_mu <- ob_point(mu, nd@point_at(mu + sigma)@y)},
    {p_sigma <- nd@point_at(mu + sigma)},
    label = ob_label(
      paste0("*&sigma;* = ", sigma),
      fill = NA,
      vjust = 0,
      color = "gray30"
    )
  )
```

![](equations_files/figure-html/fig-normalfunction-1.svg)

Figure 4: The same density drawn with
[`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md),
in a plot with a 1:1 aspect ratio

## Text Color and Background Fill Color

The text color is black by default. It can be set to any color via the
`color` property.

The background color of the LaTeX expression will be white by default.
If the LaTeX expression is placed inside an object with a filled
background, you might want to give the expression the same background
fill color.

``` r

ggdiagram() +
  ob_circle(fill = "dodgerblue4", color = NA) +
  ob_latex(
    "A+B+C=D",
    center = ob_point(),
    color = "white",
    fill = "dodgerblue4",
    density = 900,
    width = 1.5
  )
```

![](equations_files/figure-html/fig-color-1.svg)

Figure 5: Altering the text color and background fill color.

Of course, you can always manipulate text color via LaTeX.

``` r

ggdiagram() +
  ob_circle() +
  ob_latex("Y={\\color[HTML]{CD69C9} X_1^2} + {\\color[HTML]{228B22} X_2^2}")
```

![](equations_files/figure-html/fig-textcolor-1.svg)

Figure 6: Latex Colors

As a convenience, the `latex_color` function will surround the
expression with the right LaTeX expression to change the color.

``` r

ggdiagram() +
  ob_circle() +
  ob_latex(paste0("Y=", 
                  latex_color("X_1^2", color = "orchid3"),
                  "+",
                  latex_color("X_2^2", color = "forestgreen")))
```

![](equations_files/figure-html/fig-latexcolor-1.svg)

Figure 7: Using `latex_color` to alter text color in LaTeX expressions.

## Rotation

The LaTeX expression can be rotated by setting the `angle` property.

``` r

ggdiagram(theme_function = ggplot2::theme_minimal, font_size = 20) +
  {s <- connect(ob_point(), ob_point(3,4))} +
  ob_latex("\\left\\lVert\\vec{x}\\right\\rVert=5", 
           center = s@midpoint(), 
           height = 0.35,
           density = 900,
           angle = s@line@angle, 
           vjust = -0.1) + 
  ob_latex(
    paste0("\\vec{x}=", s@p2@auto_label),
    vjust = 1.2,
    hjust = 1.3,
    center = s@p2,
    height = 0.3,
    density = 600
  )
```

![](equations_files/figure-html/fig-rotated-1.svg)

Figure 8: Rotated equation

## Annotating terms

Terms of an equation can be pointed to and labeled, as the LaTeX package
annotate-equations does. Write each term as
`\eqmark[color]{name}{term}`: the color (an R color such as `"#A41E35"`,
or an xcolor name) is optional, and the name is how the term is found
afterward. The equation’s `@marks` property is a rectangle around each
marked term, with the name as its `id`, so a label can be placed beside
it and connected to it like any other shape.

``` r

eq <- ob_latex(
  paste0(
    r"(\eqmark[#A41E35]{obs}{X_i} = )",
    r"(\eqmark[#2B748E]{true}{T_i} + \eqmark[#AD7422]{err}{E_i})"
  ),
  width = 5,
  filename = "annotated",
  density = 900 
)
mk <- eq@marks
# above the first and last terms, below the middle one
side <- c(1, -1, 1)
tips <- bind(c(mk["obs"]@north, mk["true"]@south, mk["err"]@north))
starts <- tips + ob_point(0, side * .5)
ggdiagram(font_family = my_font, font_size = 16) +
  eq +
  ob_label(
    c("Observed score", "True score", "Error"),
    center = starts + ob_point(0, side * 0.1),
    color = c("#A41E35", "#2B748E", "#AD7422")
  ) +
  connect(
    starts,
    tips,
    color = c("#A41E35", "#2B748E", "#AD7422"),
    resect = 2
  )
```

![The equation X sub i equals T sub i plus E sub i, with X in red, T in
blue, and E in gold. Arrows point to X and E from labels above (Observed
score, Error) and to T from a label below (True
score).](equations_files/figure-html/fig-annotated-1.svg)

Figure 9: An equation with its terms labeled

A marked term keeps the math style where it stands, so a term in the
numerator of a displayed fraction stays full size, and `\eqmark` also
works in text (with `math_mode = FALSE`). The rectangles follow the
equation when it is moved with
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
resized, or turned with `angle`. Marks are read from the files LaTeX
writes, with the LaTeX package zref, which TinyTeX installs when it is
first needed.

## Image quality

The default density for `ob_latex` images is 300 dots per inch. If a
small expression is displayed as a large image, it will appear
pixelated.

``` r

ggdiagram() +
  ob_circle(radius = 1) +
  ob_latex("X_i^2", 
           width = 1.25)
```

![](equations_files/figure-html/fig-pixelated300-1.svg)

Figure 10: A latex expression with poor image quality

Setting the density to a higher value will usually create a better
image.

``` r

ggdiagram() +
  ob_circle(radius = 1) +
  ob_latex("X_i^2", 
           width = 1.25,
           density = 900)
```

![](equations_files/figure-html/fig-pixelated900-1.svg)

Figure 11: A latex expression with better image quality

Higher densities are not always better, however. In addition to using
more memory and rendering more slowly, images with very high densities
will sometimes appear blurry or pixelated.

## How does `ob_latex` work?

The `ob_latex` function works through these steps:

1.  Create a .tex file with content based on the LaTeX [standalone
    package](https://ctan.org/pkg/standalone).
2.  Create a .pdf file via the
    [`tinytex::xelatex`](https://rdrr.io/pkg/tinytex/man/latexmk.html)
    function, if tinytex is available. Otherwise, use xelatex via a
    shell command.
3.  Import the .pdf file as a raster bitmap via the
    [`magick::image_read_pdf`](https://docs.ropensci.org/magick/reference/editing.html)
    function.
4.  Store the raster bitmap in the `ob_latex@image` slot.

When rendered in ggplot2, the bitmap is displayed via
[`ggplot2::annotation_raster`](https://ggplot2.tidyverse.org/reference/annotation_raster.html).

## The xdvir Package: A Cool Alternative to `ob_latex`

If you want the best image quality possible for a LaTeX snippet in a
ggplot2 plot, then give the
[xdvir](https://cran.r-project.org/package=xdvir) package a try. It can
put LaTeX in plot titles, subtitles, and captions, as well as anywhere
on the plot. It gets the typography right as well.

Of course, you can use ggdiagram functions to place LaTeX snippets but
use xdvir functions to render them. Every ggdiagram point has a
`@tibble` property, which is a data frame with `x` and `y` columns. That
is all that
[`xdvir::geom_latex`](https://rdrr.io/pkg/xdvir/man/geom_latex.html)
needs to know where to put a label.

Here is the variance symbol from [Figure 1](#fig-latent) again, this
time rendered by xdvir:

``` r

ggdiagram(font_family = "Roboto Condensed") +
  {l <- ob_circle(label = ob_label("*e*", size = 48))} +
  {lv <- ob_variance(l)} +
  {bg <- ob_circle(lv@midpoint(), 
                   radius = 0.28, 
                   fill = "white", 
                   color = NA)} +
  xdvir::geom_latex(
    aes(x, y, label = r"($\sigma_e^2$)"),
    data = bg@center@tibble,
    size = 24 / .pt
  )
#> tlmgr update --all --self
```

![A circle labeled e with a curved, double-headed variance arrow above
it. The symbol sigma sub e squared sits in a gap at the top of the
arrow.](equations_files/figure-html/fig-xdvirlatent-1.svg)

Figure 12: Latent variable with variance rendered by xdvir

Some things work differently than they do in `ob_latex`:

- The label is ordinary LaTeX text, so math needs dollar signs around
  it.
- The size is a font size, not a width in the plot’s units. As in
  `geom_text`, `size` is in millimeters, so divide points by `.pt`. The
  text stays the same size when the figure’s dimensions change, but the
  shapes around it do not.
- The label has no background fill. Here, a white circle with no outline
  hides the arrow behind the symbol.
- ggplot2 does not make room for the text, so a label near the edge of
  the plot can be cut off. The white circle helps here, too, because
  ggplot2 does make room for shapes.

To place several labels at once, start with an object that has several
points, and then add a column of LaTeX snippets to its tibble. Here, the
midpoints of three arrows give the positions of three loadings:

``` r

latent <- ob_circle(label = ob_label("*&eta;*", size = 36))
observed <- ob_rectangle(
  center = ob_point(c(-3, 0, 3), -4),
  width = 1.6,
  height = 1.6,
  label = ob_label(paste0("*y*~", 1:3, "~"), size = 24)
)
loadings <- connect(latent, observed, resect = 2)
bg <- ob_circle(loadings@midpoint(), 
                radius = 0.42, 
                fill = "white", 
                color = NA)
d_loadings <- bg@center@tibble |>
  mutate(tex = paste0("$\\lambda_", 1:3, "$"))

ggdiagram(font_family = "Roboto Condensed") +
  latent +
  observed +
  loadings +
  bg +
  xdvir::geom_latex(
    aes(x, y, label = tex), 
    data = d_loadings, 
    size = 24 / .pt
  )
```

![A circle labeled eta with arrows to three squares labeled y1, y2, and
y3. The arrows are labeled lambda 1, lambda 2, and lambda 3 at their
midpoints.](equations_files/figure-html/fig-xdvirloadings-1.svg)

Figure 13: Several xdvir labels placed at the midpoints of arrows

To rotate a label, set `angle` to a number of degrees, which any
ggdiagram angle gives with `@degree`. As in `geom_text`, `hjust` and
`vjust` move the label relative to its point:

``` r

s <- connect(ob_point(), ob_point(3, 4))

ggdiagram(theme_function = ggplot2::theme_minimal, font_size = 20) +
  s +
  xdvir::geom_latex(
    aes(x, y, label = r"($\left\lVert\vec{x}\right\rVert=5$)"),
    data = s@midpoint()@tibble,
    angle = s@line@angle@degree,
    vjust = -0.5,
    size = 24 / .pt
  )
```

![An arrow from the origin to the point (3, 4). An equation saying that
the length of vector x is 5 runs along the arrow, just above
it.](equations_files/figure-html/fig-xdvirrotated-1.svg)

Figure 14: An xdvir label rotated to match a segment

By default, xdvir runs LaTeX separately for each label every time the
plot is drawn, which can take several seconds per label. If a diagram
has many equations, `ob_latex` might be more convenient while you are
still working on it.
