# Ellipses

An ellipse is a circle stretched in one direction. In diagrams, ellipses
hold labels that are wider than they are tall, and *superellipses*,
which bulge toward the corners of a rectangle, make boxes with smoothly
rounded corners. Everything in the
[circles](https://wjschne.github.io/ggdiagram/articles/circles.md)
article works for ellipses too: points on the edge, placing, fitting,
and connecting.

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md)
article, the plots keep a grid:

``` r

library(ggdiagram)
library(ggplot2)

bp <- ggdiagram(font_family = my_font, 
                font_size = 16, 
                theme_function = theme_minimal) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Making ellipses

An ellipse is set by its center and two radii: *a*, the distance from
the center to the edge along the ellipse’s own *x*-axis, and *b*, the
distance along its own *y*-axis.

``` math
\left(\frac{x-c_x}{a}\right)^2+\left(\frac{y-c_y}{b}\right)^2=1
```

``` r

e1 <- ob_ellipse(center = ob_point(0, 0), a = 3, b = 2)

bp +
  e1 +
  e1@center +
  ob_segment(
    e1@center,
    bind(c(e1@east, e1@north)),
    color = c("#A41E35", "#2B748E"),
    label = paste0(c("*a* = ", "*b* = "), c(e1@a, e1@b)),
    label_sloped = FALSE
  )
```

![An ellipse centered on the origin, 6 units wide and 4 tall, with
segments from the center to its right and top edges labeled a = 3 and b
= 2.](ellipses_files/figure-html/fig-ab-1.png)

Figure 1: An ellipse with *a* = 3 and *b* = 2

`angle` turns an ellipse about its center. A number is taken as degrees;
[`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
[`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
and
[`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
also work:

``` r

bp +
  ob_ellipse(a = 3, b = 2, angle = 30)
```

![An ellipse 6 units wide and 4 tall, tilted up 30 degrees to the
right.](ellipses_files/figure-html/fig-angle-1.png)

Figure 2: An ellipse turned 30°

To turn an ellipse about some other point, use
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
with `origin`, as described in the
[Transformations](https://wjschne.github.io/ggdiagram/articles/transformations.md)
article.

## Points on an ellipse

As with circles, `@point_at()` finds the point on the edge at an angle
from the center, and named directions such as `"northeast"` work too.
The angle is a true angle, so the point lies on the line from the center
at that angle:

``` r

theta <- degree(60)
p60 <- e1@point_at(theta)

bp +
  e1 +
  ob_segment(e1@center, p60) +
  ob_arc(radius = 0.8, end = theta, label = theta) +
  p60@label(plot_point = TRUE, polar_just = ob_polar(theta, 1.5))
```

![An ellipse with a segment from its center to the point on its edge at
60 degrees; an arc near the center marks the
angle.](ellipses_files/figure-html/fig-pointat-1.png)

Figure 3: The point on an ellipse at 60°

Ellipses are often described by the parametric equations
$`x = a\cos(t)`$ and $`y = b\sin(t)`$. The parameter *t* looks like an
angle but is not the angle of the point from the center (except at
multiples of 90°). With `definitional = TRUE`, `@point_at()` takes *t*
instead:

``` r

t <- degree(c(30, 60, 120, 150))

bp +
  e1 +
  e1@point_at(t, color = "#A41E35", size = 3) +
  e1@point_at(t, definitional = TRUE, color = "#2B748E", size = 3)
```

![An ellipse with red points at 30, 60, 120, and 150 degrees from its
center and blue points at the same values of t, which lie closer to the
ends of the ellipse.](ellipses_files/figure-html/fig-definitional-1.png)

Figure 4: Points at true angles (red) and at the same values of the
parameter *t* (blue)

`@tangent_at()` gives the
[line](https://wjschne.github.io/ggdiagram/articles/lines.md) that
touches the ellipse at an angle or at a point. Given a point off the
ellipse, it uses the nearest point on the ellipse (its projection):

``` r

q <- ob_point(3, 2.5, color = "#A41E35")

bp +
  e1 +
  q +
  projection(q, e1) +
  e1@tangent_at(q)
```

![An ellipse, a red point outside it at the upper right, the nearest
point on the ellipse to it, and the line that touches the ellipse
there.](ellipses_files/figure-html/fig-tangent-1.png)

Figure 5: The tangent line at the point on an ellipse nearest to another
point

## Foci

An ellipse has two foci, `@focus_1` and `@focus_2`, on its longer axis.
For any point *P* on the ellipse, the distances from *P* to the two foci
add up to the length of the longer axis (here, 2*a* = 6):

``` r

P <- e1@point_at(degree(70))
foci <- bind(c(e1@focus_1, e1@focus_2))

bp +
  e1 +
  ob_segment(foci, P, 
             label = round(distance(foci, P), 2), 
             label_sloped = FALSE) +
  foci@label(c("*F*~1~", "*F*~2~"), plot_point = TRUE, vjust = 1.3) +
  P@label("*P*", plot_point = TRUE, vjust = -0.4)
```

![An ellipse with its two foci marked F1 and F2 on its long axis, and
segments from each focus to a point P on the upper edge, labeled with
their lengths, which add up to
6.](ellipses_files/figure-html/fig-foci-1.png)

Figure 6: The distances from a point on an ellipse to its foci add up to
2*a*

## Superellipses

In a superellipse, the exponent 2 in the equation of an ellipse is
replaced by any positive number, `m1` (and `m2` for the *y* term, which
equals `m1` unless set):

``` math
\left|\frac{x-c_x}{a}\right|^{m_1}+\left|\frac{y-c_y}{b}\right|^{m_2}=1
```

As `m1` grows past 2, the shape fills out toward the corners of a
rectangle. With `m1 = 4` and equal radii, it is a *squircle*; with
higher values, it is a rectangle with smoothly rounded corners, a good
box for a label:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_ellipse(
    x = c(-3, 0, 3),
    a = 1,
    b = 1,
    m1 = c(2, 4, 10),
    fill = "#DEEFEC",
    color = "#2B748E",
    label = paste0("*m*~1~ = ", c(2, 4, 10))
  )
```

![Three shapes in a row, each 2 units wide and 2 tall; the first is a
circle, the second a rounded square, and the third a square with small
rounded corners.](ellipses_files/figure-html/fig-super-1.png)

Figure 7: Superellipses with *m*₁ = 2 (an ellipse), 4, and 10

Values of `m1` below 2 pinch the shape toward a diamond.

## Fitting an ellipse around other shapes

With `fit`, an ellipse is drawn around other shapes. It keeps the
proportions of their bounding box, grown by `fit_sep` (0.25 by default)
on every side, and passes through its corners. A superellipse does the
same, so the higher its `m1`, the closer it hugs the shapes:

``` r

x <- ob_rectangle(
  ob_point(c(-1.5, 0, 1.5), c(0, 0.5, 0)),
  width = 1,
  height = 0.75
)

bp +
  x +
  ob_rectangle(fit = x, linetype = "dashed", color = "gray60") +
  ob_ellipse(fit = x, color = "gray40") +
  ob_ellipse(fit = x, m1 = 4, color = "#2B748E") +
  ob_ellipse(fit = x, m1 = 10, color = "#A41E35")
```

![Three small rectangles in a row, the middle one a little higher,
inside a dashed bounding box; an ellipse passes through the box's
corners, and two superellipses hug the box more
closely.](ellipses_files/figure-html/fig-fit-1.png)

Figure 8: An ellipse (gray) and superellipses with *m*₁ = 4 (blue) and
10 (red) fitted around three rectangles; the dashed rectangle is their
bounding box, grown by `fit_sep`

## Placing and connecting ellipses

[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
work as they do for circles. With ellipses, `sep` in
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) is
the gap along the line between the two centers, which is not always the
shortest gap between the edges:

``` r

theta <- degree(30)
e2 <- ob_ellipse(ob_point(-2, -1.5), a = 1.5, b = 1)
e3 <- ob_ellipse(a = 0.8, b = 1.5) |>
  place(e2, where = theta, sep = 2)

bp +
  e2 +
  e3 +
  ob_segment(e2@center, e3@center, color = "gray70") +
  connect(e2, e3, linetype = "dashed", label = 2) +
  ob_arc(e2@center, radius = 0.6, end = theta, label = theta)
```

![A wide ellipse at the lower left and a tall ellipse at the upper
right; a dashed arrow labeled 2 runs between their edges along the line
joining their centers, which rises at 30
degrees.](ellipses_files/figure-html/fig-place-1.png)

Figure 9: An ellipse placed at 30° from another, 2 units from its edge
along the line between their centers

Several shapes can be placed at once. Here 12 superellipses are placed
around a central one and connected to it:

``` r

k <- 12
fills <- hsv(
  h = seq(0, 1 - 1 / k, length.out = k), 
  s = 0.4, 
  v = 0.6)

e0 <- ob_ellipse(
  m1 = 8,
  fill = "gray20",
  color = NA,
  label = ob_label("*e*~0~", color = "white", fill = NA, size = 28)
)
ring <- ob_ellipse(
  a = 0.4,
  b = 0.4,
  m1 = 8,
  fill = fills,
  color = NA,
  label = ob_label(paste0("*e*~", seq(k), "~"), color = "white", fill = NA)
) |>
  place(e0, where = degree(seq(0, 330, 30)), sep = 2)

ggdiagram(font_family = my_font, font_size = 16) +
  e0 +
  ring +
  connect(e0, ring, resect = 2, color = "black")
```

![A dark rounded square labeled e0 in the center, with twelve smaller
rounded squares in shades of the same few colors around it, labeled e1
to e12, each joined to the center by an
arrow.](ellipses_files/figure-html/fig-many-1.png)

Figure 10: Twelve superellipses placed around a central one and
connected to it
