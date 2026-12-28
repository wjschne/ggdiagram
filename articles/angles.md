# Angles

Angles are everywhere in a diagram: the direction of a point from a
center, how far a shape is turned, where an arc starts and ends, which
side of a shape another is placed on, and how a label is tilted.
ggdiagram keeps angles as `ob_angle` objects, which can be made,
printed, and combined in degrees, radians, or turns, and which take care
of the conversions between them. This article shows how to make angles,
do arithmetic and trigonometry with them, and use them to place things.

## Setup

``` r

library(ggdiagram)
library(ggplot2)

my_colors <- c("#2B748E", "#A41E35", "#AD7422")
```

## Making angles

An angle can be measured in turns (1 turn is one full rotation of a
circle), degrees (1 turn = 360°), or radians (1 turn = 2π = τ).

I like π just fine, but I agree with Michael Hartl’s [Tau
Manifesto](https://tauday.com/tau-manifesto) that we would have been
better off if we had recognized that the number of radians to complete a
full turn of a circle (τ = 2π ≈ 6.283185) is more fundamental than the
number of radians to complete a half turn (π).

|      Turns       |              Radians              |    Degrees    |
|:----------------:|:---------------------------------:|:-------------:|
| $`\frac{1}{12}`$ | $`\frac{\tau}{12}=\frac{\pi}{6}`$ | $`30^\circ`$  |
| $`\frac{1}{8}`$  | $`\frac{\tau}{8}=\frac{\pi}{4}`$  | $`45^\circ`$  |
| $`\frac{1}{6}`$  | $`\frac{\tau}{6}=\frac{\pi}{3}`$  | $`60^\circ`$  |
| $`\frac{1}{4}`$  | $`\frac{\tau}{4}=\frac{\pi}{2}`$  | $`90^\circ`$  |
| $`\frac{1}{3}`$  | $`\frac{\tau}{3}=\frac{2\pi}{3}`$ | $`120^\circ`$ |
| $`\frac{1}{2}`$  |      $`\frac{\tau}{2}=\pi`$       | $`180^\circ`$ |
|      $`1`$       |           $`\tau=2\pi`$           | $`360^\circ`$ |

Code

``` r

theta <- degree(seq(0, 330, 30))
units <- c("turn", "radian", "degree")
r <- c(1, 0.75, 0.5)
ring_fill <- c("#C6DAE1", "#AAC7D2", "#8EB4C3")

ggdiagram(font_family = my_font, font_size = 16) +
  ob_circle(radius = r, fill = ring_fill, color = NA) +
  ob_segment(ob_point(0, 0), ob_polar(theta, 1), linewidth = 0.25) +
  ob_label(
    c(
      as.character(theta, type = "turn"),
      as.character(theta, type = "radian"),
      as.character(theta, type = "degree")
    ),
    center = bind(c(
      ob_polar(theta, r[1] - 0.125),
      ob_polar(theta, r[2] - 0.125),
      ob_polar(theta, r[3] - 0.125)
    )),
    fill = rep(ring_fill, each = length(theta)),
    size = 13
  )
```

![Three nested disks in shades of blue, cut into twelve slices by rays
every 30 degrees. Each ray is labeled with its angle in turns on the
outer ring, in radians on the middle ring, and in degrees on the inner
ring.](angles_files/figure-html/fig-angles-1.png)

Figure 1: The same twelve angles in turns, radians, and degrees

[`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
[`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
and
[`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
each make an angle from a number in their own unit. These are the same
right angle:

``` r

degree(90)
#> [1] "90°"
turn(1 / 4)
#> [1] ".25"
radian(pi / 2)
#> [1] "0.5π"
```

Angles can also be named by the compass (`"north"`, `"southwest"`,
`"east-northeast"`) or by side (`"above"`, `"left"`, `"top right"`):

``` r

degree(c("north", "southwest", "above right"))
#> [1] "90°"  "225°" "45°"
```

Wherever ggdiagram asks for an angle (e.g., the `angle` of a shape, the
`where` of
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), or
the `start` of an arc), it also takes a plain number, read as degrees,
or one of these names.

## Converting between units

An angle prints in the unit it was made in, but `@degree`, `@radian`,
and `@turn` give its size in any unit, as a number:

``` r

a <- degree(270)
a@degree
#> [1] 270
a@radian
#> [1] 4.712389
a@turn
#> [1] 0.75
```

[`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
[`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
and
[`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
convert an angle to their unit:

``` r

radian(a)
#> [1] "1.5π"
turn(a)
#> [1] ".75"
```

For labels, [`as.character()`](https://rdrr.io/r/base/character.html)
writes an angle as text. `type` chooses the unit, and `digits` the
number of decimal places:

``` r

as.character(a)
#> [1] "270°"
as.character(a, type = "radian")
#> [1] "1.5π"
as.character(degree(33.33), digits = 1)
#> [1] "33.3°"
```

## Arithmetic

Angles can be added, subtracted, multiplied, and divided. A number
combined with an angle is read in the angle’s unit:

``` r

degree(30) + degree(60)
#> [1] "90°"
degree(30) + 10
#> [1] "40°"
radian(pi) + 0.5 * pi
#> [1] "1.5π"
turn(0.1) + 0.2
#> [1] ".30"
2 * degree(20)
#> [1] "40°"
```

The function below draws two angles end to end, and their sum.

Code

``` r

draw_sum <- function(a, r = c(0.12, 0.24, 0.36)) {
  start <- degree(c(0, a[1], 0))
  end <- degree(c(a[1], sum(a), sum(a)))
  sizes <- as.character(end - start)
  sizes[3] <- paste0(sizes[1], " + ", sizes[2], " = ", sizes[3])

  ggdiagram(font_family = my_font, font_size = 16) +
    ob_arc(
      radius = r,
      start = start,
      end = end,
      label = ob_label(sizes, color = my_colors),
      arrow_head = arrowhead(),
      length_head = 10,
      linewidth = 0.25,
      color = my_colors
    ) +
    ob_segment(
      ob_point(0, 0),
      ob_polar(degree(c(0, a[1], sum(a))), 1),
      arrow_head = arrowhead(),
      length_head = 5,
      linewidth = 0.75,
      color = my_colors[c(1, 1, 2)]
    )
}
```

``` r

draw_sum(c(30, 60))
```

![Three arrows from a common center, at 0, 30, and 90 degrees. Small
arcs mark the 30-degree angle and the 60-degree angle after it, and a
larger arc marks their sum, labeled 30° + 60° =
90°.](angles_files/figure-html/fig-3060-1.png)

Figure 2: 30° + 60° = 90°

An angle’s size is kept as any number of turns, but it prints as less
than one full turn, so going past 360° starts over at 0°:

``` math
\begin{aligned}
80^\circ + 300^\circ &= 380^\circ\\
&= 380^\circ - 360^\circ\\
&= 20^\circ
\end{aligned}
```

``` r

draw_sum(c(80, 300))
```

![Arrows at 0, 80, and 20 degrees from a common center. An arc marks 80
degrees, a second arc goes on another 300 degrees, past a full turn, and
the outer arc, labeled 80° + 300° = 20°, goes all the way around and
stops at 20 degrees.](angles_files/figure-html/fig-80300-1.png)

Figure 3: 80° + 300° = 380° = 20°

``` r

degree(80) + degree(300)
#> [1] "20°"
```

Below 0°, an angle is negative:

``` r

draw_sum(c(40, -60))
```

![Arrows at 0, 40, and minus 20 degrees from a common center. An arc
marks 40 degrees, a second arc turns back 60 degrees, clockwise, and a
third, labeled 40° + −60° = −20°, turns clockwise from 0 to minus 20
degrees.](angles_files/figure-html/fig-neg-1.png)

Figure 4: 40° − 60° = −20°

``` r

degree(40) - degree(60)
#> [1] "−20°"
```

`@positive` gives the same direction as a positive angle, and
`@negative` as a negative one:

``` r

degree(-20)@positive
#> [1] "340°"
degree(340)@negative
#> [1] "−20°"
```

Angles in different units can be combined. The result has the unit of
the first angle, and dividing one angle by another gives how many times
the second fits in the first:

``` r

degree(30) + radian(pi)
#> [1] "210°"
radian(pi) + degree(30)
#> [1] "1.17π"
degree(90) / degree(30)
#> [1] 3
```

Two angles cannot be multiplied, because the result would not be an
angle. Multiply an angle by a number instead.

## Comparing angles

Angles can be compared whatever their units:

``` r

degree(45) == turn(1 / 8)
#> [1] TRUE
degree(30) < radian(pi / 4)
#> [1] TRUE
```

## Trigonometry

[`cos()`](https://rdrr.io/r/base/Trig.html),
[`sin()`](https://rdrr.io/r/base/Trig.html), and
[`tan()`](https://rdrr.io/r/base/Trig.html) take angles in any unit:

``` r

theta <- degree(60)
cos(theta)
#> [1] 0.5
sin(theta)
#> [1] 0.8660254
tan(theta)
#> [1] 1.732051
```

Code

``` r

o <- ob_point(0, 0)
p <- ob_polar(theta, 1)
trig_colors <- c(
  "#A41E35",
  "#2B748E",
  "#AD7422",
  "#5B6236",
  "#9E9597",
  "#000000"
)
trig_label <- \(fn, value) paste0(fn, "(", theta, ") = ", round(value, 2))

ggdiagram(font_family = my_font, font_size = 14) +
  ob_circle(color = "gray") +
  ob_line(intercept = 0, color = "gray", linewidth = 0.25) +
  ob_line(xintercept = 0, color = "gray", linewidth = 0.25) +
  ob_arc(end = theta, radius = 0.25, label = theta, linewidth = 0.2) +
  connect(o, p, label = "*r* = 1", resect_head = 1) +
  ob_segment(
    ob_point(cos(theta), 0),
    p,
    label = trig_label("sin", sin(theta)),
    color = trig_colors[1]
  ) +
  ob_segment(
    ob_point(0, sin(theta)),
    p,
    label = ob_label(trig_label("cos", cos(theta)), vjust = 1),
    color = trig_colors[2]
  ) +
  ob_segment(
    p,
    p + ob_polar(theta - 90, tan(theta)),
    label = trig_label("tan", tan(theta)),
    color = trig_colors[3]
  ) +
  ob_segment(
    p + ob_polar(theta + 90, 1 / tan(theta)),
    p,
    label = trig_label("cot", 1 / tan(theta)),
    color = trig_colors[4]
  ) +
  ob_segment(
    o,
    ob_point(1 / cos(theta), 0),
    label = ob_label(trig_label("sec", 1 / cos(theta)), vjust = 1),
    color = trig_colors[5]
  ) +
  ob_segment(
    o,
    ob_point(0, 1 / sin(theta)),
    label = trig_label("csc", 1 / sin(theta)),
    color = trig_colors[6]
  )
```

![A unit circle with gray axes and a radius at 60 degrees, labeled r
= 1. Colored segments show the six trigonometric functions: sine, the
vertical drop from the end of the radius to the x-axis; cosine, the
horizontal run from the y-axis to that point; tangent and cotangent, the
two parts of the tangent line there; and secant and cosecant, where the
tangent line crosses the x- and
y-axes.](angles_files/figure-html/fig-trig-1.png)

Figure 5: Trigonometric functions of 60° on a unit circle

Two things make angles easier than numbers here. Units are converted for
you, so `sin(degree(30))` needs no `* pi / 180`. And the functions are
exact where it matters: they use
[`cospi()`](https://rdrr.io/r/base/Trig.html),
[`sinpi()`](https://rdrr.io/r/base/Trig.html), and
[`tanpi()`](https://rdrr.io/r/base/Trig.html), so a half turn gives
exactly 0, where `tan(pi)` is slightly off:

``` r

tan(pi)
#> [1] -1.224647e-16
tan(radian(pi))
#> [1] 0
```

## Angles in diagrams

[`ob_polar()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
makes a point from an angle and a distance from the origin, and a
point’s `@theta` is its angle from the origin:

``` r

ob_polar(degree(30), r = 2)
#> ── <ob_polar> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1  1.73     1
ob_point(1, 1)@theta
#> [1] "0.25π"
```

Text turned by more than a quarter turn reads upside down. `@upright`
turns such angles by a half turn, so text set at them is never upside
down. Here each label is turned to lie along its ray:

``` r

rays <- degree(seq(0, 330, 30))
ggdiagram(font_family = my_font, font_size = 16) +
  ob_segment(ob_point(0, 0), ob_polar(rays, 1), color = my_colors[1]) +
  ob_label(
    as.character(rays),
    center = ob_polar(rays, 1.2),
    angle = rays@upright,
    color = my_colors[2]
  )
```

![Twelve rays from a center, every 30 degrees, each with a label lying
along it, such as 30° and 150°. No label is upside
down.](angles_files/figure-html/fig-upright-1.png)

Figure 6: Labels turned along rays with `@upright`

Shapes take angles too: the `angle` of a rectangle, ellipse, or regular
polygon turns it, an arc runs from `start` to `end`,
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) puts
one shape beside another in the direction `where`, and
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
turns any shape about a point. See the
[arcs](https://wjschne.github.io/ggdiagram/articles/arcwedges.md) and
[transformations](https://wjschne.github.io/ggdiagram/articles/transformations.md)
articles.

## The number inside an angle

An `ob_angle` is a number of turns, with a unit for printing. `@degree`
and the other unit properties give the size within one turn, while
[`c()`](https://rdrr.io/r/base/c.html) and
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) give the turns as
stored, which can be more than one:

``` r

theta <- degree(c(0, 180, 360, 720))
theta@degree
#> [1]   0 180   0   0
c(theta)
#> [1] 0.0 0.5 1.0 2.0
```
