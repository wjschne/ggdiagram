# ob_group class

Several shapes that act as one. A group is moved, turned, resized,
placed, connected, and styled as a single object, and keeps its members
in the order they are drawn.

## Usage

``` r
ob_group(..., fit_sep = 0, style = S7::class_missing, id = character(0))
```

## Arguments

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  the members: shapes, connectors, labels, points, other groups, or
  lists of them. Named arguments are style properties (see
  [`ob_style`](https://wjschne.github.io/ggdiagram/reference/ob_style.md))
  for members that do not set them.

- fit_sep:

  padding between the members and the frame

- style:

  an
  [`ob_style`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  for members that do not set its properties

- id:

  character string to identify the group

## Value

An object of class `ob_group`

## Slots

- `angle`:

  The turn of the group in degrees. *Settable*; the group turns around
  its center.

- `bounding_box`:

  A rectangle around all members, square with the axes.

- `center`:

  The center of the frame. *Settable*; the group moves.

- `east,north,northeast,northwest,south,southeast,southwest,west`:

  Points on the frame.

- `frame`:

  The shape that the group is placed and connected by.

- `height,width`:

  The size of the frame before it is turned.

- `length`:

  The number of groups (1).

- `members`:

  A list of the members. *Settable.*

- `point_at`:

  A function that finds the point on the frame at an angle.

- `style`:

  The styles of the members, one value where they agree. *Settable.*

## The frame

A group is placed and connected by its frame, the box around its
members. The frame turns with the group. If one member fills the box by
itself (e.g., a card or a cloud drawn behind the others), that member is
the frame, so that connectors stop at its edge. A label counts as its
center, because the size of text is not known until it is drawn.

A connector in the group moves with it. A connector drawn from outside
the group to it, or to one of its members, does not follow when the
group is moved later, so move the group first.

## Members

`g["a"]` is the member with the `id` `"a"`, also when it is one shape of
a member with several, or is in a group in the group. `g[1]` is the
first member. Members are replaced the same way (e.g.,
`g["a"]@fill <- "red"`). `unbind(g)` gives a list of the members.
[`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) keeps
groups whole and returns an
[`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md).

## Styles

Styles given to `ob_group()` are defaults: they apply to members that do
not set them. Black lines and rectangles without a fill count as not
set, because objects are made that way. An arrowhead always counts as
set. A style set later (e.g., `g@color <- "red"` or
`g@style <- ob_style(color = "red")`) replaces the style of every member
that takes it, connectors included. Fills are not given to open curves
or to labels without a fill.

## See also

[`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md),
which holds shapes without acting as one, and the `fit` argument of
[`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
which draws a box around shapes

## Examples

``` r
box <- redefault(ob_rectangle, width = 1.8, height = 0.9)
nurse <- box(label = "Nurse", id = "nurse")
doctor <- box(y = -1.8, label = "Doctor", id = "doctor")
clinic <- ob_group(nurse, doctor, connect(nurse, doctor, resect = 2))

# A copy of the group, with another label and other colors
lab <- place(clinic, clinic, "right", sep = 2)
lab["doctor"]@label <- "Chemist"
lab@color <- "firebrick"

ggdiagram() + clinic + lab + connect(clinic, lab, resect = 2)


# Turned and resized as one
ggdiagram() + rotate(clinic, 30) + rescale(nudge(clinic, 8, 0), 0.5)


# A card behind the others is the group's frame
card <- ob_rectangle(fit = clinic, fit_sep = 0.4, fill = "gray90", color = NA)
unit <- ob_group(card, clinic)
ggdiagram() + unit + connect(unit, ob_point(5, -0.9), resect = 2)
```
