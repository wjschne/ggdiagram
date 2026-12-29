# Return or set the default size of arrowheads

`arrowhead_length()` returns the size that arrows are drawn with when
`arrowhead_length` is not given (as an argument or in a style), and
`set_default_arrowhead_length()` changes it for the current R session,
by setting the option `ggdiagram.arrowhead_length` (see
[ggdiagram_options](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md)).
It is 7 unless changed. Objects keep the size they were made with, so
set it before making them. Smaller arrowheads fit tight curves, such as
the loops of small variances, better.

## Usage

``` r
arrowhead_length()

set_default_arrowhead_length(length = NULL)
```

## Arguments

- length:

  the size of arrowheads: a number, relative to the width of the line,
  or a [`grid::unit()`](https://rdrr.io/r/grid/unit.html) for an
  absolute size. `NULL` restores 7.

## Value

`arrowhead_length()` returns the default size;
`set_default_arrowhead_length()` returns the previous default,
invisibly, so that it can be restored

## Details

Arrows too short for their arrowheads are drawn with smaller arrowheads
and fins, so that they are not left out. So are arrows with corners
(e.g., `connect(route = "vhv")`) whose last leg is shorter than the
arrowhead, so that the head stays on that leg. Only those arrows change,
and how much depends on the size of the figure. Arrows that still do not
fit (e.g., because `resect` leaves no room) are left out with a warning.
To leave short arrows out instead of shrinking their heads, set
`options(ggdiagram.shrink_arrowheads = FALSE)`.

## See also

[`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md)
to change the arrowhead's shape

## Examples

``` r
arrowhead_length()
#> [1] 7
old <- set_default_arrowhead_length(5)
ggdiagram() + connect(ob_circle(), ob_circle(ob_point(3, 0)))

# restore the previous default
set_default_arrowhead_length(old)
```
