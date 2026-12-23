# Wavy, zigzag, and coiled lines

Lines that wave along their course, as in TikZ's
`decorations.pathmorphing` library. Give one to the `distort` property
of segments, arcs, paths, Bézier curves, and functions, to
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
or to
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md).

## Usage

``` r
wave_snake(length = 4, width = 1.5, lead = 1)

wave_zigzag(length = 3, width = 2, lead = 1)

wave_coil(length = 1.5, width = 3, lead = 1)
```

## Arguments

- length:

  The length of each wave along the line, in mm

- width:

  The height of the waves from side to side, in mm

- lead:

  The length of the straight part at each end of the line, in mm. At an
  arrowhead, it is measured from the back of the arrowhead.

## Value

A character string that describes the wave, to give to the `distort`
property of a line

## Details

- `wave_snake()` makes a smooth wave.

- `wave_zigzag()` makes a zigzag.

- `wave_coil()` makes a coil (e.g., a spring).

The name of a wave is the same as the wave with its defaults:
`distort = "coil"` is `distort = wave_coil()`.

Sizes are in mm, so waves look the same however the plot is scaled. The
waves are stretched or squeezed a little, so that a whole number of them
fits on the line. A line too short for one wave is drawn straight.

A sloped label above or below a wavy segment is moved clear of the
waves.

The names of ggarrow's distortions, `"sinewave"`, `"sawtooth"`, and
`"squarewave"`, also work. They have one size, and no straight part at
an arrowhead.

## Examples

``` r
ggdiagram() +
  ob_segment(
    ob_point(0, 3:1),
    ob_point(4, 3:1),
    arrow_head = arrowhead(),
    distort = c("snake", "zigzag", wave_coil(width = 4, lead = 5))
  )
```
