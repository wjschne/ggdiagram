# ob_latex class

make a latex equation

## Usage

``` r
ob_latex(
  tex = character(0),
  center = ob_point(0, 0),
  width = numeric(0),
  height = numeric(0),
  hjust = 0.5,
  vjust = 0.5,
  angle = 0,
  aspect_ratio = 1,
  border = numeric(0),
  family = character(0),
  math_mode = TRUE,
  filename = character(0),
  color = character(0),
  fill = "white",
  density = 300,
  latex_packages = character(0),
  preamble = character(0),
  force_recompile = TRUE,
  delete_files = TRUE,
  id = character(0)
)
```

## Arguments

- tex:

  LaTeX equation. Terms may be marked with `\eqmark[color]{name}{term}`
  (see Marked terms).

- center:

  An
  [ob_point](https://wjschne.github.io/ggdiagram/reference/ob_point.md)

- width:

  width (specify width or height but not both)

- height:

  height (specify width or height but not both)

- hjust:

  horizontal adjustment. 0 means left justified, 1 means right
  justified, 0.5 means centered

- vjust:

  vertical justification. 0 means bottom aligned, 1 means top aligned,
  0.5 means vertically centered

- angle:

  angle of text

- aspect_ratio:

  alters the aspect ratio of the image

- border:

  border space (in points) around image

- family:

  font family (installed on system) of plain text. If not given, Arial
  where it is installed, and LaTeX's default font elsewhere (e.g., on
  Linux without Arial).

- math_mode:

  include dollar signs automatically. Set to `FALSE` when the latex
  command is not in math mode

- filename:

  bare file name without extension (e.g., `myequation`)

- color:

  set color of equation text

- fill:

  set color of background rectangle

- density:

  image quality (dots per inch)

- latex_packages:

  load latex packages

- preamble:

  additional latex commands to load in preamble

- force_recompile:

  Will re-run xelatex even if .pdf file exists already

- delete_files:

  Delete .tex and .pdf files after image is generated.

- id:

  character string to identify object

## Value

ob_latex object

## Marked terms

Terms written as `\eqmark[color]{name}{term}` in `tex` can be labeled or
pointed to, as the LaTeX package annotate-equations does. `color` is
optional: an R color (e.g., `red` or `#A41E35`) or an xcolor name. The
term keeps the math style where it stands (e.g., in the numerator of a
displayed fraction), and `\eqmark` also works outside math (with
`math_mode = FALSE`). Each `name` should be unique among the equations
of one `ob_latex`. After the equation is made, `@marks` gives a
rectangle around each marked term (with `name` as its `id`), so that
labels can be placed beside it and connected to it, e.g., with
`connect(p, eq@marks["err"]@north)` from a point `p` beside a label. The
rectangles follow the equation when it is moved, resized, or turned.
Marks need the LaTeX package zref (included in TinyTeX).

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@rectangle`:

  gets or sets rectangle that contains the image. *Settable.*

- `@image`:

  raster bitmap. *Settable.*

- `@marks`:

  an
  [ob_rectangle](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)
  around each term marked with `\eqmark` (with its name as `id`), in
  diagram coordinates, turned with the equation; `NULL` when no term is
  marked

- `@mark_boxes`:

  a data frame of the marked terms, as LaTeX placed them: `equation`
  (which equation of the object), `id` (the name), and `x`, `y`,
  `width`, and `height` of each term's box, as fractions of its
  equation's image from the lower-left corner. `@marks` is computed from
  it.

## Examples

``` r
# \donttest{
# Needs LaTeX (e.g., from tinytex::install_tinytex()). ob_latex() writes
# files to the working directory, so use a temporary one.
if (tinytex::is_tinytex() || nzchar(Sys.which("xelatex"))) {
  old <- setwd(tempdir())
  eq <- ob_latex("x^2 + y^2 = r^2", width = 2)
  # a marked term, labeled below and connected to its box
  eq2 <- ob_latex(
    "X = T + \\eqmark[red]{err}{E}",
    center = ob_point(0, -3),
    width = 2
  )
  setwd(old)
  err <- eq2@marks["err"]
  lb <- ob_label("Error", center = err@south + ob_point(0, -1.2), color = "red")
  ggdiagram() +
    ob_circle(radius = 2) +
    eq +
    eq2 +
    lb +
    connect(err@south + ob_point(0, -0.9), err@south, color = "red", resect = 1)
}
#> tlmgr update --all --self

# }
```
