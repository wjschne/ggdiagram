# Options of ggdiagram

Options change ggdiagram's defaults, so that a preference is stated once
rather than in every diagram.

## Details

Set them with [`options()`](https://rdrr.io/r/base/options.html), best
at the top of a script or document (after
[`library(ggdiagram)`](https://github.com/wjschne/ggdiagram)), where
anyone who runs it gets the same diagrams:

    options(
      ggdiagram.font_family = "serif",
      ggdiagram.residuals = "lisrel"
    )

Options set in an `.Rprofile` file apply to every session on that
computer only. Whatever is given in the code (an argument, or a style)
is used instead of an option. Objects keep the defaults they were made
with, so set options before making them. `NULL` restores ggdiagram's
default (e.g., `options(ggdiagram.font_size = NULL)`).

|  |  |  |
|----|----|----|
| Option | Sets | Default |
| `ggdiagram.font_family` | the font of [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `"sans"` |
| `ggdiagram.font_size` | the font size of [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots, in points | `11` |
| `ggdiagram.linewidth` | the line width of [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `0.5` |
| `ggdiagram.point_size` | the size of points in [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `1.5` |
| `ggdiagram.paper` | the background color of [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `NULL` (that of the theme) |
| `ggdiagram.arrowhead` | the arrowhead: a two-column matrix, as [`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md) takes | a deltoid |
| `ggdiagram.arrowhead_length` | the size of arrowheads: a number or a [`grid::unit()`](https://rdrr.io/r/grid/unit.html), as [`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md) takes | `7` |
| `ggdiagram.shrink_arrowheads` | whether arrows too short for their arrowheads get smaller ones (see [`arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md)) | `TRUE` |
| `ggdiagram.gradient_space` | the color space that gradients are mixed in: `"oklab"`, `"oklch"`, `"lab"`, `"lch"`, or `"rgb"` | `"oklab"` |
| `ggdiagram.residuals` | how [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) draws residuals: the name of a style, or a [`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md). Multilevel models are drawn with `"error"` all the same. | `"variance"` |

## See also

[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
[`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md),
[`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md),
and
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
to make a version of a function with other defaults

## Examples

``` r
old <- options(ggdiagram.paper = "#FFF2E8", ggdiagram.linewidth = 1)
ggdiagram() + ob_circle(label = "A")

# restore the previous settings
options(old)
```
