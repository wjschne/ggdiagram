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
| `ggdiagram.short_label` | the most characters of a label that is level on its segment or straight connector; longer ones slope beside it | `5` |
| `ggdiagram.theme` | the colors that are not given or set by another option: `"temple"`, `"gray"`, `"ocean"`, `"warm"`, `"slate"`, or a [`color_theme()`](https://wjschne.github.io/ggdiagram/reference/color_theme.md) | `NULL` (no theme) |
| `ggdiagram.linewidth` | the line width of [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `0.5` |
| `ggdiagram.point_size` | the size of points in [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `1.5` |
| `ggdiagram.ink` | the color of lines, outlines, and text that are not given one | `"black"` |
| `ggdiagram.paper` | the background color of [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md) plots | `NULL` (that of the theme) |
| `ggdiagram.fill` | the fill of shapes that are not given one | `NULL` (none) |
| `ggdiagram.gradient_space` | the color space that gradients are mixed in: `"oklab"`, `"oklch"`, `"lab"`, `"lch"`, or `"rgb"` | `"oklab"` |
| `ggdiagram.arrowhead` | the arrowhead: a two-column matrix, as [`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md) takes | a deltoid |
| `ggdiagram.arrowhead_length` | the size of arrowheads: a number or a [`grid::unit()`](https://rdrr.io/r/grid/unit.html), as [`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md) takes | `7` |
| `ggdiagram.shrink_arrowheads` | whether arrows too short for their arrowheads get smaller ones (see [`arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md)) | `TRUE` |
| `ggdiagram.resect` | the gap between arrows and nodes in [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) and [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md), and between variances or covariances and their shapes, in points | `2` |
| `ggdiagram.residuals` | how [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) draws residuals: the name of a style, or a [`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md). Multilevel models are drawn with `"error"` all the same. | `"variance"` |
| `ggdiagram.node_sep` | the `node_sep` of [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) | `0.4` |
| `ggdiagram.layer_sep` | the `layer_sep` of [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) | `2.55` |
| `ggdiagram.align_loadings` | the `align_loadings` of [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) | `TRUE` |
| `ggdiagram.signif` | the `signif` of [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) | `FALSE` |
| `ggdiagram.groups` | the `groups` of [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) | `"separate"` |
| `ggdiagram.decimals` | the number of decimals of estimates in [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md), and of [`round_probability()`](https://wjschne.github.io/ggdiagram/reference/round_probability.md) | `2` |
| `ggdiagram.leading_zero` | whether standardized estimates, and [`round_probability()`](https://wjschne.github.io/ggdiagram/reference/round_probability.md), have a zero before the decimal point | `FALSE` |

`ggdiagram.ink` and `ggdiagram.paper` are named as in ggplot2's themes,
and
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
gives them to its theme, so layers from ggplot2 follow them too. For a
dark slide, `options(ggdiagram.theme = "slate")` is enough, or
`options(ggdiagram.ink = "ivory", ggdiagram.paper = "navy")`. The
options for path diagrams do not change those of multilevel models,
except for `decimals`.

## See also

[`choose_options()`](https://wjschne.github.io/ggdiagram/reference/choose_options.md)
to be asked about each option,
[`diagram_settings()`](https://wjschne.github.io/ggdiagram/reference/diagram_settings.md)
to list their values,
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
