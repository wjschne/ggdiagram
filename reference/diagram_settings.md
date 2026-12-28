# List the options of ggdiagram and their values

Shows what each option is set to now, and which differ from ggdiagram's
defaults. It helps when a diagram looks different on another computer or
in another session.

## Usage

``` r
diagram_settings()
```

## Value

a tibble with a row for each option: its name, its `value` and `default`
(as code), and whether it is `changed`. A value that cannot be written
as short code (e.g., an arrowhead that you drew) is `"(custom)"`.

## See also

[ggdiagram_options](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md)
for what each option does, and
[`choose_options()`](https://wjschne.github.io/ggdiagram/reference/choose_options.md)
to change them

## Examples

``` r
old <- options(ggdiagram.font_size = 14)
diagram_settings()
#> # A tibble: 21 × 4
#>    option                   value       default     changed
#>    <chr>                    <chr>       <chr>       <lgl>  
#>  1 ggdiagram.font_family    "\"sans\""  "\"sans\""  FALSE  
#>  2 ggdiagram.font_size      "14"        "11"        TRUE   
#>  3 ggdiagram.short_label    "5"         "5"         FALSE  
#>  4 ggdiagram.linewidth      "0.5"       "0.5"       FALSE  
#>  5 ggdiagram.point_size     "1.5"       "1.5"       FALSE  
#>  6 ggdiagram.ink            "\"black\"" "\"black\"" FALSE  
#>  7 ggdiagram.paper          "NULL"      "NULL"      FALSE  
#>  8 ggdiagram.fill           "NULL"      "NULL"      FALSE  
#>  9 ggdiagram.gradient_space "\"oklab\"" "\"oklab\"" FALSE  
#> 10 ggdiagram.arrowhead      "NULL"      "NULL"      FALSE  
#> # ℹ 11 more rows
options(old)
```
