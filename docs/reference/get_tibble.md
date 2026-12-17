# Get object data with styles in a tibble

Get object data with styles in a tibble

Get object data in a tibble, filling in any missing styles with defaults

## Usage

``` r
get_tibble(x)

get_tibble_defaults(x)
```

## Arguments

- x:

  object

## Value

a [tibble::tibble](https://tibble.tidyverse.org/reference/tibble.html)

a [tibble::tibble](https://tibble.tidyverse.org/reference/tibble.html)

## Examples

``` r
get_tibble(ob_circle(x = 1:3, radius = 1))
#> # A tibble: 3 × 3
#>       x     y     r
#>   <int> <dbl> <dbl>
#> 1     1     0     1
#> 2     2     0     1
#> 3     3     0     1
# With the geom's defaults where some shapes have no style
get_tibble_defaults(bind(c(ob_circle(color = "red"), ob_circle(x = 3))))
#> # A tibble: 2 × 4
#>      x0    y0     r color
#>   <dbl> <dbl> <dbl> <chr>
#> 1     0     0     1 red  
#> 2     3     0     1 black
```
