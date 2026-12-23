# Where a category is on a plot's axis

Points are numbers in ggdiagram, and the categories of an axis are at 1,
2, 3, and so on. (Bars or boxes set side by side in a category are to
the left and right of its number.) `category_at()` finds the number of a
category in a plot, in the order in which the plot shows them.

## Usage

``` r
category_at(plot, category, axis = NULL)
```

## Arguments

- plot:

  a ggplot2 plot with categories on an axis

- category:

  the names of one or more categories

- axis:

  `"x"` or `"y"`. By default, the axis that has categories (`"x"` if
  both do).

## Value

a number for each category

## Examples

``` r
p <- ggplot2::ggplot(ggplot2::mpg, ggplot2::aes(class, hwy)) +
  ggplot2::geom_boxplot()
suv <- ob_point(category_at(p, "suv"), 28)
low <- ob_label("Low mileage", ob_point(5, 42))
p + low + connect(low, suv)
```
