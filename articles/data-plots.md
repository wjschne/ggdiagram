# Annotating Data Plots

The other articles start their figures with
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
which gives an empty page. The same objects can also be added to an
ordinary ggplot2 plot, where they are drawn at the values on its axes.
An object’s place can be computed from the data, and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws an arrow that stops at the edge of a label without any measuring.

## Pointing at the data

``` r

library(ggdiagram)
library(ggplot2)

cars <- ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  labs(x = "Weight (1000 lbs)", y = "Miles per gallon")
```

A label goes at a point in the units of the data.
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
joins it to another point. `resect` leaves a gap (in mm) so that the
arrow does not cover the data point:

``` r

best <- mtcars[which.max(mtcars$mpg), ]
target <- ob_point(best$wt, best$mpg)
note <- ob_label(
  paste0(rownames(best), ", ", best$mpg, " mpg"),
  ob_point(3.6, 32)
)

cars + note + connect(note, target, resect = 2)
```

![A scatterplot in which heavier cars get fewer miles per gallon. The
label "Toyota Corolla, 33.9 mpg" is to the right of the top of the plot,
with an arrow to the highest
point.](data-plots_files/figure-html/fig-point-1.png)

Figure 1: A label with an arrow to one car

Arrows can bend. `arc_bend` sets how much:

``` r

cars + note + connect(note, target, resect = 2, arc_bend = 0.2) 
```

![The same scatterplot, with a curved arrow from the label to the
highest point.](data-plots_files/figure-html/fig-bend-1.png)

Figure 2: A bent arrow

## Marking a region

A rectangle can be set by its corners. With a fill that is partly
transparent, the data show through:

``` r

heavy <- ob_rectangle(
  southwest = ob_point(5.1, 9.5),
  northeast = ob_point(5.6, 15.5),
  fill = "steelblue",
  alpha = 0.25,
  color = NA
)

cars +
  heavy +
  ob_label("Over 5,000 lbs", ob_point(5.35, 15.5), vjust = 0, fill = NA)
```

![The scatterplot, with a light blue rectangle around the three heaviest
cars, which weigh over 5,000 lbs, and the label "Over 5,000 lbs" above
it.](data-plots_files/figure-html/fig-region-1.png)

Figure 3: A region with a label

Add the region before
[`geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html)
to put it behind the points.

## Making room for labels

The axes of a plot come from its data, not from the size of its text, so
a label near the edge can be cut off:

``` r

heaviest <- mtcars[which.max(mtcars$wt), ]
edge <- ob_label(
  paste(rownames(heaviest), "is the heaviest"),
  ob_point(heaviest$wt, heaviest$mpg + 2),
  fill = "lightyellow"
)
cars + edge
```

![The scatterplot, with a yellow label at the heaviest car. The label's
right half is cut off at the edge of the
plot.](data-plots_files/figure-html/fig-cut-1.png)

Figure 4: A label that is cut off

[`label_room()`](https://wjschne.github.io/ggdiagram/reference/label_room.md)
widens the axes just enough. Add it last, because it measures the plot
it is added to:

``` r

cars + edge + label_room()
```

![The same scatterplot with a wider horizontal axis, so that the whole
label "Lincoln Continental is the heaviest" can be
read.](data-plots_files/figure-html/fig-room-1.png)

Figure 5: The same label, with room

## Axes with categories

Points are numbers in ggdiagram, and the categories of an axis are at 1,
2, 3, and so on.
[`category_at()`](https://wjschne.github.io/ggdiagram/reference/category_at.md)
finds the number of a category in a plot, in the order the plot shows
them:

``` r

boxes <- ggplot(mpg, aes(reorder(class, hwy, median), hwy)) +
  geom_boxplot() +
  labs(x = NULL, y = "Highway miles per gallon")

pickup <- ob_point(category_at(boxes, "pickup"), 23)
trucks <- ob_label("Trucks lag behind", ob_point(2, 35))

boxes + trucks + connect(trucks, pickup, resect = 1)
```

![Boxplots of highway mileage for seven classes of car, in order of
their medians. An arrow points from the label "Trucks lag behind" to the
box for pickups.](data-plots_files/figure-html/fig-category-1.png)

Figure 6: An arrow to a category

A bracket between two groups is a path through four points:

``` r

x <- category_at(boxes, c("pickup", "minivan"))

boxes +
  ob_path(ob_point(x[c(1, 1, 2, 2)], c(29, 30, 30, 29))) +
  ob_label("*about 6 mpg apart*", ob_point(mean(x), 30), vjust = 0, fill = NA)
```

![The same boxplots, with a bracket above the boxes for pickups and
minivans, and the text "about 6 mpg apart" in italics above
it.](data-plots_files/figure-html/fig-bracket-1.png)

Figure 7: A bracket between two groups

## Curves

[`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md)
draws a function, with a label that follows it. Here, it is a regression
line:

``` r

b <- coef(lm(mpg ~ wt, data = mtcars))

cars +
  ob_function(
    \(x) b[1] + b[2] * x,
    xlim = range(mtcars$wt),
    color = "steelblue",
    label = ob_label(
      paste0(
        "mpg = ",
        round(b[1], 1),
        " \u2212 ",
        abs(round(b[2], 1)),
        " \u00d7 weight"
      ),
      position = 0.97,
      vjust = 1.2,
      fill = NA
    )
  )
```

![The scatterplot with a blue line that falls from left to right. Its
equation is set along its lower
end.](data-plots_files/figure-html/fig-line-1.png)

Figure 8: A regression line with a label along it

## What to watch for

**Shapes are drawn in the units of the axes.** One unit of miles per
gallon is much shorter on the page than one unit of weight, so a circle
looks like a flat ellipse, and stars, regular polygons, and braces are
flattened, too. Labels, arrowheads, and line widths are not, because
they are sized in mm or points:

``` r

cars + ob_circle(ob_point(4, 25), radius = 1, color = "firebrick")
```

![The scatterplot with a circle at 4 thousand lbs and 25 miles per
gallon. It is drawn as a wide, flat
ellipse.](data-plots_files/figure-html/fig-circle-1.png)

Figure 9: A circle on axes that differ in scale

To circle some data, use an
[`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
with `a` and `b` in the units of each axis.

**A label takes the style of the point it is placed at.** The points of
a shape (e.g., `heavy@north`) have the shape’s color and transparency,
so a label placed at one cannot be seen if the shape has `color = NA`.
Set the label’s `color` and `alpha`, or place it at an
[`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
of its own.

**The first layer decides what kind of axis there is.** On an axis with
categories, add objects after a layer that shows the data.

**Labels use the font of ggplot2’s defaults,** or of the latest
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
not that of the plot’s theme. Set `family` and `size` in
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
to change them.
