# Path Diagrams from lavaan Models

The
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
function makes a path diagram of a model fitted with the
[lavaan](https://lavaan.ugent.be/) package. The function is intended to
find the right balance between competing needs:

- The software should reduce the number of choices the user must make.
- The software should not box the user in once choices have been made.

Because of these design goals,
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
does not return a finished, uneditable picture. It returns ordinary
ggdiagram objects (nodes, paths, variances, and covariances) laid out
and labeled with sensible defaults. Should those defaults fall short of
what is needed, any part can be moved, restyled, removed, or combined
with other objects, usually in one chain of steps:

``` r

ggdiagram() +
  ob_path_diagram(fit) |>   # make the diagram
  place(...) |>          # move variables
  restyle(...)           # change how parts look
```

Because `|>` binds more tightly than `+`, the whole chain is the diagram
that is added to the plot.

## Setup

``` r

library(ggdiagram)
library(ggplot2)
library(lavaan)
library(dplyr)
my_font <- "Roboto Condensed"
```

## A first diagram

Fit a model with lavaan, give the fit to
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
and add the result to a plot made with
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md).

``` r

d <- HolzingerSwineford1939 |>
  rename(V_1 = x1, V_2 = x2, V_3 = x3,
         T_1 = x4, T_2 = x5, T_3 = x6,
         S_1 = x7, S_2 = x8, S_3 = x9)

model <- "
Visual  =~ V_1 + V_2 + V_3
Textual =~ T_1 + T_2 + T_3
Speed   =~ S_1 + S_2 + S_3
"

fit <- cfa(model, data = d)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text)
```

![Three latent variables, Visual, Textual, and Speed, each with arrows
to three observed indicators, labeled with standardized loadings, with
variances and
covariances.](lavaan-diagrams_files/figure-html/fig-cfa-1.png)

Figure 1: A confirmatory factor analysis

Observed variables are rounded squares (made with
[`ob_observed()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)),
and latent variables are circles (made with
[`ob_latent()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)).
The paths are labeled with standardized estimates. Each variable has a
variance, and each pair of latent variables that lavaan allows to
correlate has a covariance. `labels = replace_subscript_text` writes
`V_1` with a subscript.

The variables are placed in layers. The indicators form the bottom
layer, and each latent variable is centered over the indicators that
load on it most. The order of the variables comes from the model syntax,
so writing the model in the order you want to read it gives a tidy
diagram.

## Kinds of models

The models in this section are drawn with the defaults, to show how
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
lays out each kind of model.

### Hierarchical models

A higher-order factor goes one layer above the factors it explains.

``` r

model <- "
g       =~ Visual + Textual + Speed
Visual  =~ V_1 + V_2 + V_3
Textual =~ T_1 + T_2 + T_3
Speed   =~ S_1 + S_2 + S_3
"
fit_g <- cfa(model, data = d)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit_g, labels = replace_subscript_text)
```

![A general factor g above three factors, Visual, Textual, and Speed,
each above three
indicators.](lavaan-diagrams_files/figure-html/fig-hierarchical-1.png)

Figure 2: A hierarchical factor model

### Structural models

When latent variables predict each other in a small model, they are in
two columns: those with no predictors on the left, and those they
predict on the right. The indicators are on the outside, so every effect
is a straight arrow. Here is the classic political democracy model from
Bollen (1989):

``` r

d_democracy <- PoliticalDemocracy |> 
  rename(all_of(c(X_1 = "x1",
                  X_2 = "x2",
                  X_3 = "x3",
                  Y_1 = "y1",
                  Y_2 = "y2",
                  Y_3 = "y3",
                  Y_4 = "y4",
                  Z_1 = "y5",
                  Z_2 = "y6",
                  Z_3 = "y7",
                  Z_4 = "y8")))

model <- "
X =~ X_1 + X_2 + X_3
Y =~ Y_1 + Y_2 + Y_3 + Y_4
Z =~ Z_1 + Z_2 + Z_3 + Z_4
Y ~ X
Z ~ X + Y
"



fit_sem <- sem(model, data = d_democracy)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit_sem, labels = replace_subscript_text)
```

![X on the left, with its three indicators in a column to its left. Y
above Z on the right, each with its four indicators in a column to its
right. Straight arrows go from X to Y and Z, and from Y down to
Z.](lavaan-diagrams_files/figure-html/fig-sem-1.png)

Figure 3: A structural equation model, as drawn by default

Larger models, with three or more variables in a column, are in one row
above their indicators, ordered from predictors to outcomes, and a path
between variables that are not neighbors arcs over the ones in between.
`columns = TRUE` gives such models columns, which need a tall figure,
and `columns = FALSE` puts any model in a row, as in
[Figure 4](#fig-sem-row):

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit_sem,
    columns = FALSE,
    labels = replace_subscript_text
  )
```

![Three latent variables in a row, X, Y, and Z, each above its
indicators, with regression paths from left to right and an arc from X
to Z.](lavaan-diagrams_files/figure-html/fig-sem-row-1.png)

Figure 4: The same model in one row

### Composites

A composite (`<~`) is made from its indicators, instead of being their
cause. It is a hexagon, and the arrows run from its indicators to it,
labeled with their weights:

``` r

fit_composite <- sem(
  "
  Skills <~ x1 + x2 + x3
  Verbal =~ x4 + x5 + x6
  Verbal ~ Skills
  ",
  data = HolzingerSwineford1939
)
ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit_composite, labels = c(Skills = "Visual<br>Skills"))
```

![On the left, a hexagon, Visual Skills, with arrows to it from the
three boxes below it. An arrow goes from it to a circle, Verbal, on the
right, with arrows from it to the three boxes below
it.](lavaan-diagrams_files/figure-html/fig-composite-1.png)

Figure 5: A composite that predicts a latent variable

The three indicators of the composite also covary, but the model does
not estimate how much, so these covariances (and the indicators’
variances) are not drawn. Say so in the figure’s note, or draw them with
`composite_covariances = TRUE`. To restyle the parts, choose them with
`"composites"` and `"weights"`.

### Path models

Without latent variables, the diagram runs from left to right, from the
variables with no predictors to the last outcome.

``` r

model <- "
x4 ~ x1 + x2 + x3
x7 ~ x4
"
fit_path <- sem(model, data = HolzingerSwineford1939)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit_path,
               residuals = "none",
               covariance = redefault(ob_covariance, looseness = 1))
```

![Three observed predictors, x1, x2, and x3, with paths to x4, which has
a path to x7.](lavaan-diagrams_files/figure-html/fig-pathmodel-1.png)

Figure 6: A path model

The `direction` argument (`"up"`, `"right"`, `"down"`, or `"left"`) sets
the direction from the first layer to the last for any model.

A long chain, with one variable after another, goes down like stairs,
because one row of five or more variables is too wide for a page. Paths
that skip a variable are straight. For a row, set `direction = "right"`:

``` r

model_chain <- "
reading_decoding ~ .6*phonemic_awareness
word_fluency ~ .5*reading_decoding + .2*phonemic_awareness
sentence_fluency ~ .5*word_fluency + .2*reading_decoding
reading_comprehension ~ .5*sentence_fluency + .3*word_fluency
reading_recall ~ .5*reading_comprehension + .2*sentence_fluency
"
ggdiagram(font_family = my_font, font_size = 13) +
  ob_path_diagram(model_chain)
```

![Six reading skills in a staircase that goes right and down, from
phonemic awareness to reading recall. Each predicts the next, and four
of them also predict the one after
that.](lavaan-diagrams_files/figure-html/fig-stairs-1.png)

Figure 7: A long chain of variables

### Feedback loops

In a nonrecursive model, variables can affect one another. Here two
friends influence each other’s ambitions, and each is influenced by
their own family:

``` r

set.seed(6)
n <- 800
d_friends <- data.frame(family_1 = rnorm(n), family_2 = rnorm(n))
e_1 <- rnorm(n)
e_2 <- 0.3 * e_1 + rnorm(n)
# ambitions that agree with both equations: a1 = .5 f1 + .4 a2 + e1, and
# a2 = .5 f2 + .3 a1 + e2
u_1 <- 0.5 * d_friends$family_1 + e_1
u_2 <- 0.5 * d_friends$family_2 + e_2
d_friends$ambition_1 <- (u_1 + 0.4 * u_2) / (1 - 0.4 * 0.3)
d_friends$ambition_2 <- (u_2 + 0.3 * u_1) / (1 - 0.4 * 0.3)

fit_friends <- sem(
  "
  ambition_1 ~ family_1 + ambition_2
  ambition_2 ~ family_2 + ambition_1
  ambition_1 ~~ ambition_2
  ",
  data = d_friends
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_path_diagram(fit_friends, labels = \(x) gsub("_", "<br>", x))
```

![Family 1 points to ambition 1, above, and family 2 to ambition 2,
below. Two arrows side by side run between the ambitions, one each way,
and a curve on the right joins their residual
variances.](lavaan-diagrams_files/figure-html/fig-feedback-1.png)

Figure 8: Friends who influence each other

The variables of a loop share a layer. Two paths between the same two
variables run side by side, with each label nearer the start of its
path. In a longer loop (e.g., `a` to `b` to `c` and back to `a`), the
last path curves over the variables in between.

### Moderators

In lavaan, moderation is a product of two predictors, such as `x:w`. In
the diagram, the second variable of the product is an arrow to the path
that it moderates. Here `support` moderates both paths of a mediation:

``` r

set.seed(4)
n <- 500
d_moderated <- data.frame(stress = rnorm(n), support = rnorm(n))
d_moderated$burnout <- with(
  d_moderated,
  0.5 * stress - 0.3 * support - 0.3 * stress * support + rnorm(n)
)
d_moderated$turnover <- with(
  d_moderated,
  0.4 * burnout + 0.2 * stress - 0.1 * support - 0.2 * burnout * support +
    rnorm(n)
)

fit_moderated <- sem(
  "
  burnout  ~ stress + support + stress:support
  turnover ~ burnout + support + burnout:support + stress
  ",
  data = d_moderated
)

dg_moderated <- ob_path_diagram(fit_moderated)
ggdiagram(font_family = my_font, font_size = 14) + dg_moderated
```

![Stress points to burnout, which points to turnover, and stress points
to turnover on a curve below. Support, above, points to burnout, to
turnover, and to the middle of the paths into and out of
burnout.](lavaan-diagrams_files/figure-html/fig-moderated-1.png)

Figure 9: Moderated mediation

The number on each arrow to a path is the estimate of the product. A
conceptual diagram leaves out the moderator’s own paths and the numbers:

``` r

ggdiagram(font_family = my_font, font_size = 14) +
  (ob_path_diagram(fit_moderated, estimates = "none", residuals = "none") |>
    omit(c("burnout ~ support", "turnover ~ support")) |>
    restyle("moderations", linetype = "dashed"))
```

![Stress, burnout, and turnover in a row, with dashed arrows from
support, below, to the paths into and out of
burnout.](lavaan-diagrams_files/figure-html/fig-conceptual-1.png)

Figure 10: A conceptual diagram of the same model

If the moderator is the first variable of a product, name it:
`moderators = "stress"`. The variances and covariances of the products,
and of moderators that nothing predicts, are left out. With
`moderators = FALSE`, each product is an observed variable with a path
of its own, and every parameter of the model is drawn.

### Growth models

A latent growth model describes how scores change over time. Each
person’s scores are fitted with a line, whose intercept (the level at
the first occasion) and slope (the change from one occasion to the next)
are latent variables. The loadings are fixed: 1 on every occasion for
the intercept, and the time since the first occasion for the slope. The
means of the intercept and slope, the average starting level and the
average change, are often what the model is for, so they are written in
the syntax (`i ~ 1` and `s ~ 1`), and
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
draws each as a triangle labeled `1` with a path to its variable,
labeled with the mean.

Because the loadings are fixed, the unstandardized estimates
(`estimates = "est"`) are the ones to show: the loadings read as the
model defines them, and the means and variances are in the units of the
scores. Fixed values are shown as they are written in the syntax (`1`,
`0`, `2`), and estimates with two decimals, so the two can be told
apart. Every occasion loads on both the intercept and the slope, so the
loadings cross; more room between the layers (`layer_sep`) gives their
labels room.

``` r

model <- "
i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4
i ~ 1
s ~ 1
"
fit_growth <- growth(model, data = Demo.growth)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit_growth,
    estimates = "est",
    node_sep = 0.2,
    layer_sep = 3.2,
    labels = c(
      i = "Intercept",
      s = "Slope",
      t1 = "Time 1",
      t2 = "Time 2",
      t3 = "Time 3",
      t4 = "Time 4"
    )
  )
```

![Intercept and Slope latent variables above four occasions, with fixed
loadings, and a triangle for each of their
means.](lavaan-diagrams_files/figure-html/fig-growth-1.png)

Figure 11: A latent growth model, with the means of its intercept and
slope

Here scores start at 0.61 on average and rise by 1.01 per occasion. The
intercepts that lavaan adds to the observed variables (fixed at 0 in a
growth model) are not drawn, because they are not in the syntax;
`intercepts = TRUE` draws them too, and `intercepts = FALSE` draws none.
The intercept triangles are made by
[`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
and can be styled with the `intercept` argument, as the nodes are.

### Panel models

In a panel model, the same variables are measured in several waves. With
`waves = TRUE`, each wave is a column and each variable keeps its row.
Here is a random-intercept cross-lagged panel model of two variables.
Each observed score is the sum of a stable part, which is the same in
every wave (`RA` and `RB`), and a part that belongs to the wave (e.g.,
`wa1`).

``` r

m_panel <- "
# stable parts
RA =~ 1*a1 + 1*a2 + 1*a3
RB =~ 1*b1 + 1*b2 + 1*b3
RA ~~ RB
# parts that belong to a wave
wa1 =~ 1*a1
wa2 =~ 1*a2
wa3 =~ 1*a3
wb1 =~ 1*b1
wb2 =~ 1*b2
wb3 =~ 1*b3
# paths from each wave to the next
wa2 + wb2 ~ wa1 + wb1
wa3 + wb3 ~ wa2 + wb2
wa1 ~~ wb1
wa2 ~~ wb2
wa3 ~~ wb3
# nothing is left over in the observed scores
a1 ~~ 0*a1
a2 ~~ 0*a2
a3 ~~ 0*a3
b1 ~~ 0*b1
b2 ~~ 0*b2
b3 ~~ 0*b3
"
dg_panel <- ob_path_diagram(
  m_panel,
  estimates = "none",
  waves = TRUE, 
  variance = redefault(ob_variance, arrowhead_length = 4)
)

# headings above the first row, at the places of the waves
top <- max(dg_panel@latent@center@y) + 3
headings <- ob_label(
  paste("Wave", 1:3),
  ob_point(dg_panel@latent[c("wa1", "wa2", "wa3")]@center@x, top),
  color = "gray35"
)

ggdiagram(font_family = my_font, font_size = 14) +
  dg_panel +
  headings
```

![Three columns, one for each wave. The two rows in the middle are the
parts of each variable that belong to a wave, joined by lagged and
cross-lagged paths. The observed scores are above and below them, and
the random intercepts are at the top and
bottom.](lavaan-diagrams_files/figure-html/fig-panel-1.png)

Figure 12: A random-intercept cross-lagged panel model, laid out by wave

The waves are found from the regressions, and the rows from the names of
the variables. If they are not what you want, name the variables of each
wave: `waves = list(c("wa1", "wb1"), c("wa2", "wb2"), c("wa3", "wb3"))`.
Variances and covariances that are fixed at 0 are not drawn, so say in a
note to the figure that they are 0. For now, a model can have one or two
variables in each wave.

### Multilevel models

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
also draws multilevel models fitted with `lmer()` from the lme4 package,
in the style of [Curran and Bauer
(2007)](https://doi.org/10.1037/1082-989X.12.3.283). Suppose that
students are in classrooms, and that the effect of a student’s effort on
reading differs among classrooms, partly because class sizes differ:

``` r

set.seed(20)
n_classes <- 40
n_students <- 12
class <- rep(1:n_classes, each = n_students)
size <- rnorm(n_classes)[class]
effort <- rnorm(n_classes * n_students)
age <- rnorm(n_classes * n_students)
intercept <- 5 - 0.4 * size + rnorm(n_classes, sd = 0.8)[class]
slope <- 0.6 - 0.3 * size + rnorm(n_classes, sd = 0.5)[class]
reading <- intercept + slope * effort + 0.2 * age +
  rnorm(n_classes * n_students)

fit_multilevel <- lme4::lmer(
  reading ~ effort * size + age + (effort | class)
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_path_diagram(fit_multilevel, estimates = "symbols")
```

![Student effort and age point to reading. Circles for the intercept and
the slope of effort sit on their paths, each with a random effect, and
class size points to both
circles.](lavaan-diagrams_files/figure-html/fig-multilevel-1.png)

Figure 13: A multilevel model with a random slope and a cross-level
interaction

The level-1 predictors are on the left and the level-2 predictors, which
have one value in each classroom, are on top. You do not say which is
which:
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
finds out from the data. Each coefficient that varies among classrooms
is a circle on its path, with its random effect beside it. The
interaction `effort:size` is the path from class size to the slope of
effort. The slope of age is the same in every classroom, so its path has
a label and no circle.

By default, the labels are estimates. The rest of this article applies
to these diagrams, too: the coefficients are the diagram’s `"latent"`
nodes, with names such as `"b_effort"` and `"b_intercept"`, and they
stay on their paths when variables move.

``` r

ggdiagram(font_family = my_font, font_size = 14) +
  ob_path_diagram(
    fit_multilevel,
    labels = c(
      size = "Class<br>Size",
      effort = "Effort",
      age = "Age",
      reading = "Reading"
    )
  ) |>
  restyle("latent", fill = "dodgerblue1") |>
  restyle(paths_from("size"), color = "orchid4") |>
  nudge(1, 0, id = "size")
```

![The multilevel diagram with estimates as labels, blue circles for the
coefficients, and purple paths from class
size.](lavaan-diagrams_files/figure-html/fig-multilevel-styled-1.png)

Figure 14: The same model with its estimates, restyled

### Two-level models

A lavaan model with two levels (`level:` in its syntax) is one diagram,
with a band for each level. This one has a factor for the clusters
(`fb`) and one for the members of a cluster (`fw`):

``` r

fit_levels <- sem(
  "level: within
     fw =~ y1 + y2 + y3
     fw ~ x1 + x2
   level: between
     fb =~ y1 + y2 + y3
     fb ~ w1 + w2",
  data = Demo.twolevel,
  cluster = "cluster"
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_path_diagram(fit_levels, layer_sep = 3)
```

![Observed scores y1, y2, and y3 are in boxes in the middle. Above them,
on a pale orange band named Between, is a circle for the between part of
each. The three are indicators of the factor fb, which w1 and w2
predict. Below, on a pale green band named Within, is a circle for the
within part of each. These are indicators of the factor fw, which x1 and
x2 predict.](lavaan-diagrams_files/figure-html/fig-levels-1.png)

Figure 15: A factor model with two levels

The scores of `y1` have a part that differs between clusters (`y1_B`)
and a part that differs within them (`y1_W`). To leave the scores out,
which makes the diagram smaller, use `scores = FALSE`. The parts, the
bands, and the names of the levels can be changed:

``` r

dg <- ob_path_diagram(
  fit_levels,
  labels = c(within = "Students", between = "Schools")
) |>
  restyle("score paths", color = "steelblue") |>
  restyle("y1_B", fill = "white")
dg@bands@fill <- c("gray95", "gray90")
```

In lavaan, `rv("slope")*hours` in the within level lets the effect of
`hours` differ between clusters. The effect is then a variable of the
between level. It has a circle there, and the path that it belongs to
has its name and a dot:

``` r

random_slope <- '
level: students
  read ~ rv("slope")*hours + effort
level: schools
  read ~ size
  slope ~ size
  read ~~ slope
'

ggdiagram(font_family = my_font, font_size = 14) +
  ob_path_diagram(random_slope)
```

![On the band named Schools, size points to the between part of read and
to a circle named slope, which covary. A triangle, for the mean of the
slope, points at the circle. On the band named Students, the path from
hours to the within part of read has a dot and the name slope. The path
from effort to read has no
dot.](lavaan-diagrams_files/figure-html/fig-random-slope-1.png)

Figure 16: A two-level model with a random slope

The triangle is for the mean of the slope, which is the average effect
of `hours`. A model fitted with a random slope has unstandardized
estimates, because lavaan has no standardized ones for it.

Multilevel models fitted with `lmer()` have a style of their own (see
[Multilevel models](#multilevel-models)).

### Models with several groups

A model fitted to several groups has a diagram for each group, all with
the same layout. Here the loadings are held equal across two schools
(metric invariance), and the keyword `"free"` colors everything that can
differ between them:

``` r

fit_schools <- cfa(
  "
  visual =~ x1 + x2 + x3
  speed  =~ x7 + x8 + x9
  ",
  data = HolzingerSwineford1939,
  group = "school",
  group.equal = "loadings"
)

ggdiagram(font_family = my_font, font_size = 13) +
  (ob_path_diagram(fit_schools, estimates = "est") |>
    restyle("free", color = "#A41E35"))
```

![Side-by-side diagrams for the Pasteur and Grant-White schools, each
with two correlated factors and three indicators apiece. The loadings
are black and the same in both schools. The variances and the covariance
are red and differ.](lavaan-diagrams_files/figure-html/fig-groups-1.png)

Figure 17: A model with equal loadings in two schools, with free
parameters in color

The estimates are unstandardized, because loadings held equal are no
longer equal once they are standardized. The keyword `"equal"` chooses
parameters held equal, and `"fixed"` those fixed to the same value in
every group.

With `groups = "combined"`, one diagram has the estimates of both
schools, in the order of the groups, or one number where they are the
same:

``` r

ggdiagram(font_family = my_font, font_size = 13) +
  (
    ob_path_diagram(fit_schools, 
                    estimates = "est", 
                    groups = "combined") |>
      restyle("free", color = "#A41E35")
  )
```

![Two correlated factors with three indicators apiece. Each loading has
one number. The variances and the covariance have two, divided by a
slash.](lavaan-diagrams_files/figure-html/fig-groups-combined-1.png)

Figure 18: The estimates of two schools in one diagram

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md), and
the other functions below change every group. To restyle or omit parts
in some groups only, name them, as in
`restyle(dg, "x1", fill = "gray90", group = "Pasteur")`. The diagram of
one group is `dg@groups[["Pasteur"]]`, and
`facet_wrap(~.group, nrow = 2)` arranges the groups in another way.

### Comparing models

A list of models draws each one in the same layout, so that readers can
see what changed instead of searching for it. Here, the second model has
no direct effects:

``` r

partial <- sem(
  "x4 ~ x1 + x2
   x7 ~ x4 + x1 + x2",
  HolzingerSwineford1939
)
full <- sem(
  "x4 ~ x1 + x2
   x7 ~ x4",
  HolzingerSwineford1939
)

dg_models <- ob_path_diagram(
  list("Partial mediation" = partial, "Full mediation" = full),
  fit_measures = c("chisq", "cfi", "rmsea"),
  labels = c(
    x1 = "Visual",
    x2 = "Cubes",
    x4 = "Textual",
    x7 = "Speed"
  ),
  residuals = "none"
)

ggdiagram(font_family = my_font, font_size = 14) +
  dg_models
```

![Two diagrams, one above the other, in which visual and cubes predict
textual, and textual predicts speed. In the first, visual and cubes also
predict speed directly, .03 and negative .11. In the second, those two
paths are dashed and gray, without
numbers.](lavaan-diagrams_files/figure-html/fig-models-1.png)

Figure 19: Two models of the speed of processing, with full and partial
mediation

A path that a model lacks, or fixes at 0, is dashed. Say so in the
figure’s note. The text is in `@model_note`:

``` r

cat(dg_models@model_note)
```

A dashed gray path is in another model but not in this one, which fixes
it at 0.

The keyword `"missing"` chooses the dashed paths, and `"differing"` the
paths that not every model has:

``` r

# leave the missing paths out
omit(dg_models, "missing")
# color the paths that differ, and change one model only
dg_models |>
  restyle("differing", color = "#A41E35") |>
  restyle("x7", fill = "gray90", group = "Full mediation")
```

A variable that a model does not have is left out, and its place stays
empty, which suits models built up in steps. With `groups = "combined"`,
one diagram has the estimates of all the models on each path (e.g.,
`.18 / .17`), with a dash for a model without the path.

### Models written as syntax

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
also takes lavaan model syntax, so you can draw a model before (or
without) fitting it. Without coefficients, the paths are labeled with
the names of their parameters, if the syntax names them, and are
otherwise unlabeled. If every loading, regression, and covariance has a
coefficient from −1 to 1, the coefficients are taken as standardized,
and the model is completed with `model_complete()` from the
[simstandard](https://wjschne.github.io/simstandard/) package, which
adds the residual variances that make them so.

``` r

model <- "
Visual  =~ v_1 * V_1 + v_2 * V_2 + v_3 * V_3
Textual =~ t_1 * T_1 + t_2 * T_2 + t_3 * T_3
Visual ~~ r * Textual
"

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    model,
    labels = replace_subscript_text,
    path_labels = replace_subscript_text
  )
```

![Two correlated latent variables, Visual and Textual, each with three
indicators; the paths are labeled with the names of their parameters,
with subscripts.](lavaan-diagrams_files/figure-html/fig-syntax-1.png)

Figure 20: A model drawn from its syntax, with its parameters named

Other coefficients (e.g., values above 1) label their paths as given,
without completing the model.

## Options of `ob_path_diagram()`

### Estimates and significance

By default, the labels are standardized estimates
(`estimates = "std.all"`). Use `estimates = "est"` for unstandardized
estimates, `"std.lv"` for estimates with standardized latent variables,
or `"none"` for no labels. With `signif = TRUE`, stars mark estimates by
their p-values.

The keyword `"nonsignificant"` chooses the loadings, regressions, and
arrows of moderators with p-values of .05 or more, so that they can be
drawn in gray ([Figure 21](#fig-nonsignificant)), or left out with
`omit(dg, "nonsignificant")`. `"significant"` chooses the others, and
[`nonsignificant_paths()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
and
[`significant_paths()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
do the same at another `level`. A parameter without a p-value, such as a
fixed loading, is in neither set.

``` r

fit_tests <- sem(
  "
  T_1 ~ V_1 + V_2 + V_3
  S_3 ~ V_1 + V_2 + V_3 + T_1
  ",
  data = d
)

ggdiagram(font_family = my_font, font_size = 16) +
  (ob_path_diagram(
    fit_tests,
    residuals = "none",
    labels = replace_subscript_text
  ) |>
    restyle("nonsignificant", color = "gray65"))
```

![Three visual tests predict a verbal test and a speeded test. The paths
from the second and third visual tests to the verbal test are gray, with
small estimates, and so are the paths from the second visual test and
the verbal test to the speeded test. The other three paths are
black.](lavaan-diagrams_files/figure-html/fig-nonsignificant-1.png)

Figure 21: Standardized estimates. Gray paths have p-values of .05 or
more

Two paths on different sides of .05 may not differ from each other, so
keep the estimates on the gray paths, and say in the figure’s note what
gray means. If paths are left out, the note should say that, too.

### Residuals

Residual variances are drawn as double-headed arrows by default. With
`residuals = "error"`, each variable with a residual gets an error node
instead, labeled with the residual variance. With `residuals = "none"`,
residuals are left out. More ways to draw them are in the next section.

``` r

model <- "
Visual  =~ V_1 + V_2 + V_3
Textual =~ T_1 + T_2 + T_3
"
fit2 <- cfa(model, data = d)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit2,
    estimates = "est",
    signif = TRUE,
    residuals = "error",
    node_sep = 1.5,
    labels = replace_subscript_text
  )
```

![Two latent variables with three indicators each; each indicator has a
small error node below it, and the estimates have significance
stars.](lavaan-diagrams_files/figure-html/fig-errors-1.png)

Figure 22: Unstandardized estimates with stars, and error nodes

### Residual styles

Books, articles, and programs draw residuals in different ways. Three
common notations have names: `residuals = "ram"` (the default, with a
double-headed arrow on each variable), `"lisrel"`
([Figure 23](#fig-lisrel)), and `"amos"` ([Figure 24](#fig-amos)). A
short arrow from each residual variance is `residuals = "arrow"`.

``` r

model <- "
Visual =~ V_1 + V_2 + V_3
Speed  =~ S_1 + S_2 + S_3
Speed  ~ Visual
"
fit3 <- sem(model, data = d)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit3, 
                  residuals = "lisrel", 
                  labels = replace_subscript_text)
```

![A latent variable predicts another, each with three indicators. A
short arrow points to each indicator and to the outcome from a Greek
letter, with no
numbers.](lavaan-diagrams_files/figure-html/fig-lisrel-1.png)

Figure 23: Residuals in LISREL’s notation

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit3,
    estimates = "est",
    residuals = "amos",
    labels = replace_subscript_text
  )
```

![The same model, with a numbered error in a circle for each indicator
and for the outcome. The path of each error shows a 1, and the variance
of each error is beside it. The variance of the first latent variable is
at its upper right
corner.](lavaan-diagrams_files/figure-html/fig-amos-1.png)

Figure 24: Unstandardized estimates in AMOS’s notation

A style is a set of choices: how a residual is drawn, its name, the
number that goes with it, where the number goes, and which variables
have one.
[`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md)
starts from a style and changes some of them. For example,
[Figure 25](#fig-coefficients) names the residuals E1, E2, and D1, and
puts on each arrow the path coefficient of a residual whose variance is
1, as in older path diagrams:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit3,
    residuals = residual_style(
      "arrow", 
      name = "ed", 
      value = "coefficient"),
    labels = replace_subscript_text
  )
```

![The same model, with short arrows from E1 to E6 to the indicators and
from D1 to the outcome. Each arrow has a number on
it.](lavaan-diagrams_files/figure-html/fig-coefficients-1.png)

Figure 25: Residuals with path coefficients

Covariances of residuals join the errors, unless the residuals are drawn
as double-headed arrows. The parts are chosen as in any other diagram:
`restyle(dg, "error paths", color = "gray50")` works on short arrows,
too.

### Spacing

Neighboring nodes in a layer are `node_sep` apart at their edges (0.4 by
default), and neighboring layers are `layer_sep` apart (2.55), as in
[`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
and [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md).
Because these are distances between edges, larger shapes keep the same
gaps. A layer gets more room where it needs it: where the variances of
its middle variables go between them, and where the labels of paths
would crowd. To set the distances between centers instead, give
`node_spacing` and `layer_spacing`. That is:

- `node_sep` = distance separating indicators
- `layer_sep` = distance separating layer
- `node_spacing` = distance between indicator centers
- `layer_spacing` = distance between layer centers”

Code

``` r

model <- 'X =~ x1 + x2'
s_distance <- redefault(ob_segment, 
                        linetype = "dashed", 
                        color = "dodgerblue")

ggdiagram() +
  {dg <- ob_path_diagram(
    model,
    node_sep = 2,
    layer_sep = 4,
    residuals = "none")} +
  s_distance(
    dg@observed["x1"]@east,
    dg@observed["x2"]@west,
    label = "node_sep = 2")  +
  s_distance(
    dg@latent["X"]@south,
    dg@observed@bounding_box@north,
    label = "layer_sep = 4"
  ) +
  s_distance(
    dg@latent["X"]@center,
    dg@observed@bounding_box@center,
    label = paste0(
      "layer_spacing = ", 
      round(distance(dg@latent["X"]@center,
                     dg@observed@bounding_box@center), 2))
  ) |> nudge(3.5) +
  s_distance(
    dg@observed["x1"]@center,
    dg@observed["x2"]@center,
    label = paste0(
      "node_spacing = ", 
      round(distance(dg@observed["x1"]@center, 
                     dg@observed["x2"]@center), 2))
  ) |> nudge(y = -1.5)
```

![](lavaan-diagrams_files/figure-html/fig-spacing-1.png)

Figure 26: Layout spacing

### Labels

The `labels` argument names the variables: a named vector (as in
[Figure 11](#fig-growth)), or a function given every name that returns
the labels, such as
[`replace_subscript_text()`](https://wjschne.github.io/ggdiagram/reference/replace_subscript_text.md)
or
[`replace_greek_text()`](https://wjschne.github.io/ggdiagram/reference/replace_greek_text.md).
`path_labels` does the same for the labels of paths, variances, and
covariances (as in [Figure 20](#fig-syntax)). Labels can use markdown
and HTML, as in all ggdiagram labels.

``` r

model <- "
xi_1  =~ X_1 + X_2 + X_3
eta_1 =~ Y_1 + Y_2 + Y_3
eta_1 ~ xi_1
"
d_greek <- d |>
  rename(X_1 = V_1, X_2 = V_2, X_3 = V_3,
         Y_1 = T_1, Y_2 = T_2, Y_3 = T_3)

fit_greek <- sem(model, data = d_greek)

ggdiagram(font_family = my_font, font_size = 18) +
  ob_path_diagram(
    fit_greek,
    labels = \(x) replace_greek_text(x) |> replace_subscript_text())
```

![Latent variables xi 1 and eta 1, each with three indicators, and a
regression path from xi 1 to eta
1.](lavaan-diagrams_files/figure-html/fig-greek-1.png)

Figure 27: Greek letters and subscripts from the names of variables

### Shapes for each role

The node shapes come from the functions in the `observed`, `latent`,
`composite`, `error`, and `intercept` arguments, and the paths from
`path`, `variance`, and `covariance`. To style a whole role at once,
give a version of the function with new defaults, made with
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md).

``` r

ggdiagram(font_family = my_font, font_size = 11) +
  {dg <- ob_path_diagram(
    fit2,
    residuals = "error",
    labels = c(
      V_1 = "Visual<br>Perception",
      V_2 = "Cubes",
      V_3 = "Lozenges",
      T_1 = "Paragraph<br>Comprehension",
      T_2 = "Sentence<br>Comprehension",
      T_3 = "Word<br>Meaning",
      Visual = "Spatial Ability",
      Textual = "Verbal Ability"
    ),
    observed = redefault(
      ob_observed,
      fill = "#c3d3f7",
      color = NA,
      a = 1,
      b = .5
    ),
    latent = redefault(
      ob_ellipse,
      fill = "#3B528B",
      color = NA,
      a = 2,
      b = 1
    ),
    path = redefault(connect, color = "gray30", resect = 2),
    covariance = redefault(ob_covariance, arc_bend = 0.35),
    variance = redefault(ob_variance, theta = 80, looseness = 1.1),
    error = redefault(
      ob_ellipse,
      fill = "#ccd5e8",
      color = NA,
      a = .6,
      b = .3
    ),
    layer_sep = 2,
    node_sep = .2
  )} |>
  restyle("latent labels", color = "white", size = 18) |> 
  omit("error labels") 
```

![Two latent variables drawn as dark blue ellipses with white labels,
above light teal boxes for their
indicators.](lavaan-diagrams_files/figure-html/fig-style-1.png)

Figure 28: Node labels and styles for each role

### Colors

With a [color
theme](https://wjschne.github.io/ggdiagram/articles/styles.html#color-themes),
colors show which variables go together. In a model with two or more
latent variables, each has a color, and so do its indicators and
loadings:

``` r

old <- options(ggdiagram.theme = "ocean")
ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text)
options(old)
```

![The three-factor model, with Visual and its three indicators in blue,
Textual and its indicators in brown, and Speed and its indicators in
purple. The covariances between the factors are dark
blue.](lavaan-diagrams_files/figure-html/fig-construct-1.png)

Figure 29: A color for each construct, from a color theme

In other models, colors show roles: variables that only predict, those
that are only predicted, and those that do both. `color_by` chooses what
colors stand for. In a path analysis with arrows that cross,
`color_by = "variable"` gives each variable and the paths from it a
color, so that they can be traced. Use `color_by = "none"` to have one
fill for all.

## Styling a diagram in one chain

After
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
a diagram is changed in steps, each of which takes the diagram and
returns it changed, so the steps can be piped one after another. Moving
variables usually comes first, because the parts attached to them are
redrawn where they go; restyling comes after. Settings given with
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
are kept when parts are redrawn, so the order matters less than it might
seem.

### Choosing parts

The functions that change a diagram choose its parts with `id`, in any
of these ways:

| Choose | With | Example |
|----|----|----|
| A path, variance, or covariance | its id, in lavaan syntax | `"Speed =~ S_1"`, `"Visual ~~ Textual"` |
| A variable | its name | `"Speed"`, `"S_1"` |
| The label of one part | its id or name, then `" label"` | `"Speed =~ S_1 label"`, `"Speed label"` |
| A kind of part | a keyword | `"loadings"`, `"weights"`, `"regressions"`, `"nonsignificant"`, `"latent variances"`, `"covariances"`, `"latent"`, `"composites"`, `"observed"` |
| A kind of label | a label keyword | `"latent labels"`, `"loading labels"`, `"variance labels"` |
| Parts by their place in the model | a relationship selector | `loadings_of("Speed")`, `indicators_of("Speed")`, `paths_to("S_1")`, `variances_of(residual = FALSE)`, `loadings_of(primary = FALSE)` |
| The labels of parts chosen by a selector | [`labels_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md) | `labels_of(loadings_of("Speed"))`, `labels_of(indicators_of("Speed"))` |
| Paths by the pattern of their ids | a tidyselect helper | `starts_with("Speed =~")`, `ends_with("~~ S_1")` |
| Names kept elsewhere | a variable, or a call | `my_ids`, `names(my_colors)` |

Names, ids, keywords, and relationship selectors can be combined in
[`c()`](https://rdrr.io/r/base/c.html), and a selector that gives
variables can be given to another (e.g.,
`indicators_of("Speed") |> paths_to()`). A setting with one value for
each chosen part gives each part its own value, in the order chosen;
otherwise every part gets the whole value. See
[`?restyle`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and
[`?path_selectors`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
for the full lists.

### Moving variables

To move a variable, use
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) with
its name, `from` (another variable, or any shape or point), `where`, and
`sep`, as with any other shape. Its paths, variance, and covariances are
redrawn, and its variance turns away from the variables it is connected
to.
[`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md)
puts a latent variable’s indicators in a row or column on one side of
it. Here the model of [Figure 4](#fig-sem-row) is rearranged: `X` moves
above `Y`, its indicators go to its left, and the variance of `Y` turns
to the west, so that every path is straight.

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit_sem,
    columns = FALSE,
    labels = replace_subscript_text,
    layer_sep = 3
  ) |>
  place("X", from = "Y", where = "above", sep = 4) |>
  arrange_indicators("X", where = "left", layer_sep = 3) |>
  restyle("Y ~~ Y", where = "west")
```

![X above Y, with its indicators in a column to its left; Y and Z in a
row above their
indicators.](lavaan-diagrams_files/figure-html/fig-sem-straight-1.png)

Figure 30: The structural equation model, rearranged so that all paths
are straight

Several variables can be moved at once, each beside its own `from`, with
one `where` and `sep` for all or one for each. Here the latent variables
are arranged in a circle around a point, with their indicators above or
below them. With `with = "indicators"`,
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
would carry each factor’s indicators along instead, and
[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
moves variables by a distance.

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(
    fit,
    residuals = "none",
    covariance = redefault(ob_covariance, arc_bend = tan(pi / 6)),
    labels = replace_subscript_text) |>
  place(
    "latent",
    from = ob_point(),
    where = c(90, 210, 330),
    sep = 3
  ) |>
  restyle("observed", angle = rep(c(0, 210, 330), each = 3)) |>
  arrange_indicators(
    "latent",
    where = c(90, 210, 330),
    layer_sep = 3.5,
    node_sep = .25
  ) |>
  align_labels(position = .45)
```

![Visual at the top with its indicators above it, and Textual and Speed
at the lower left and lower right with their indicators below
them.](lavaan-diagrams_files/figure-html/fig-place-1.png)

Figure 31: The latent variables arranged in a circle

### Restyling parts

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
changes the chosen parts. Paths, variances, and covariances are rebuilt
with the new settings, which can be any argument of the function that
made them
([`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
[`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md),
or
[`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)),
such as `looseness` or `linetype`, or any style, such as `color` or
`linewidth`. All variances have the same size, which `width` changes
(e.g., `restyle(dg, "variances", width = 1)`). Variables and labels take
the properties of their shapes and labels.

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text) |>
  restyle("latent variances", looseness = 1.3) |>
  restyle(loadings_of("Speed"), color = "#A41E35", linewidth = 0.75) |>
  restyle(indicators_of("Speed"), fill = "#FFF2E8") |>
  restyle("Speed label", fontface = "bold")
```

![The three-factor model with the loadings of Speed in red and its
indicators shaded, and taller variance loops on the latent
variables.](lavaan-diagrams_files/figure-html/fig-restyle-1.png)

Figure 32: Looser variances on the latent variables, and one factor’s
loadings and indicators highlighted

A vector of values gives each chosen part its own. Colors made with
[`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
can be made lighter, darker, or more transparent together, and picked
out by name, so one set of colors can style several parts:

``` r

colors <- class_color(
  c(Visual = "#A41E35", 
    Textual = "#AD7422", 
    Speed = "#2B748E"))

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text) |>
  restyle("latent", 
          fill = colors@transparentize(0.2), 
          color = colors) |>
  restyle("latent labels", 
          color = colors@darken(0.2), 
          fontface = "bold") |>
  restyle(loadings_of("Visual"), 
          color = colors["Visual"]) |>
  restyle(loadings_of("Textual"), 
          color = colors["Textual"]) |>
  restyle(loadings_of("Speed"), 
          color = colors["Speed"])
```

![The three-factor model with Visual in red, Textual in gold, and Speed
in blue; each factor's node is a light tint of its color, and its label
and loadings are darker
shades.](lavaan-diagrams_files/figure-html/fig-colors-1.png)

Figure 33: One color for each factor, on its node, label, and loadings

The ends of a path or covariance can be set at an anchor of its node
with `from` and `to`: a named point (e.g., `to = "north"`) or an angle
(e.g., `from = degree(30)`).

### Restyling each group of parts

In [Figure 33](#fig-colors), the loadings of each factor took one
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
call each.
[`restyle_each()`](https://wjschne.github.io/ggdiagram/reference/restyle_each.md)
makes such repeated calls for you: it calls
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
once for each item of a set, and in `id` and the settings, `.x` stands
for the item and `.y` for its name (as in
[`purrr::imap()`](https://purrr.tidyverse.org/reference/imap.html)).
Here the set is the named colors, so `.y` is the name of a factor and
`.x` its color:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text) |>
  restyle_each(colors,
               .y,
               fill = .x@transparentize(0.2),
               color = .x) |>
  restyle_each(colors, 
               c(labels_of(.y), 
                 loadings_of(.y)), 
               color = .x)
```

![The three-factor model with Visual in red, Textual in gold, and Speed
in blue; each factor's node is a light tint of its color, and its label
and loadings are in its
color.](lavaan-diagrams_files/figure-html/fig-each-1.png)

Figure 34: Each factor, its label, and its loadings in its own color,
with one call

The set can also be a style with an `id` for each item, made with
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md).
Then each style’s properties are set on the parts chosen for it, each
only on the parts that take it: `fill` on the nodes, but not on the
paths. Without `id`, each style restyles the part it is named for.

The set can also be parts of the diagram, chosen as in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
(e.g., `"latent"` or `indicators_of("Speed")`). Then `.x` is the part
itself as the diagram has it at that step, so the settings can use its
properties. When the parts are paths, variances, or covariances, `.from`
and `.to` are the nodes each one joins. Here the factors are styled
first; then the labels of each factor’s loadings and variances take the
color of its node, and each covariance fades from the color of one
factor to the other’s:

``` r

factor_styles <- ob_style(
  id = c("Visual", "Textual", "Speed"),
  color = c("#A41E35", "#AD7422", "#2B748E"),
  fill = c("#F6E3E6", "#F7EEE4", "#E3F0F3")
)

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text) |>
  restyle_each(
    factor_styles,
    c(.y,
      indicators_of(.y),
      loadings_of(.y),
      variances_of(.y),
      variances_of(indicators_of(.y)))) |>
  restyle_each(
    "latent", 
    c(labels_of(loadings_of(.x)),
      labels_of(variances_of(indicators_of(.x))),
      labels_of(variances_of(.x))), 
    color = .x@color) |>
  restyle_each(
    "covariances", 
    gradient = c(.from@color, .to@color))  
```

![The three-factor model in which each factor and its three indicators
share a fill and border color, the labels of each factor's loadings and
variances are in that color, and each covariance changes color from one
factor's color to the
other's.](lavaan-diagrams_files/figure-html/fig-each-style-1.png)

Figure 35: Each factor and its indicators styled from a set of named
styles, the labels of its paths in the color of its node, and
covariances fading between the colors of the factors they join

### Lining up labels

The labels of loadings are lined up by default:
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
slides each along its path until the labels of paths between the same
two layers sit at the same height. Use
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
to choose other paths, or to move the labels: `position` sets where
along the paths they go (from 0 at the start to 1 at the end), and
`value` sets the coordinate directly. The alignment stays with the
diagram, so
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
keep it. To leave each label at the middle of its path, use
`ob_path_diagram(align_loadings = FALSE)`, or
`align_labels(dg, "loadings", position = NULL)` to remove the alignment
later.

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text) |>
  align_labels("loadings", position = 0.6)
```

![The three-factor model with the loading labels lined up about two
thirds of the way down their
paths.](lavaan-diagrams_files/figure-html/fig-align-1.png)

Figure 36: Loading labels lined up nearer the indicators

### Showing explained variance

[`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md)
divides each variable into the variance the model explains and does not:
a pie in a circle, and stacked bars in other shapes. By default, the
gray part is the variable’s *R*².

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit_g, 
                  labels = replace_subscript_text, 
                  residuals = "none") |>
  show_variance()
```

![The hierarchical model with a gray part in each factor and indicator
for the variance
explained.](lavaan-diagrams_files/figure-html/fig-r2-1.png)

Figure 37: Explained variance in the hierarchical model

With `by = "origin"`, the explained variance is traced back to the
variables where it began, in their colors. Here each indicator has a
share from *g* and a share from what is unique to its own factor:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  {dg_origin <- ob_path_diagram(
    fit_g,
    labels = replace_subscript_text,
    residuals = "none"
  ) |>
    show_variance(
      by = "origin",
      fill = c(
        g = "#D3A9CF",
        Visual = "#8DB7CF",
        Textual = "#F2B880",
        Speed = "#A8CF9A"
      )
    )}
```

![The hierarchical model with each factor and indicator divided into
colored parts for g and for its own
factor.](lavaan-diagrams_files/figure-html/fig-origin-1.png)

Figure 38: Where the variance of each variable began

When the variables where variance began are correlated, some of the
explained variance belongs to no one of them. It is drawn as a gray,
lined part. It can be negative (e.g., with suppression), and then the
variable is left whole, with a warning. The numbers are in `@shares`:

``` r

dg_origin@shares
#> # A tibble: 33 × 4
#>    id    part     source  share
#>    <chr> <chr>    <chr>   <dbl>
#>  1 V_1   source   g      0.454 
#>  2 V_1   source   Visual 0.142 
#>  3 V_1   residual <NA>   0.404 
#>  4 V_2   source   g      0.137 
#>  5 V_2   source   Visual 0.0426
#>  6 V_2   residual <NA>   0.821 
#>  7 V_3   source   g      0.257 
#>  8 V_3   source   Visual 0.0802
#>  9 V_3   residual <NA>   0.662 
#> 10 T_1   source   g      0.200 
#> # ℹ 23 more rows
```

### Showing intervals as the width of paths

[`show_intervals()`](https://wjschne.github.io/ggdiagram/reference/show_intervals.md)
draws each path as wide as its 95% confidence interval, so that size and
precision are seen together. The pale band is as wide as the end of the
interval farthest from zero, and the dark band is as wide as the end
nearest zero. A path without a dark band has an interval that includes
zero. Bands need more room than arrows do, so the layers are further
apart here:

``` r

dg_intervals <- sem(
  "x4 ~ x1 + x2 + x3 + ageyr
   x7 ~ x1 + x2 + x3 + ageyr + x4",
  HolzingerSwineford1939
) |>
  ob_path_diagram(
    labels = c(
      x1 = "Visual",
      x2 = "Cubes",
      x3 = "Paper",
      ageyr = "Age",
      x4 = "Textual",
      x7 = "Speed"
    ),
    residuals = "none",
    node_sep = 0.8,
    layer_sep = 2.6
  ) |>
  show_intervals()

ggdiagram(font_family = my_font, font_size = 15) +
  dg_intervals
```

![Visual, cubes, paper, and age predict textual and speed, and textual
predicts speed. Each path is a pale band with a narrower dark band in
it. The dark bands of visual to textual and textual to speed are the
widest. Four have no dark
band.](lavaan-diagrams_files/figure-html/fig-intervals-1.png)

Figure 39: Paths as wide as their confidence intervals

Say what the widths mean in the figure’s note. The text is in
`@interval_note`:

``` r

cat(dg_intervals@interval_note)
```

The width of a path shows the 95% confidence interval of its
standardized estimate: the pale band is as wide as the end farthest from
0, and the dark band is as wide as the end nearest 0. A path with no
dark band has an interval that includes 0. Red paths are positive, and
blue paths are negative.

The intervals are those of the standardized estimates, because widths
can be compared only on a common scale. The widest band sets the scale.
To compare figures, give them the same `limit`, the standardized value
that the widest band (`width`, in millimeters) stands for. Groups in one
diagram already share a scale.

Only regressions have bands, unless you choose others, as in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):

``` r

show_intervals(dg_intervals, paths_to("x7"), limit = 0.5)
```

### Listing indirect effects

[`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md)
lists the effects that a model defines with `:=`, each with its estimate
and 95% confidence interval. An indirect effect is named by the
variables it goes through, so label the paths in the model and define
the effects with the labels:

``` r

model_effects <- "
x4 ~ a1*x1
x7 ~ a2*x1 + d*x4
grade ~ b1*x4 + b2*x7 + c*x1
ind1 := a1*b1
ind2 := a2*b2
ind3 := a1*d*b2
indirect := ind1 + ind2 + ind3
total := indirect + c
"
dg_effects <- sem(model_effects, HolzingerSwineford1939) |>
  ob_path_diagram(
    labels = c(
      x1 = "Visual",
      x4 = "Textual",
      x7 = "Speed",
      grade = "Grade"
    ),
    residuals = "none"
  )

ggdiagram(font_family = my_font, font_size = 16) +
  show_effects(dg_effects)
```

![Visual predicts textual and speed, textual predicts speed, and all
three predict grade. Below the diagram is a list of three indirect
effects, their total, and the total effect, with confidence
intervals.](lavaan-diagrams_files/figure-html/fig-effects-1.png)

Figure 40: Indirect and total effects in a serial mediation model

A sum is called a total effect only if it includes every route from one
variable to the other. Other effects, such as a difference between two
indirect effects, have the name they have in the model. Choose effects
by name, and give them other names with `labels`:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  show_effects(
    dg_effects,
    c("ind1", "total"),
    labels = c(ind1 = "Through textual ability", total = "**Total effect**")
  )
```

![The serial mediation model, with only the effect through textual
ability and the total effect
listed.](lavaan-diagrams_files/figure-html/fig-effects-named-1.png)

Figure 41: Two effects with names of their own

If the model was fit with `se = "bootstrap"`, the intervals are those of
the bootstrap. The numbers are in `@effects`:

``` r

dg_effects@effects
#> # A tibble: 5 × 8
#>   name     kind           route      formula     est ci.lower ci.upper estimates
#>   <chr>    <chr>          <chr>      <chr>     <dbl>    <dbl>    <dbl> <chr>    
#> 1 ind1     indirect       x1 -> x4 … a1*b1   4.15e-2 -0.00225   0.0852 std.all  
#> 2 ind2     indirect       x1 -> x7 … a2*b2   6.18e-4 -0.0382    0.0394 std.all  
#> 3 ind3     indirect       x1 -> x4 … a1*d*b2 2.09e-2  0.00417   0.0377 std.all  
#> 4 indirect total indirect x1 -> gra… ind1+i… 6.30e-2  0.00589   0.120  std.all  
#> 5 total    total          x1 -> gra… indire… 1.72e-1  0.0629    0.281  std.all
```

### Outlining parts

[`ob_outline()`](https://wjschne.github.io/ggdiagram/reference/ob_outline.md)
draws a region around variables, named after the diagram as in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md).
Add it before the diagram, so that it is behind the variables:

``` r

dg_regions <- ob_path_diagram(fit, labels = replace_subscript_text)

region <- function(factor, fill) {
  ob_outline(
    dg_regions, factor, indicators_of(factor),
    type = "hull", fit_sep = 0.2, fill = fill
  )
}

ggdiagram(font_family = my_font, font_size = 16) +
  region("Visual", "#DEEFEC") +
  region("Textual", "#FFF2E8") +
  region("Speed", "gray92") +
  dg_regions |> 
  omit(c(
    labels_of("loadings"), 
    labels_of("covariances"),
    "variances"))
```

![The three-factor model with a pale region behind each factor and its
three indicators.](lavaan-diagrams_files/figure-html/fig-outline-1.png)

Figure 42: Each factor and its indicators in a region of its own

### Removing parts

[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
removes paths, variances, or covariances, chosen as in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md).
It can also remove only their labels (e.g.,
`omit(dg, labels_of("loadings"))`). The rest of the diagram stays where
it is.

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_path_diagram(fit, labels = replace_subscript_text) |>
  omit(c("covariances", "observed variances"))
```

![The three-factor model with no covariances between the factors and no
variances on the
indicators.](lavaan-diagrams_files/figure-html/fig-omit-1.png)

Figure 43: The factor model without its covariances and residual
variances

## Adding other objects

The parts of a diagram are ordinary shapes, so other objects can be
placed beside them. To refer to the diagram later in the same chain,
assign it inside curly braces as it is added. Here a brace groups the
speeded tests, and its label explains them:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  {
    dg <- ob_path_diagram(
      fit,
      residuals = "none",
      labels = replace_subscript_text
    )
  } +
  ob_brace(
    dg@observed["S_3"]@southeast,
    dg@observed["S_1"]@southwest,
    offset = 0.3,
    depth = 0.4,
    label = "Speeded tests"
  )
```

![The three-factor model with ellipses for factors and rectangles for
indicators; a brace under the Speed indicators is labeled Speeded
tests.](lavaan-diagrams_files/figure-html/fig-combine-1.png)

Figure 44: A path diagram with a brace

A rectangle (or ellipse) can be drawn around a group of nodes with
`fit`. Here a shaded, rounded box frames the indicators of `Textual`.
Added before the diagram, it is drawn behind it.

``` r

dg <- ob_path_diagram(fit, residuals = "none", labels = replace_subscript_text)

verbal <- ob_rectangle(
  fit = dg@observed[c("T_1", "T_2", "T_3")],
  fit_sep = 0.15,
  vertex_radius = 0.25,
  color = NA,
  fill = "gray90"
)

ggdiagram(font_family = my_font, font_size = 16) +
  verbal +
  dg +
  ob_label("Verbal tests") |>
  place(verbal, where = "below", sep = 0.1)
```

![The three-factor model with a light gray rounded box behind the three
Textual indicators, labeled Verbal tests below
it.](lavaan-diagrams_files/figure-html/fig-fitnodes-1.png)

Figure 45: A path diagram with the indicators of one factor framed

## A complete example

Putting the steps together, this chain draws the hierarchical model with
descriptive names, one color for each factor, and each factor’s loadings
in its color. The variances of the wide boxes are widened with `theta`,
an argument of
[`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md).

``` r

test_names <- c(
  V_1 = "Visual<br>Perception",
  V_2 = "Cubes",
  V_3 = "Lozenges",
  T_1 = "Paragraph<br>Comp.",
  T_2 = "Sentence<br>Comp.",
  T_3 = "Word<br>Meaning",
  S_1 = "Addition",
  S_2 = "Counting<br>Dots",
  S_3 = "Curved<br>Capitals"
)
factor_colors <- class_color(c(
  g = "gray20",
  Visual = "#A41E35",
  Textual = "#AD7422",
  Speed = "#2B748E"
))

ggdiagram(font_family = my_font, font_size = 11.5) +
  ob_path_diagram(
    fit_g,
    labels = c(
      test_names,
      Visual = "Spatial",
      Textual = "Verbal",
      g = "*g*"
    ),
    latent = redefault(ob_ellipse, a = 3.2 * .8, b = 2 * .8),
    observed = redefault(
      ob_rectangle,
      width = 3.2,
      height = 2,
      vertex_radius = 0.2
    ),
    node_sep = 0.3,
    layer_sep = 4
  ) |>
  restyle_each(
    factor_colors,
    c(
      .y,
      labels_of(.y),
      variances_of(.y),
      labels_of(variances_of(.y)),
      loadings_of(.y),
      indicators_of(.y),
      labels_of(indicators_of(.y)),
      variances_of(indicators_of(.y)),
      labels_of(variances_of(indicators_of(.y)))
    ),
      color = .x
  ) |>
  restyle_each(factor_colors, 
               c(.y, indicators_of(.y)), 
               fill = .x@lighten(0.8)) |>
  restyle("latent labels", fontface = "bold", size = 18) |>
  restyle("observed labels", lineheight = 0.95) |> 
  align_labels(position = 0.47)
```

![A general factor above three colored factors, Spatial, Verbal, and
Speed, each above its tests with descriptive names; each factor's
loadings are drawn in its
color.](lavaan-diagrams_files/figure-html/fig-complete-1.png)

Figure 46: A hierarchical model of cognitive abilities, styled in one
chain

## Under the hood

The diagram is an `ob_path_diagram` object. Its parts are properties,
which you read and change with `@`, as with any other ggdiagram object:

| Property | Contents |
|----|----|
| `observed` | an `ob_ellipse` holding the observed variables |
| `latent` | an `ob_circle` holding the latent variables |
| `paths` | loadings and regressions |
| `variances` | variances and residual variances |
| `covariances` | covariances |
| `errors`, `error_labels` | error nodes and their labels (with `residuals = "error"`, or another style with errors) |
| `corner_labels` | numbers at the corners of variables (e.g., with `residuals = "amos"`) |
| `intercepts` | intercept triangles and their paths |
| `layout` | the position of each variable |
| `variables` | each variable’s name, type, and role (indicator, factor, outcome, or predictor) |
| `data` | the lavaan parameter table the diagram was made from |

Every node has its variable’s name as its `id`, and every path,
variance, and covariance has its id in lavaan syntax, so any part can be
read or changed directly:

``` r

dg <- ob_path_diagram(fit)
dg@latent["Speed"]@center
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1   7.2  4.99
dg@paths@id
#> [1] "Visual =~ V_1"  "Visual =~ V_2"  "Visual =~ V_3"  "Textual =~ T_1"
#> [5] "Textual =~ T_2" "Textual =~ T_3" "Speed =~ S_1"   "Speed =~ S_2"  
#> [9] "Speed =~ S_3"
```

``` r

dg@latent["Speed"]@fill <- "gray90"
dg@paths@color <- ifelse(
  startsWith(dg@paths@id, "Speed =~"),
  "#A41E35",
  "gray75"
)

ggdiagram(font_family = my_font, font_size = 16) + dg
```

![The three-factor model with the Speed node shaded and its loadings in
red, and the other loadings in light
gray.](lavaan-diagrams_files/figure-html/fig-edit-1.png)

Figure 47: One factor highlighted by changing the diagram’s properties

Styles set with `@`, and the text of labels, are kept when parts are
redrawn (e.g., by
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)),
until
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
sets them again. Other changes to a path, such as its ends, are not, so
for those, use
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
(e.g., with `to = "north"`). Moving a node with `@` (e.g.,
`dg@observed["V_1"]@center <- ob_point(-6, 0)`) redraws its paths,
variance, and covariances, as
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
does.

## Current limits

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
draws lavaan models with one or two levels, and lme4 models with one
grouping variable and one set of random effects. With three or more
random slopes, the covariances of the random effects crowd each other;
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md) can
remove some of them. It stops with a clear message for lavaan models
with more than two levels, and it does not draw thresholds or defined
parameters. Intercepts are drawn when they are written in the model
syntax (or with `intercepts = TRUE`).

In large models, labels of neighboring paths can crowd each other. More
room (`node_sep` and `layer_sep`), labels lined up farther along their
paths
([`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)),
a larger figure, or smaller text can help. Very short paths get smaller
arrowheads so that they are still drawn; to change the size of all
arrowheads, use
[`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md).
