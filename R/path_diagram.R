# Path diagrams from lavaan models ----
#
# Design: dev/lavaan-design.md. `path_layout()` places the variables of a
# model; `ob_path_diagram()` builds the objects from it.

# ob_path_diagram class ----

# The parts of a diagram, in the order they are drawn
path_diagram_part_names <- c(
  "bands",
  "covariances",
  "variances",
  "paths",
  "errors",
  "intercepts",
  "observed",
  "latent",
  "composites",
  "error_labels",
  "corner_labels",
  "effect_labels"
)

# Setting the observed or latent nodes (e.g., with `place()`, or
# `dg@observed["x1"]@center <- ...`) redraws what is attached to any node
# that moved
path_node_setter <- function(part) {
  force(part)
  function(self, value) {
    old <- S7::prop(self, part)
    S7::prop(self, part) <- value
    if (is.null(old) || is.null(value)) {
      return(self)
    }
    if (length(S7::prop(self, "groups")) > 0) {
      self <- path_pass_on(self, part, old, value)
    }
    lay <- S7::prop(self, "layout")
    if (nrow(lay) == 0) {
      return(self)
    }
    k <- match(value@id, lay$id)
    moved <- value@id[
      !is.na(k) &
        (abs(value@center@x - lay$x[k]) > 1e-9 |
          abs(value@center@y - lay$y[k]) > 1e-9)
    ]
    # all the nodes that moved are redrawn together, once
    if (length(moved) > 0) {
      self <- path_after_move(self, moved)
    }
    self
  }
}


#' Read a part of a diagram that moving nodes redraws
#'
#' Connectors that wait to be redrawn (path_deferred()) are redrawn when a
#' part that this changes is read: once, as `path_drawn()` keeps the result.
#' @param part one of `path_waiting_parts`
#' @keywords internal
#' @noRd
path_part_getter <- function(part) {
  force(part)
  function(self) {
    waiting <- attr(self, "waiting", exact = TRUE)
    if (!is.null(waiting)) {
      self <- path_drawn(waiting)
    }
    S7::prop(self, part)
  }
}

# Setting any other part (e.g., `dg@paths@color <- "gray40"`) in a diagram
# with several groups changes it in each group
path_part_setter <- function(part) {
  force(part)
  function(self, value) {
    if (part %in% path_waiting_parts) {
      self <- path_settle(self)
    }
    old <- S7::prop(self, part)
    S7::prop(self, part) <- value
    if (!is.null(old) && !is.null(value) && length(S7::prop(self, "groups")) > 0) {
      self <- path_pass_on(self, part, old, value)
    }
    self
  }
}

#' Each variable's name, type, and role in the model
#' @keywords internal
#' @noRd
path_variable_roles <- function(x) {
  x <- path_unread(x)
  lay <- x@layout
  pt <- x@data
  latents <- unique(pt$lhs[pt$op == "=~"])
  indicators <- unique(pt$rhs[pt$op %in% path_indicator_ops])
  outcomes <- unique(pt$lhs[pt$op == "~"])
  # (a moderator predicts, even without a path of its own)
  moderators <- lapply(x@recipes, \(r) if (r$role == "moderation") r$vars[1])
  predictors <- unique(c(pt$rhs[pt$op == "~"], unlist(moderators)))
  role <- ifelse(
    lay$id %in% latents,
    "factor",
    ifelse(
      lay$id %in% indicators,
      "indicator",
      ifelse(
        lay$id %in% outcomes,
        "outcome",
        ifelse(lay$id %in% predictors, "predictor", "other")
      )
    )
  )
  role[lay$type == "composite"] <- "composite"
  # in a multilevel model
  if (length(x@levels) == 0) {
    role[lay$type == "latent" & role != "factor"] <- "coefficient"
  }
  role[lay$type == "intercept"] <- "intercept"
  # in a two-level lavaan model
  scores <- unlist(lapply(x@recipes, \(r) if (r$role == "part") r$vars[2]))
  role[lay$id %in% scores] <- "scores"
  tibble::tibble(id = lay$id, type = lay$type, role = role)
}

# ob_path_diagram ----

#' Path diagrams from lavaan and lme4 models
#'
#' Makes a path diagram of a lavaan model, or of a multilevel model fitted
#' with [lme4::lmer()], as ordinary ggdiagram objects:
#' nodes for the observed and latent variables, paths for loadings and
#' regressions, and variances and covariances, labeled with the estimates.
#' Add it to a plot with `ggdiagram() + ob_path_diagram(fit)`. Its parts
#' are ordinary ggdiagram objects, so they can be read and changed with `@`
#' (e.g., `dg@paths@color <- "gray40"`, or `dg@latent["speed"]@fill <-
#' "firebrick"`). Moving a node (e.g., with [place()], or by setting its
#' `@center`) redraws the paths, variances, covariances, error node, and
#' intercept attached to it. To change parts by their place in the model,
#' use [restyle()], [omit()], and [align_labels()].
#'
#' The variables are placed in layers. In a model with latent variables,
#' indicators form the first layer, each latent variable is one layer beyond
#' its indicators, and the regressions among the latent variables order
#' their row, predictors before outcomes, as in most published SEM figures.
#' A regression or covariance between variables that are not neighbors in
#' their row curves over the ones in between. In a model without latent
#' variables, the layers run from the variables with no predictors to the
#' last outcome. In serial mediation with two mediators and a path that skips
#' one, the mediators are raised (or, in a column, to the left), so that every
#' path is straight. Of other paths that curve over variables in a line, longer
#' ones rise higher.
#'
#' A chain of five or more observed variables, one in each layer, is too wide
#' for a page as a row. It goes down like stairs instead (right, down, right,
#' down), so that paths that skip a variable are straight, too. The variables
#' are wide enough for their names, unless `observed` is given. Set `direction`
#' (e.g., `"right"`) for a row. A chain in which a path skips two or more
#' variables, or with covariances, is a row in any case.
#'
#' Each latent variable is centered over the indicators that
#' load on it most, and each indicator group stays together.
#'
#' Observed causes of latent variables (e.g., in a MIMIC model) are one layer
#' beyond them, across from the indicators, and centered over their outcomes.
#' They share the latent variables' row instead if they also predict an observed
#' variable, or if a higher-order latent variable is in the way. With
#' `direction = "left"`, causes are on the left and indicators on the right.
#'
#' Growth factors are in order of the power of time (intercept, slope,
#' acceleration), whatever their order in the syntax, with the waves in order
#' below them. They are recognized by their fixed loadings: they load on the
#' same variables, and those of the intercept are all the same. With up to
#' six waves, the factors are as far apart as the waves are, with circles of
#' the same area as the waves (if their names fit), and the labels of their
#' loadings are evenly spaced on one line above the waves. Giving `node_sep`,
#' `layer_sep`, `node_spacing`, or `layer_spacing`, or `align_loadings =
#' FALSE`, turns this off.
#'
#' The general factor of a bifactor model is across from the group factors, on
#' the other side of the indicators, so that their loadings do not cross. A
#' general factor loads on every indicator of all the other latent variables,
#' of which there are at least two, and has no regressions or covariances.
#' Covariances fixed at 0 (e.g., with `orthogonal = TRUE` in lavaan) are not
#' drawn in these models. With `direction = "down"`, the general factor is on
#' top.
#'
#' In a model with feedback loops (a nonrecursive model, such as `y1 ~ y2`
#' with `y2 ~ y1`), the variables of a loop share a layer. Two paths between
#' the same two variables are drawn side by side.
#'
#' The label of a regression is in the middle of its path, unless it would
#' cover another path, label, or node there, as where the paths of a
#' cross-lagged model meet. Then it slides along its path to the nearest
#' place that covers the least, when the diagram is made and when its parts
#' are moved, restyled, or omitted. In a crowded model, some labels can still overlap; a
#' larger `layer_sep` gives them more room. To put a label somewhere else, use
#' `restyle(dg, "y ~ x label", position = 0.5)`, or line labels up with
#' [align_labels()]; labels placed by either stay there.
#'
#' Intercepts (`~1`) are drawn as triangles labeled `1`, each with a path to
#' its variable, beside the variable's variance (see `intercepts`).
#'
#' Thresholds (`|`) are not drawn. Defined effects (`:=`), such as
#' indirect effects, are in `@effects`, and [show_effects()] lists them.
#'
#' @section Composites:
#' A composite (`C <~ x1 + x2 + x3`) is a hexagon. Its indicators make it, so
#' the arrows run from them to it, labeled with their weights. Except for that,
#' it is laid out like a latent variable. Its ids are like those of lavaan
#' (e.g., `"C <~ x1"`), and in [restyle()] and [omit()], `"composites"` chooses
#' the hexagons, `"weights"` the arrows, and `"weight labels"` their labels.
#'
#' The variances and covariances of the observed variables that make up a
#' composite are not drawn, because the model does not estimate them, and they
#' would hide the rest. If readers might take them for 0, say in the figure's
#' note that they are left out. `composite_covariances = TRUE` draws them, and
#' so does writing them in the model syntax. The variance of a composite is drawn
#' if it has predictors, as what they do not explain. Otherwise, it follows from
#' the indicators.
#'
#' @section Columns:
#' A small model in which latent variables predict others is laid out in two
#' columns, so that its effects are straight: the variables with no predictors
#' are on the left, and those they predict, directly or through others, are on
#' the right. The indicators of each variable are on its outer side.
#'
#' By default, this is so if `direction` is not given, each column has one or
#' two variables, and at least one variable has two or more predictors. In
#' models with moderators, covariances of indicators, or paths both ways between
#' two variables, the latent variables are in one row, as they are in larger
#' models, whose columns would be too tall for a page.
#'
#' With `columns = TRUE`, a model with more variables in a column is laid out
#' this way, too. With `columns = FALSE`, or any `direction`, the latent
#' variables are in one row. Models without regressions among latent variables,
#' and those with moderators, higher-order latent variables, or indicators that
#' load on more than one, cannot have columns. `node_sep` is the gap between
#' indicators. `layer_sep` is the gap between a latent variable and its
#' indicators, and, if it is given, between the columns, too (3.6, or more for
#' long labels, if it is not).
#'
#' @section Moderators:
#' lavaan has only the product of two variables (e.g., `y ~ x + w + x:w`), but
#' a diagram of moderation has an arrow from the moderator to the path that
#' it changes. Such a product is drawn that way: the second variable of the
#' product (here, `w`) points at the path from the first one (`x`) to the
#' outcome, and the arrow has the label the product's path would have. To
#' make `x` the moderator, write `w:x`, or use `moderators = "x"`.
#'
#' Moderators that nothing predicts go outside the other paths, on the side
#' where their arrows cross the fewest. Their variances, covariances, and
#' intercepts, and those of the products, are left out of the diagram, but
#' they are still in `@data`. With `moderators = FALSE`, the products are
#' observed variables, and nothing is left out. (In `@layout`, these
#' moderators have no `rank` or `order`.)
#'
#' The arrow has the id of the product's path (e.g., `"y ~ x:w"`). It
#' follows its path when variables are moved, and
#' `restyle(dg, "y ~ x:w", to_position = 0.5)` sets where along the path it
#' ends. Removing the moderator's own path (e.g., `omit(dg, "y ~ w")`) makes
#' a conceptual diagram.
#'
#' A product stays an ordinary variable if it has three or more variables,
#' if its first variable does not predict the same outcomes, or if it does
#' anything else in the model than predict. So does a product computed in the
#' data (e.g., a column `xw`).
#'
#' @section Panel models:
#' With `waves = TRUE`, a model of one or two variables measured repeatedly is
#' laid out by wave: each wave is a column, from left to right, and each
#' variable has a row. The variables can be latent or observed. The indicators
#' of a latent variable are on the outer side of its row, and a latent variable
#' that spans the waves (e.g., a random intercept) is beyond them. This suits
#' cross-lagged panel models, with or without random intercepts, and
#' autoregressive models.
#'
#' The waves are found from the regressions: the variables with no predictors
#' are the first wave, those they predict are the next, and so on. Variables of
#' neighboring waves with the most similar names (e.g., `anx1` and `anx2`) are in
#' the same row. If this does not suit the model, `waves` is a list with the
#' names of the variables in each wave, in the order of the rows (e.g.,
#' `list(c("anx1", "dep1"), c("anx2", "dep2"))`), with `NA` for a variable that
#' was not measured in a wave.
#'
#' Variances and covariances fixed at 0 are not drawn. Random-intercept models
#' have many (e.g., the residual variances of the observed variables), so a note
#' to the figure should say that they are 0. Covariances of residuals join the
#' variables, even with `residuals = "error"`. `layer_sep` is also the gap
#' between waves and between the two rows (3.5, or more for long labels, if it is
#' not given). A model with random intercepts is about as tall as it is
#' wide, and its labels need a large figure (e.g., 9 by 8 inches).
#'
#' Models with three or more variables in each wave, with moderators, or with
#' other variables (e.g., covariates) are an error.
#' @section Several groups:
#' A model fitted to several groups (e.g., `lavaan::cfa(model, data, group =
#' "school")`) has a diagram for each group, all with the same layout, in
#' facets. The variable of the facets is `.group`, so
#' `+ ggplot2::facet_wrap(~.group, nrow = 1)` arranges them otherwise.
#' With `groups = "combined"`, one diagram has the estimates of all the
#' groups on each path (e.g., `.45 / .62`), or one number where they are the
#' same. A dash stands for a group without the parameter.
#'
#' [restyle()], [omit()], [place()], and the other functions that change a
#' diagram change it in every group. `restyle()`, [restyle_each()], and
#' `omit()` take the names of groups in `group` to change only those (e.g.,
#' `restyle(dg, "x4", fill = "gold", group = "Pasteur")`). The diagram of one
#' group is `dg@groups[["Pasteur"]]`. The other properties of the diagram,
#' such as `@paths`, show the first group, and a style set in them with `@`
#' is set in every group.
#'
#' The keyword `"equal"` chooses the parameters held equal across the groups,
#' `"fixed"` those fixed to the same value in all of them, and `"free"` the
#' others (e.g., `restyle(dg, "free", color = "firebrick")`). `"equal
#' labels"`, `"fixed labels"`, and `"free labels"` choose their labels.
#' Parameters held equal are equal only before they are standardized, so use
#' `estimates = "est"` to show that they are.
#'
#' @section Several models:
#' A list of models (e.g., `list(Full = fit1, Partial = fit2)`) has a diagram
#' for each, in facets with the names of the list. Each variable is in the
#' same place in all of them, so that what differs can be seen. The models
#' can be fits, parameter tables, or syntax, but not multilevel models or
#' models with several groups. Whether they are nested, or were fitted to the
#' same data, is not checked.
#'
#' A path that is in another model but not in this one, or that this one fixes
#' at 0, is dashed and gray, without a number. `@model_note` has a sentence
#' that says so, for the figure's note. A variable that a model does not
#' have is not drawn, and its place is empty. Two variables joined by a
#' covariance in one model and a path in another have no dashed line.
#'
#' The keyword `"missing"` chooses the dashed paths, and `"differing"` the
#' paths that are drawn but that not every model has. For example,
#' `omit(dg, "missing")` leaves out the dashed paths, and `restyle(dg,
#' "differing", color = "firebrick")` colors the others.
#'
#' `fit_measures = c("chisq", "cfi", "rmsea")` puts these below the names of
#' fitted models. With `groups = "combined"`, one diagram has the estimates of
#' all the models on each path (e.g., `.45 / .62`), with a dash for a model
#' without the path. The functions that change the groups of a diagram change
#' models in the same way, with the names of models in `group`.
#'
#' @section Colors:
#' With a [color_theme()] (e.g., `options(ggdiagram.theme = "ocean")`),
#' colors show how the variables go together. `color_by` chooses how:
#'
#' * `"construct"`: each latent variable has a color, and so do its
#'   indicators, their variances, and the loadings between them. An indicator
#'   of several latent variables is neutral, but each of its loadings has the
#'   color of its latent variable. A general factor, and latent variables whose
#'   indicators are all latent, are neutral.
#' * `"role"`: latent variables have a fill of their own. In models without
#'   them, variables that only predict have one, and so do variables that are
#'   only predicted. Those that do both have the main fill.
#' * `"variable"`: each variable has a color, and so do its variance and the
#'   paths from it.
#' * `"none"`: all variables have the main fill.
#'
#' If `color_by` is not given, a model with two or more latent variables is
#' colored by construct, if the theme has enough colors, and other models by
#' role. Without a theme, giving `color_by` uses the colors of `"ocean"`, or
#' `"slate"` on a dark page. Colors set in the functions that make the parts
#' (e.g., `latent = redefault(ob_latent, fill = "gold")`) are kept, and
#' [restyle()] changes the others. Multilevel models have only the main fill.
#'
#' @section Two-level lavaan models:
#' A lavaan model with two levels (`level:` in its syntax) is one diagram,
#' with the between level (e.g., schools) above and the within level (e.g.,
#' students) below, each on a band with its name. A variable in the model at
#' both levels is split into a part for each, as lavaan does: the circles
#' `y_B` and `y_W`, with an arrow from each to the box `y`, the scores. A
#' latent variable with the same name at both levels is also `f_B` and `f_W`,
#' as the two are different variables. For example:
#'
#' ```r
#' model <- "
#'   level: students
#'     read ~ .4*effort
#'   level: schools
#'     read ~ .5*effort + .3*size
#' "
#' ggdiagram() + ob_path_diagram(model)
#' ```
#'
#' In `labels`, a name goes with both parts of its variable
#' (`c(read = "Reading")`), unless a part has one of its own
#' (`c(read_B = "School<br>Mean")`). The levels are named as they are in the
#' syntax, or `Within` and `Between` if they are numbers there.
#' `labels = c(within = "Students", between = "Schools")` names them, whatever
#' they are in the syntax.
#'
#' The scores are left out where there is no room for them between the levels
#' (two variables with parts at both levels are side by side in a layer), or
#' with `scores = FALSE`, which makes a smaller diagram. The keyword
#' `"score paths"` chooses the arrows to the scores in [restyle()] and others.
#' The bands follow the parts that are on them. Change how they look with
#' `@bands` (e.g., `d@bands@fill <- c("gray95", "gray90")`, for the between
#' and the within level), or remove them with `d@bands <- NULL`.
#'
#' A random slope (`y ~ rv("s")*x` in the within level) is a variable of the
#' between level, so it is a circle there, with its variance and what predicts
#' it. The path that it belongs to has its name and a dot, with no number. The
#' average slope is the intercept of the circle, which is drawn unless
#' `intercepts = FALSE`. lavaan has no standardized estimates for these models,
#' so the diagram of a fitted one has the unstandardized estimates, and
#' [show_variance()] and [show_intervals()] cannot be used with it.
#'
#' `direction` and `waves` cannot be used with two-level models. Those with
#' several groups are not supported yet.
#'
#' @section Multilevel models:
#' A model fitted with [lme4::lmer()] is drawn in the style of Curran and
#' Bauer (2007). The level-1 predictors are on the left, the outcome is on
#' the right, and the level-2 predictors (those with one value in each group)
#' are on top. The triangles `1_1` and `1_2` are the intercepts of the two
#' levels. Each intercept or slope that varies among groups, or depends on a
#' level-2 predictor, is a circle on its path, with its random effect as an
#' error node. An interaction of predictors from different levels (e.g.,
#' `x:w`) is a path from the level-2 predictor to the slope of the other
#' one (`"b_x ~ w"`).
#'
#' For example:
#'
#' ```r
#' fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
#' ggdiagram() + ob_path_diagram(fit, estimates = "symbols")
#' ```
#'
#' Coefficients have ids such as `"b_x"` and `"b_intercept"`. They are the
#' `latent` nodes, and stay on their paths when other variables move. One
#' that is moved itself stays where it is put.
#'
#' For these models, `estimates` is `"est"` (the default), `"symbols"`
#' (Greek letters, such as the \eqn{\gamma_{01}} of a path), or `"none"`,
#' and `residuals` is `"error"` (the default) or `"none"`. Variances and
#' covariances are shown, not standard deviations and correlations.
#' `node_sep` is the distance between the rows of level-1 predictors, and
#' `layer_sep` the distance from them to the outcome. The diagram always
#' runs to the right with its intercepts, and has no significance stars.
#' Models with more than one grouping variable, or more than one set of
#' random effects (e.g., `(x || group)`), are not supported yet.
#' @references Curran, P. J., & Bauer, D. J. (2007). Building path diagrams
#'   for multilevel models. *Psychological Methods*, *12*(3), 283--297.
#'   \doi{10.1037/1082-989X.12.3.283}
#' @param model a lavaan fit object, lavaan model syntax, a lavaan
#'   parameter table, or a multilevel model fitted with [lme4::lmer()] (see
#'   the section below). Estimates are shown only when it has them: a fit, a
#'   table with estimate columns, or syntax with coefficients. Syntax whose
#'   loadings, regressions, and covariances all have coefficients from -1 to
#'   1 (e.g., `"F =~ .7*x1 + .8*x2"`) is taken as a standardized model and
#'   completed with [simstandard::model_complete()], which adds the
#'   residual variances, unless the syntax sets variances itself; other
#'   coefficients in syntax are shown as given. A list of two or more models
#'   draws them all in one layout. See the section Several models.
#' @param direction direction from the first layer to the last: `"up"`,
#'   `"right"`, `"down"`, or `"left"`. The default is `"up"` for models with
#'   latent variables and `"right"` for models without them (in steps down, for
#'   a long chain of variables, and in columns, for some small models; see
#'   `columns`).
#' @param estimates which estimates label the paths, variances, and
#'   covariances: `"std.all"` (standardized), `"est"` (unstandardized),
#'   `"std.lv"` (latent variables standardized), or `"none"` (or `FALSE`).
#'   The default is `"std.all"` when `model` has estimates and `"none"` when
#'   it does not.
#'   Where no number is shown, a parameter named in the model syntax (e.g.,
#'   `a` in `y ~ a*x`) is labeled with its name. Unstandardized estimates
#'   have two decimals (`0.78`), but a parameter fixed in the model shows
#'   the value it was fixed to, as it would be written (`1`, `0.5`), so that
#'   set and estimated values can be told apart (e.g., the loadings of a
#'   growth model, or a marker loading fixed at 1).
#' @param residuals how residual variances are drawn: `"variance"` (a
#'   double-headed arrow on the variable), `"error"` (an error node with a
#'   path to each variable that has predictors or is an indicator, labeled
#'   with the residual variance just beyond it), `"arrow"` (a short arrow
#'   from the residual variance), or `"none"` (or `FALSE`). With these,
#'   variables with no predictors get variance arrows unless `residuals =
#'   "none"`. Or a notation: `"ram"`, `"lisrel"`, or `"amos"`. The names,
#'   numbers, and other details of a style are set with [residual_style()].
#'   The option `ggdiagram.residuals` changes the default (see
#'   [ggdiagram_options]).
#' @param intercepts which intercepts (`~1`) are drawn: `NULL` (the default)
#'   draws those written in the model syntax (e.g., `i ~ 1` in a growth
#'   model), not those lavaan adds (e.g., with `meanstructure = TRUE`);
#'   `TRUE` draws all of them, and `FALSE` none.
#' @param signif if `TRUE`, stars mark estimates by their p-values (`*`
#'   below .05, `**` below .01, `***` below .001). To style paths by
#'   their p-values, see [nonsignificant_paths()].
#' @param labels node labels: a named character vector (e.g.,
#'   `c(x1 = "Visual<br>Perception")`), in which variables not named keep
#'   their names, or a function (or a formula, as in [rlang::as_function()])
#'   that is given the names of all variables, observed and latent, and
#'   returns their labels (e.g., `\(x) gsub("_", " ", x)` or `~ toupper(.x)`).
#'   A function returning `NA` for a variable keeps its name. Labels can use
#'   markdown, as in [ob_label()]. A name or label that is too wide for its
#'   node is broken into lines, at spaces, after underscores, periods, hyphens,
#'   slashes, and colons, and before capitals (e.g., `readingSpeed`), unless it
#'   has a tag (e.g., `<br>`). An underscore where a line ends is left out. Whether it is too wide is estimated for text of
#'   11 points in a figure 7 inches wide. If a single word is too wide, use a
#'   larger figure or smaller text (e.g.,
#'   `restyle(dg, "observed labels", size = 9)`).
#' @param path_labels `NULL`, or a function (or a formula) that is given
#'   the text of the labels of all paths, variances, covariances,
#'   intercepts, and error nodes, as they would be shown (estimates such as
#'   `".85"`, or the names of parameters such as `"gamma_1"`), and returns
#'   their text (e.g., `path_labels = replace_greek_text`). It is applied
#'   before the layout makes room for the labels, and the text is kept when
#'   the diagram is redrawn (e.g., by [place()]). A function returning `NA`
#'   for a label keeps its text.
#' @param align_loadings if `TRUE` (the default), the labels of loadings
#'   are lined up with [align_labels()], so that those between the same two
#'   layers sit at the same height (or the same `x` when the layers run side
#'   by side). Use `FALSE`, or later `align_labels(dg, "loadings", position
#'   = NULL)`, to leave each label at the middle of its path. Aligned labels
#'   that would crowd their neighbors (e.g., `estimates = "est"` with
#'   `signif = TRUE`) are moved toward the indicators, up to 70% of the
#'   way, where the paths are further apart. How much room labels need is
#'   estimated for text at about 11 points in a figure 7 inches wide; in a
#'   large model, labels can still crowd. Then use a wider figure, a
#'   smaller `font_size` in [ggdiagram()], or [align_labels()].
#' @param observed,latent,composite,error functions that make the nodes, called with
#'   `center`, `label`, and `id`. Use [redefault()] to style them (e.g.,
#'   `latent = redefault(ob_latent, fill = "gray90")`).
#' @param intercept function that makes the triangles of intercepts, called
#'   with `label` (`"1"`) and `id`, such as [ob_intercept()] or a
#'   [redefault()] of it (the default is white with a black border)
#' @param path function that makes loadings and regressions, called with
#'   `from`, `to`, `label`, and `id`, such as [connect()] or a [redefault()]
#'   of it
#' @param variance,covariance functions that make variances and
#'   covariances, such as [ob_variance()] and [ob_covariance()] or
#'   [redefault()]s of them (e.g., `covariance = redefault(ob_covariance,
#'   arc_bend = 0.4)` for covariances drawn as circular arcs). A covariance
#'   between variables with others between them is made loose enough to
#'   clear their variances at a `looseness` of 1, and the `looseness` of
#'   `covariance` (e.g., `redefault(ob_covariance, looseness = 0.4)`) makes
#'   it looser or tighter in proportion. To set one covariance exactly, use
#'   [restyle()]. A covariance between neighboring observed variables is a
#'   shallow curve beside their variances, with its label just beyond it.
#'   That of two mediators side by side is drawn between their facing sides, if
#'   no variance is there, and that of two mediators with others between them
#'   passes close to those, on the side of the outcome. To make room, the
#'   variance of a mediator between others is at its corner. All
#'   variances have the same size and shape: a `width` (see
#'   [ob_variance()]) that suits the typical variable. `variance =
#'   redefault(ob_variance, width = 1)` sets another. With a `theta` other than
#'   its default, or a function with no `width` argument, the size of each
#'   variance depends on its variable's.
#' @param node_sep,layer_sep the distance between the edges of neighboring nodes
#'   in a layer (`node_sep`, 0.4), and between neighboring layers at their
#'   tallest nodes (`layer_sep`, 2.55, or 3.4 in a model with moderators and
#'   no latent variables, or more above a wide row of indicators, so that their
#'   loadings have room for labels), as in [ob_array()]. If `layer_sep` and
#'   `layer_spacing` are not given, a wide row of indicators (six or more of
#'   one latent variable, with the default nodes) is further from its latent
#'   variables, up to 10 between centers, so that the outer arrows do not meet
#'   the corners of their boxes. Each layer is
#'   spaced by its widest node plus `node_sep`, so larger shapes from `observed`
#'   or `latent` keep the same gaps. A middle layer with three or more
#'   variables gets more room (1.75 with variances, 2.25 with error nodes),
#'   so that the variances of those between its ends fit between them, one that
#'   two or more paths pass through on their way to a later layer (e.g., two
#'   mediators with direct paths from two predictors) has its nodes at least 2
#'   apart, and
#'   a layer whose path labels would crowd (e.g., estimates with stars) gets
#'   up to half again as much; see `align_loadings`.
#' @param node_spacing,layer_spacing `NULL`, or distances between centers instead:
#'   of neighboring variables in a layer (`node_spacing`), and of neighboring
#'   layers (`layer_spacing`). Given, they replace `node_sep` (or `layer_sep`),
#'   which cannot be given with them; nodes too large for them are spread
#'   so that they are at least 0.2 apart. With the default nodes, `node_spacing
#'   = 2.4` and `layer_spacing = 5` give the default layout of a factor
#'   model.
#' @param error_sep,error_spacing with error nodes or short arrows, the
#'   distance between the edges of each error node and its variable
#'   (`error_sep`: 0.75 with `residuals = "error"`, and in the other styles
#'   1.1, or 1.6 with a number on the error's path), or, given instead,
#'   between their centers (`error_spacing`). One
#'   error node's side and distance are set with [restyle()] (e.g.,
#'   `restyle(dg, "e_x1", where = "left", sep = 1)`).
#' @param moderators whether products of two variables (e.g., `x:w` in
#'   `y ~ x + w + x:w`) are drawn as arrows from a moderator to a path:
#'   `TRUE` (the default; the second variable of each product is its
#'   moderator), `FALSE` (each product is an observed variable), or the
#'   names of variables that are moderators wherever they are in a product
#'   (e.g., `"x"`). See the section Moderators.
#' @param waves whether a model of variables measured repeatedly (e.g., a
#'   cross-lagged panel model) is laid out by wave, with a column for each wave
#'   and a row for each variable: `FALSE` (the default), `TRUE`, or a list with
#'   the names of the variables in each wave. See the section Panel models.
#' @param columns whether the variables that affect others are in one column and
#'   the variables they affect in the next, with their indicators on the
#'   outside: `TRUE`, `FALSE`, or `NULL` (the default) for small models that
#'   this suits. See the section Columns.
#' @param composite_covariances whether the variances and covariances of the
#'   observed variables that make up composites are drawn: `FALSE` (the
#'   default) or `TRUE`. See the section Composites.
#' @param scores whether a two-level lavaan model has the scores of the
#'   variables between its levels: `TRUE`, `FALSE`, or `NULL` (the default)
#'   for where there is room for them. See the section Two-level lavaan
#'   models.
#' @param groups for a model with several groups, or a list of models:
#'   `"separate"` (the default) for a diagram of each, in facets, or
#'   `"combined"` for one diagram with the estimates of all of them. See the
#'   sections Several groups and Several models.
#' @param fit_measures for a list of fitted models, the names of fit measures
#'   to show below the name of each (e.g., `c("cfi", "rmsea")`), as in
#'   [lavaan::fitMeasures()]. `"chisq"` has its degrees of freedom. `NULL`
#'   (the default) shows none.
#' @param color_by what colors stand for: `"construct"`, `"role"`,
#'   `"variable"`, or `"none"`. `NULL` (the default) is `"none"` unless there
#'   is a [color_theme()]. See the section Colors.
#' @returns An `ob_path_diagram` object, whose parts are the properties
#'   below, each `NULL` if the model has none.
#' @prop observed An [`ob_ellipse`] of the observed variables, with their
#'   names as `id`, or `NULL`
#' @prop latent An [`ob_circle`] of the latent variables, with their names
#'   as `id`, or `NULL`
#' @prop composites An [`ob_ngon`] of the composites, with their names as `id`,
#'   or `NULL`
#' @prop errors An [`ob_circle`] of error nodes, with `id`s such as
#'   `"e_x1"`, or `NULL`. A short arrow (`residuals = "arrow"`) comes from an
#'   error node without a border, whose label is at the start of the arrow.
#' @prop error_labels An [`ob_label`] of the residual variances, beside the
#'   error nodes, or `NULL`
#' @prop corner_labels An [`ob_label`] of the numbers at the upper right
#'   corners of variables (see [residual_style()]), with the names of the
#'   variables as `id`, or `NULL`
#' @prop intercepts An [`ob_intercept`] of the triangles of intercepts, with
#'   `id`s such as `"1_x1"`, or `NULL`
#' @prop paths Loadings, weights, regressions, and paths from moderators, error
#'   nodes, and intercepts, with `id`s in lavaan syntax (e.g., `"visual =~ x1"` or
#'   `"x1 ~1"`); an [`ob_shape_list`] if some are arcs
#' @prop variances Variances and residual variances, with `id`s such as
#'   `"x1 ~~ x1"`
#' @prop covariances Covariances, with `id`s such as `"visual ~~ textual"`
#' @prop layout A tibble with the position of each variable (`id`, `type`,
#'   `rank`, `order`, `x`, and `y`). Moved variables have no `rank` or
#'   `order`.
#' @prop data The lavaan parameter table the diagram was made from. That of a
#'   two-level model has a column `level` (`"within"` or `"between"`)
#' @prop bands The [`ob_rectangle`]s behind the levels of a two-level lavaan
#'   model, with `id`s `"between"` and `"within"`; otherwise `NULL`
#' @prop levels For a two-level lavaan model, a list with the variables of
#'   each level; otherwise an empty list
#' @prop groups A list of the diagrams of the groups, by name, for a model
#'   with several groups, or of the models in a list of models; otherwise an
#'   empty list
#' @prop models The titles of the models in a list of models, by name;
#'   otherwise empty
#' @prop model_note What a diagram of several models leaves unsaid (e.g., what
#'   the dashed paths are), for the figure's note
#' @prop variables A tibble with each variable's name (`id`), `type`
#'   (`"observed"`, `"latent"`, or `"composite"`), and `role` (`"indicator"`,
#'   `"factor"`, `"composite"`, `"outcome"`, `"predictor"`, or `"other"`). The scores of a
#'   two-level lavaan model have the role `"scores"`. A multilevel
#'   model also has the type and role `"intercept"` and the role
#'   `"coefficient"`.
#' @prop shares The shares of each variable's variance, set by
#'   [show_variance()]; no rows without them
#' @prop effects A tibble of the effects the model defines (e.g.,
#'   `indirect := a*b`), described in [show_effects()]; no rows without them
#' @prop effect_labels An [`ob_label`] of the list of effects, set by
#'   [show_effects()], or `NULL`
#' @prop intervals A tibble of the confidence intervals drawn as the widths of
#'   paths, set by [show_intervals()]; no rows without them
#' @prop interval_note What those widths mean, for the figure's note
#' @prop recipes,makers,outward,direction,error_text,error_sep,error_spacing,error_where,alignments,share_fill,corner_text,residual_covariances,effect_settings,interval_settings
#'   Internal: how each connector is made, where each error node goes, and
#'   settings from [restyle()], [align_labels()], [show_variance()],
#'   [show_effects()], and [show_intervals()]
#' @seealso [residual_style()] for the ways to draw residuals; [restyle()],
#'   [omit()], [align_labels()], [show_variance()], [show_effects()], [show_intervals()],
#'   [place_path_diagram], [arrange_indicators()], and [path_selectors] to change a diagram;
#'   [ob_observed()], [ob_latent()], [ob_composite()], [ob_error()], and [ob_intercept()] for
#'   the nodes; and [get_depth()]
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' "
#' fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
#' dg <- ob_path_diagram(fit)
#' dg
#' dg@latent
#' dg@variables
#'
#' # change a part with @
#' dg@paths@color <- "gray40"
#' dg@latent["visual"]@fill <- "gray90"
#' ggdiagram(font_size = 14) + dg
#'
#' # a model written as standardized syntax, in which w moderates the path
#' # from x to y
#' ob_path_diagram("y ~ .4*x + .3*w + .2*x:w")
ob_path_diagram <- S7::new_class(
  name = "ob_path_diagram",
  package = "ggdiagram",
  properties = list(
    observed = S7::new_property(
      S7::class_any,
      setter = path_node_setter("observed")
    ),
    latent = S7::new_property(
      S7::class_any,
      setter = path_node_setter("latent")
    ),
    composites = S7::new_property(
      S7::class_any,
      setter = path_node_setter("composites")
    ),
    errors = S7::new_property(S7::class_any, setter = path_part_setter("errors")),
    error_labels = S7::new_property(S7::class_any, setter = path_part_setter("error_labels")),
    corner_labels = S7::new_property(
      S7::class_any,
      getter = path_part_getter("corner_labels"),
      setter = path_part_setter("corner_labels")
    ),
    effect_labels = S7::new_property(S7::class_any, setter = path_part_setter("effect_labels")),
    intercepts = S7::new_property(
      S7::class_any,
      setter = path_node_setter("intercepts")
    ),
    paths = S7::new_property(
      S7::class_any,
      getter = path_part_getter("paths"),
      setter = path_part_setter("paths")
    ),
    variances = S7::new_property(
      S7::class_any,
      getter = path_part_getter("variances"),
      setter = path_part_setter("variances")
    ),
    covariances = S7::new_property(
      S7::class_any,
      getter = path_part_getter("covariances"),
      setter = path_part_setter("covariances")
    ),
    bands = S7::new_property(
      S7::class_any,
      getter = function(self) path_level_bands(self, self@bands),
      setter = path_part_setter("bands")
    ),
    levels = S7::class_list,
    groups = S7::class_list,
    layout = S7::class_data.frame,
    data = S7::class_data.frame,
    variables = S7::new_property(getter = function(self) {
      path_variable_roles(self)
    }),
    recipes = S7::new_property(
      S7::class_list,
      getter = path_part_getter("recipes"),
      setter = function(self, value) {
        self <- path_settle(self)
        self@recipes <- value
        self
      }
    ),
    makers = S7::class_list,
    outward = S7::class_list,
    direction = S7::class_character,
    error_text = S7::class_character,
    error_sep = S7::class_numeric,
    error_spacing = S7::class_numeric,
    error_where = S7::class_list,
    alignments = S7::class_list,
    shares = S7::class_data.frame,
    share_fill = S7::class_character,
    corner_text = S7::class_character,
    residual_covariances = S7::class_character,
    effects = S7::class_data.frame,
    effect_settings = S7::class_list,
    intervals = S7::class_data.frame,
    interval_note = S7::class_character,
    interval_settings = S7::class_list,
    models = S7::class_character,
    model_note = S7::new_property(getter = function(self) path_model_note(self))
  ),
  constructor = function(
    model,
    direction = NULL,
    estimates = NULL,
    residuals = c("variance", "error", "arrow", "none", "ram", "lisrel", "amos"),
    intercepts = NULL,
    signif = diagram_option("signif"),
    labels = NULL,
    path_labels = NULL,
    align_loadings = diagram_option("align_loadings"),
    observed = ob_observed,
    latent = ob_latent,
    composite = ob_composite,
    error = ob_error,
    intercept = redefault(
      ob_intercept,
      fill = diagram_option("fill") %||% paper_color(),
      color = diagram_option("ink"),
      vertex_radius = grid::unit(2,units = "pt")),
    path = redefault(connect, resect = diagram_option("resect")),
    variance = ob_variance,
    covariance = redefault(ob_covariance, looseness = 0.8),
    node_sep = diagram_option("node_sep"),
    layer_sep = diagram_option("layer_sep"),
    node_spacing = NULL,
    layer_spacing = NULL,
    error_sep = 0.75,
    error_spacing = NULL,
    moderators = TRUE,
    waves = FALSE,
    columns = NULL,
    scores = NULL,
    composite_covariances = FALSE,
    groups = c("separate", "combined"),
    fit_measures = NULL,
    color_by = NULL
  ) {
    call <- rlang::current_env()
    if (missing(groups)) {
      groups <- diagram_option("groups")
    }
    groups <- rlang::arg_match(groups, c("separate", "combined"), error_call = call)
    if (!is.null(color_by)) {
      color_by <- false_to_none(color_by, "color_by", path_color_choices, call = call)
      color_by <- rlang::arg_match(color_by, path_color_choices, error_call = call)
    }
    # what the diagrams of a model's groups have in common, while each is made
    shared <- attr(model, "shared")
    if (is.null(shared)) {
      tables <- if (rlang::is_bare_list(model)) {
        if (length(model) < 2) {
          cli::cli_abort(
            "A list of models to compare must have at least two, not {length(model)}.",
            call = call
          )
        }
        path_model_tables(model, fit_measures, call = call)
      } else {
        if (!is.null(fit_measures)) {
          cli::cli_abort("{.arg fit_measures} is only for a list of models.", call = call)
        }
        path_group_tables(model, call = call)
      }
      levels <- if (is.null(tables) && !inherits(model, "merMod")) path_level_tables(model, call = call)
      if (!is.null(tables)) {
        given <- setdiff(names(formals()), c("model", "groups", "fit_measures", "scores"))
        is_given <- vapply(given, \(a) !eval(call("missing", as.name(a)), call), logical(1))
        return(path_grouped_diagram(tables, mget(given[is_given], call), groups))
      }
      if (!is.null(levels)) {
        given <- setdiff(names(formals()), c("model", "groups", "fit_measures", "scores"))
        is_given <- vapply(given, \(a) !eval(call("missing", as.name(a)), call), logical(1))
        return(path_level_diagram(levels, mget(given[is_given], call), scores, call = call))
      }
      if (!is.null(scores)) {
        cli::cli_abort("{.arg scores} is only for two-level lavaan models.", call = call)
      }
    }
    is_multilevel <- inherits(model, "merMod")
    by_wave <- !isFALSE(waves)
    if (by_wave && !isTRUE(waves) && !rlang::is_bare_list(waves)) {
      cli::cli_abort(
        "{.arg waves} must be {.code TRUE}, {.code FALSE}, or a list with the variables of each wave, not {.obj_type_friendly {waves}}.",
        call = call
      )
    }
    if (by_wave && !is.null(direction) && !identical(direction, "right")) {
      cli::cli_abort(
        "{.arg direction} must be {.val right} (or {.code NULL}) with {.arg waves}: time runs to the right.",
        call = call
      )
    }
    if (!is.null(columns) && !rlang::is_bool(columns)) {
      cli::cli_abort(
        "{.arg columns} must be {.code NULL}, {.code TRUE}, or {.code FALSE}, not {.obj_type_friendly {columns}}.",
        call = call
      )
    }
    if (!rlang::is_bool(composite_covariances)) {
      cli::cli_abort(
        "{.arg composite_covariances} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {composite_covariances}}.",
        call = call
      )
    }
    if (isTRUE(columns)) {
      if (by_wave) {
        cli::cli_abort("Give {.arg columns} or {.arg waves}, not both.", call = call)
      }
      if (!is.null(direction) && !identical(direction, "right")) {
        cli::cli_abort(
          "{.arg direction} must be {.val right} (or {.code NULL}) with {.code columns = TRUE}: the causes are on the left.",
          call = call
        )
      }
    }
    given_sep <- list(
      node = if (!missing(node_sep)) node_sep,
      layer = if (!missing(layer_sep)) layer_sep,
      error = if (!missing(error_sep)) error_sep
    )
    given_spacing <- list(node = node_spacing, layer = layer_spacing, error = error_spacing)
    for (arg in c("node_sep", "layer_sep", "node_spacing", "layer_spacing", "error_sep", "error_spacing")) {
      v <- get(arg)
      if (!is.null(v) && !(is.numeric(v) && length(v) == 1 && is.finite(v) && v >= 0)) {
        cli::cli_abort(
          "{.arg {arg}} must be {.code NULL} or a number of at least 0, not {.obj_type_friendly {v}}.",
          call = call
        )
      }
    }
    # distances between centers, given, replace those between edges; the
    # layout still takes a distance between centers for the room it adds
    # (e.g., for intercepts), here the one that `node_sep` gives default nodes
    if (!is.null(node_spacing)) {
      if (!missing(node_sep)) {
        cli::cli_abort(
          "Give {.arg node_sep} (between edges) or {.arg node_spacing} (between centers), not both.",
          call = call
        )
      }
      node_sep <- NULL
    } else {
      node_sep <- node_sep %||% diagram_option("node_sep")
      node_spacing <- node_sep + 2 * path_observed_half
    }
    if (!is.null(layer_spacing)) {
      if (!missing(layer_sep)) {
        cli::cli_abort(
          "Give {.arg layer_sep} (between edges) or {.arg layer_spacing} (between centers), not both.",
          call = call
        )
      }
      layer_sep <- NULL
    } else {
      layer_sep <- layer_sep %||% diagram_option("layer_sep")
      layer_spacing <- layer_sep + path_observed_half + path_latent_half
    }
    if (missing(residuals)) {
      residuals <- if (is_multilevel) "error" else diagram_option("residuals")
    }
    style <- path_residual_style(residuals, call = call)
    # a short arrow is the path of an error node that is not drawn
    residuals <- if (style@draw == "arrow") "error" else style@draw
    path_text <- path_label_function(path_labels, call = call)
    if (is_multilevel) {
      unused <- c(
        direction = !is.null(direction) && !identical(direction, "right"),
        residuals = !(identical(style, residual_style("error")) || identical(style, residual_style("none"))),
        intercepts = isFALSE(intercepts),
        signif = !missing(signif) && isTRUE(signif),
        moderators = !isTRUE(moderators),
        waves = !isFALSE(waves),
        columns = isTRUE(columns),
        color_by = !is.null(color_by) && color_by != "none"
      )
      if (any(unused)) {
        bad <- names(unused)[unused]
        cli::cli_abort(
          c(
            "{.arg {bad}} cannot have {?this value/these values} for a multilevel model.",
            i = "The diagram runs to the {.val right}, with its intercepts, and its residuals are {.val error} nodes or {.val none}. {.pkg lme4} gives no p-values. Level-2 variables moderate the slopes of level-1 variables."
          ),
          call = call
        )
      }
      # the default nodes, in the sizes of these diagrams
      if (missing(latent)) {
        latent <- redefault(ob_latent, radius = 0.6)
      }
      if (missing(error)) {
        error <- redefault(ob_error, radius = 0.45)
      }
      if (missing(intercept)) {
        intercept <- redefault(intercept, width = 2)
      }
      m <- multilevel_diagram(
        model,
        estimates = estimates,
        residuals = residuals,
        labels = labels,
        path_text = path_text,
        observed = observed,
        latent = latent,
        error = error,
        intercept = intercept,
        row_sep = list(sep = given_sep$node, spacing = given_spacing$node),
        column_sep = list(sep = given_sep$layer, spacing = given_spacing$layer),
        error_sep = list(sep = given_sep$error, spacing = given_spacing$error),
        call = call
      )
      x <- S7::new_object(
        S7::S7_object(),
        observed = m$observed,
        latent = m$latent,
        composites = NULL,
        errors = m$errors,
        error_labels = NULL,
        intercepts = m$intercepts,
        paths = NULL,
        variances = NULL,
        covariances = NULL,
        layout = m$layout,
        data = m$data,
        recipes = m$recipes,
        alignments = list(),
        makers = list(path = path, variance = variance, covariance = covariance),
        outward = m$outward,
        direction = "right",
        error_text = character(0),
        groups = list(),
        error_sep = m$error_sep,
        error_spacing = m$error_spacing,
        error_where = m$error_where,
        shares = data.frame(),
        share_fill = character(0),
        corner_text = character(0),
        residual_covariances = "errors",
        effect_labels = NULL,
        effects = data.frame(),
        effect_settings = list(),
        intervals = data.frame(),
        interval_note = character(0),
        interval_settings = list(),
        models = character(0),
        bands = NULL,
        levels = list()
      )
      return(multilevel_connect(x))
    }
    pt <- path_partable(model, call = call)
    est <- path_text(path_estimate_labels(pt, estimates, signif, call = call))
    # the text that the layout has room for
    room <- if (is.null(shared)) {
      est
    } else {
      path_shared_text(shared, \(d) path_text(path_estimate_labels(path_partable(d), estimates, signif, call = call)))
    }
    # Products drawn as moderator arrows are not variables of the diagram.
    # Moderators with no other place in the model go outside the paths, so
    # they are left out of the layout, and their variances and covariances
    # out of the diagram.
    mods <- path_moderations(pt, moderators, call = call)
    if (by_wave && nrow(mods) > 0) {
      cli::cli_abort(
        c(
          "{.arg waves} cannot lay out a model with moderators.",
          i = "With {.code moderators = FALSE}, products are variables."
        ),
        call = call
      )
    }
    outside <- path_outside_moderators(pt, mods)
    mods$label <- est[mods$row]
    full <- pt
    gone <- pt$lhs %in% mods$product | pt$rhs %in% mods$product |
      (pt$op == "~~" & (pt$lhs %in% outside | pt$rhs %in% outside)) |
      path_composite_rows(pt, composite_covariances)
    fixed_zero <- \() path_fixed_zero(if (is.null(shared)) pt else lapply(shared$tables, path_partable))
    if (by_wave) {
      gone <- gone | fixed_zero()
    } else if (!is.null(path_general_factor(pt))) {
      # the factors of a bifactor model are uncorrelated
      gone <- gone | (fixed_zero() & pt$lhs != pt$rhs)
    }
    if (any(gone)) {
      pt <- pt[!gone, , drop = FALSE]
      est <- est[!gone]
      room <- room[!gone]
    }
    # the paths of the moderators outside the layout
    is_main <- pt$op == "~" & pt$rhs %in% outside
    main <- pt[is_main, , drop = FALSE]
    main$label_text <- est[is_main]
    if (any(is_main)) {
      pt <- pt[!is_main, , drop = FALSE]
      est <- est[!is_main]
      room <- room[!is_main]
    }
    for (a in c("intercepts", "fixed_coefficients")) {
      attr(pt, a) <- attr(full, a)
    }
    if (nrow(mods) > 0 && is.null(given_sep$layer) && is.null(given_spacing$layer) && !any(pt$op %in% path_indicator_ops)) {
      layer_sep <- path_moderator_layer_sep
      layer_spacing <- layer_sep + path_observed_half + path_latent_half
    }
    if (isTRUE(shared$combined) && is.null(given_sep$layer) && is.null(given_spacing$layer) && !any(pt$op %in% path_indicator_ops)) {
      # paths that run along the text of their labels are longer by as much
      # as the numbers of several groups are wider than one
      wider <- max(0, label_size_estimate(room[pt$op == "~"])$width) - label_size_estimate(".00")$width
      layer_sep <- layer_sep + max(0, wider)
      layer_spacing <- layer_spacing + max(0, wider)
    }
    style <- path_settle_style(style, path_estimate_kind(pt, estimates))
    shows <- \(at) style@value != "none" && style@value_at %in% at
    if (missing(error) && style@draw == "arrow") {
      error <- redefault(ob_error, radius = 0.3, color = NA, fill = NA)
    }
    if (missing(error_sep) && is.null(error_spacing)) {
      # room for a short arrow, and for a label on it
      error_sep <- if (style@show_ones || shows("path")) {
        1.6
      } else if (style@draw == "arrow" || !identical(style@name, "none") || shows(c("inside", "loop"))) {
        1.1
      }
    }
    if (!is.null(error_spacing) && !missing(error_sep)) {
      cli::cli_abort(
        "Give {.arg error_sep} (between edges) or {.arg error_spacing} (between centers), not both.",
        call = call
      )
    }
    error_sep <- error_sep %||% path_default_error_sep
    # room beside a variable for its variance, or its error node and label
    # (with error_spacing, as far as it puts error nodes from default nodes)
    error_room <- if (is.null(error_spacing)) {
      error_sep
    } else {
      error_spacing - path_error_radius - path_observed_half
    }
    side_room <- switch(residuals, variance = 1.75, error = error_room + if (shows("loop")) 2.5 else 1.5, none = 0)
    # variables whose intercepts go beside their variances (or error nodes),
    # diagonally, need room for them between their neighbors
    ints <- path_chosen_intercepts(pt, path_variables(pt), intercepts, call = call)
    roomy <- if (residuals == "none") character(0) else ints$lhs
    roomy_spacing <- node_spacing + 1
    labels <- path_node_labels(
      labels,
      union(setdiff(path_variables(full), mods$product), outside),
      call = call
    )
    node_label <- function(ids) {
      out <- ids
      hit <- ids %in% names(labels)
      out[hit] <- labels[ids[hit]]
      unname(out)
    }
    # the sizes of the nodes, made once with their makers, so that the layout
    # keeps them from overlapping
    node_sizes <- path_node_sizes(pt, observed, latent, composite, node_label)
    # a long chain goes down like stairs, with nodes that fit their names
    stairs <- is.null(direction) && !by_wave && nrow(mods) == 0 && path_is_chain(pt)
    stairs_fit <- stairs && missing(observed)
    if (stairs) {
      wanted <- path_stairs_room(
        node_label(path_variables(pt)),
        layer_sep %||% (layer_spacing - 2 * path_observed_half),
        labeled = any(nzchar(room[pt$op == "~"]))
      )
      if (stairs_fit && wanted$width > 2 * path_observed_half) {
        observed <- redefault(ob_observed, a = wanted$width / 2, b = path_observed_half)
        node_sizes <- path_node_sizes(pt, observed, latent, composite, node_label)
      }
      if (is.null(given_sep$layer) && is.null(given_spacing$layer) && is_default_option("layer_sep")) {
        layer_sep <- wanted$sep
      }
      if (is.null(given_sep$error) && is.null(error_spacing)) {
        error_sep <- max(error_sep, path_stairs_error_sep)
      }
    }
    # causes in one column and what they affect in another
    in_columns <- isTRUE(columns) ||
      (is.null(columns) && is.null(direction) && !by_wave && path_columns_suit(pt, mods))
    if (isTRUE(columns)) {
      problem <- path_columns_problem(pt, mods)
      if (!is.null(problem)) {
        cli::cli_abort(c("{.code columns = TRUE} cannot lay out this model.", i = problem), call = call)
      }
    }
    in_layers <- !by_wave && !in_columns
    # growth factors are as far apart as their waves, unless distances are given
    growth <- if (in_layers && isTRUE(align_loadings) && is.null(path_general_factor(pt)) &&
      all(lengths(c(given_sep[c("node", "layer")], given_spacing[c("node", "layer")])) == 0) &&
      is_default_option("node_sep") && is_default_option("layer_sep")) {
      path_growth_factors(pt)
    }
    waves_of <- \(g) length(unique(pt$rhs[pt$op == "=~" & pt$lhs %in% g]))
    if (any(vapply(growth, waves_of, numeric(1)) > path_growth_waves)) {
      growth <- NULL
    }
    if (length(growth) > 0 && missing(latent) && setequal(unlist(growth), pt$lhs[pt$op %in% path_indicator_ops])) {
      # with the area of the waves, if their names fit
      waves <- node_sizes[node_sizes$id %in% pt$rhs[pt$op == "=~"], ]
      radius <- sqrt(max(waves$width * waves$height) / pi)
      names_of <- label_size_estimate(node_label(unlist(growth)))
      if (radius < path_latent_half && all(names_of$width < 1.7 * radius)) {
        latent <- redefault(ob_latent, radius = radius)
        node_sizes <- path_node_sizes(pt, observed, latent, composite, node_label)
      }
    }
    growth_step <- NULL
    passed <- numeric(0)
    lay_out <- function(...) {
      path_layout(
        pt,
        direction = direction,
        node_spacing = node_spacing,
        layer_spacing = layer_spacing,
        side_room = side_room,
        roomy = roomy,
        roomy_spacing = roomy_spacing,
        sizes = node_sizes,
        node_sep = node_sep,
        layer_sep = layer_sep,
        growth_step = growth_step,
        passed = passed,
        ...
      )
    }
    # laid out once without regard to labels, to estimate the size of text, and
    # again if a row of indicators is so wide that it needs to be further from
    # its latent variables
    by_wave_layout <- if (by_wave) {
      own_sep <- is.null(given_sep$layer) && is_default_option("layer_sep")
      # labels on the paths between waves run along them, so longer ones (e.g.,
      # of several groups) need longer paths
      longer <- max(0, label_size_estimate(room[pt$op == "~"])$width) - label_size_estimate(".00")$width
      members <- path_wave_members(pt, waves, call = call)
      path_wave_layout(
        pt,
        members,
        node_sizes,
        node_sep = node_sep,
        layer_sep = layer_sep,
        node_spacing = node_spacing,
        layer_spacing = layer_spacing,
        wave_sep = if (own_sep) path_wave_sep + max(0, longer) else layer_sep,
        call = call
      )
    }
    columns_layout <- if (in_columns) {
      own_sep <- is.null(given_sep$layer) && is_default_option("layer_sep")
      # (labels take their width from the paths they are on)
      longer <- \(op) {
        wide <- max(0, label_size_estimate(room[pt$op %in% op])$width) - label_size_estimate(".00")$width
        if (own_sep) max(0, wide) else 0
      }
      # room for intercepts between the indicators
      crowded <- any(pt$rhs[pt$op %in% path_indicator_ops] %in% roomy)
      path_columns_layout(
        pt,
        node_sizes,
        node_sep = if (!is.null(node_sep)) node_sep + crowded * (roomy_spacing - node_spacing),
        layer_sep = if (!is.null(layer_sep)) layer_sep + longer(path_indicator_ops),
        node_spacing = if (crowded) roomy_spacing else node_spacing,
        layer_spacing = layer_spacing,
        column_sep = if (own_sep) path_columns_sep + longer("~") else layer_sep,
        arc_room = if (own_sep) path_columns_arc_room else 0,
        side_room = side_room
      )
    }
    plain <- if (by_wave) {
      by_wave_layout$lay
    } else if (in_columns) {
      columns_layout$lay
    } else {
      lay_out()
    }
    # room for paths that skip a layer to pass between its variables
    if (in_layers && !any(pt$op %in% path_indicator_ops) && is.null(given_sep$node) &&
      is.null(given_spacing$node) && is_default_option("node_sep")) {
      regressions <- data.frame(from = pt$rhs, to = pt$lhs)[pt$op == "~", ]
      passed <- path_passed(plain, regressions)
      passed <- stats::setNames(rep(path_passed_sep, length(passed)), passed)
      if (!(residuals == "error" && style@covariances == "errors")) {
        # and for the covariances of neighbors
        faced <- path_faced(plain, regressions, pt, label_size_estimate(room, path_em(plain)))
        passed[names(faced)] <- pmax(faced, passed[names(faced)], na.rm = TRUE)
      }
      if (length(passed) > 0) {
        plain <- lay_out()
      }
    }
    # (a second time for the size of text in the wider layout)
    for (i in seq_len(if (length(growth) > 0) 2 else 0)) {
      rows <- path_direction(plain) %in% c("up", "down")
      growth_step <- path_growth_step(pt, growth, node_sizes, room, path_em(plain), rows, side_room)
      plain <- lay_out()
    }
    layer_gaps <- if (in_layers && is.null(given_sep$layer) && is.null(given_spacing$layer)) {
      wide <- path_layer_gaps(pt, plain, node_sizes)
      if (is_default_option("layer_sep") && is.null(given_sep$node) && is.null(given_spacing$node) &&
        is_default_option("node_sep") && !(residuals == "error" && style@covariances == "errors")) {
        around <- path_around_gaps(pt, plain)
        wide <- if (is.null(wide)) around else if (is.null(around)) wide else pmax(wide, around)
      }
      wide
    }
    if (length(growth) > 0) {
      layer_gaps <- pmax(
        layer_gaps %||% 0,
        path_growth_gaps(pt, growth, plain, node_sizes, room, path_em(plain))
      )
    }
    if (!is.null(layer_gaps)) {
      plain <- lay_out(layer_gaps = layer_gaps)
    }
    # aligned labels of loadings that would crowd move toward the indicators
    # (up to 70% of the way, short of the arrowheads), where their paths are
    # further apart; the layout is widened only for what is left, to at most
    # half again `node_spacing`. Widening helps less than it seems: a wider
    # diagram is drawn smaller to fit its figure, so its text is larger
    # relative to it. Where a layer's variables fill the figure's width, the
    # room between their labels depends on the figure, not the spacing, and
    # the largest models need a larger figure or smaller text.
    is_loading <- pt$op[pt$op %in% path_directed_ops] %in% path_indicator_ops
    movable <- isTRUE(align_loadings) && any(is_loading)
    sizes <- path_label_sizes(pt, room, plain)
    loading_position <- 0.5
    long_loadings <- in_layers && any(is_loading) && is.null(given_sep$layer) &&
      is.null(given_spacing$layer) && is_default_option("layer_sep")
    lay <- plain
    while (in_layers) {
      sizes$position <- ifelse(is_loading, loading_position, 0.5)
      lay <- lay_out(
        path_labels = sizes,
        max_spacing = 1.5 * max(node_spacing, if (length(roomy) > 0) roomy_spacing),
        layer_gaps = if (long_loadings) {
          pmax(
            layer_gaps %||% 0,
            path_label_gaps(pt, plain, node_sizes, room, path_em(plain), loading_position)
          )
        } else {
          layer_gaps
        }
      )
      if (!movable || !isTRUE(attr(lay, "widened")) || loading_position >= 0.7) {
        break
      }
      loading_position <- round(loading_position + 0.05, 2)
    }
    if (stairs) {
      lay <- path_stairs(lay, node_sizes)
    }
    # (the rows of a diagram by wave are its layers)
    direction <- if (by_wave) {
      "up"
    } else if (in_columns) {
      "right"
    } else {
      path_direction(lay)
    }
    outward <- if (by_wave) {
      by_wave_layout$outward
    } else if (in_columns) {
      columns_layout$outward
    } else if (stairs) {
      path_stairs_outward(lay)
    } else {
      path_outward(lay, direction, turn = if (residuals == "error") path_corner_turn_error else path_corner_turn)
    }
    for (a in c("widened", "direction", "arced")) {
      attr(lay, a) <- NULL
    }

    make_nodes <- function(fn, type) {
      # (moderators outside the layout are placed later)
      extra <- if (type == "observed") outside
      d <- lay[lay$type == type, ]
      if (nrow(d) + length(extra) == 0) {
        return(NULL)
      }
      ids <- c(d$id, extra)
      # (those outside the layout are as wide as the widest of the rest)
      width <- node_sizes$width[match(ids, node_sizes$id)]
      width[is.na(width)] <- max(node_sizes$width)
      none <- rep(0, length(extra))
      fn(
        center = ob_point(c(d$x, none), c(d$y, none)),
        label = path_wrap_names(
          node_label(ids),
          # (names on stairs are broken alike, even if some would fit on a line)
          width = if (stairs_fit) 0.7 * width else width,
          em = path_layout_side(lay) * path_label_share
        ),
        id = ids
      )
    }
    obs_nodes <- make_nodes(observed, "observed")
    lat_nodes <- make_nodes(latent, "latent")
    com_nodes <- make_nodes(composite, "composite")
    # connectors are made from style-free copies of the nodes, so that node
    # styles (e.g., `color = NA` for no border) do not pass to the arrows
    node <- function(v) {
      path_bare(switch(
        lay$type[match(v, lay$id)],
        latent = lat_nodes[v],
        composite = com_nodes[v],
        obs_nodes[v]
      ))
    }

    # residual variances: on the variable, or on an error node
    is_self <- pt$op == "~~" & pt$lhs == pt$rhs
    is_covariance <- pt$op == "~~" & pt$lhs != pt$rhs
    self <- pt[is_self, , drop = FALSE]
    self_est <- est[is_self]
    is_edge <- pt$op %in% path_directed_ops
    edges <- pt[is_edge, , drop = FALSE]
    # (a composite is not predicted by its indicators, nor are they by it)
    endogenous <- self$lhs %in% c(edges$rhs[edges$op == "=~"], edges$lhs[edges$op == "~"])
    has_residual <- residuals != "none" & endogenous &
      (!style@outcomes_only | self$lhs %in% pt$lhs[pt$op == "~"])
    has_error <- residuals == "error" & has_residual
    # the names and numbers of the residuals
    value <- path_residual_values(self, self_est, style@value, path_text, call = call)
    value[!endogenous] <- ""
    if (residuals != "none") {
      value[!has_residual] <- ""
    }
    corner_text <- rep("", nrow(self))
    if (shows("corner")) {
      corner_text <- value
    }
    if (style@exogenous == "corner") {
      corner_text[!endogenous] <- self_est[!endogenous]
    }
    corner_text <- stats::setNames(corner_text, self$lhs)
    err_nodes <- NULL
    if (any(has_error)) {
      # numbered in the order of the diagram
      with_error <- lay$id[lay$id %in% self$lhs[has_error]]
      inside <- if (shows("inside")) {
        value[match(with_error, self$lhs)]
      } else {
        path_residual_names(with_error, pt, style@name, call = call)
      }
      names(inside) <- with_error
      errors_of <- self$lhs[has_error]
      err_nodes <- path_put_errors(
        lapply(errors_of, \(v) {
          text <- inside[[v]]
          if (nzchar(text)) {
            error(id = paste0("e_", v), label = text)
          } else {
            error(id = paste0("e_", v))
          }
        }),
        from = lapply(errors_of, node),
        where = vapply(outward[errors_of], as.numeric, numeric(1)),
        sep = error_sep,
        spacing = error_spacing
      )
    }

    x <- S7::new_object(
      S7::S7_object(),
      observed = obs_nodes,
      latent = lat_nodes,
      composites = com_nodes,
      errors = err_nodes,
      error_labels = NULL,
      paths = NULL,
      variances = NULL,
      covariances = NULL,
      layout = lay,
      data = full,
      recipes = list(),
      groups = list(),
      alignments = list(),
      makers = list(path = path, variance = variance, covariance = covariance),
      outward = outward,
      direction = direction,
      error_text = stats::setNames(
        if (shows("beside")) value[has_error] else rep("", sum(has_error)),
        self$lhs[has_error]
      ),
      error_sep = stats::setNames(rep(error_sep, sum(has_error)), self$lhs[has_error]),
      error_spacing = stats::setNames(
        rep(error_spacing %||% NA_real_, sum(has_error)),
        self$lhs[has_error]
      ),
      error_where = list(),
      shares = data.frame(),
      share_fill = character(0),
      corner_text = corner_text,
      # (between error nodes, they would cross the paths that arrive there)
      residual_covariances = if (by_wave || (in_columns && any(pt$lhs[is_covariance] %in% pt$lhs[pt$op == "~"]))) {
        "variables"
      } else {
        style@covariances
      },
      effect_labels = NULL,
      # (path_grouped_diagram() gives each group its own)
      effects = if (is.null(shared)) {
        path_defined_effects(model, full, path_estimate_kind(full, estimates))
      } else {
        data.frame()
      },
      effect_settings = list(),
      intervals = data.frame(),
      interval_note = character(0),
      interval_settings = list(),
      models = character(0),
      bands = NULL,
      levels = list()
    )
    x@error_labels <- path_error_labels(x)
    placed <- x@outward

    # intercepts: a triangle beside each variable, placed once its variance
    # or error node is known (path_place_intercepts(), from path_rebuild())
    int_est <- character(0)
    if (nrow(ints) > 0) {
      both <- path_estimate_labels(
        structure(dplyr::bind_rows(pt, ints), fixed_coefficients = attr(pt, "fixed_coefficients")),
        estimates,
        signif,
        call = call
      )
      int_est <- path_text(utils::tail(both, nrow(ints)))
      x@intercepts <- bind_or_null(purrr::map(ints$lhs, \(v) {
        intercept(label = "1", id = paste0("1_", v))
      }))
    }

    # Each connector is kept as a recipe: its maker, its label and id, what it
    # connects, and settings given later with restyle(). Its geometry (the
    # nodes, and directions and curvature that depend on the layout) is
    # filled in from the diagram by path_geometry(), so it can be redone when
    # a node is moved.
    recipe <- function(maker, role, vars, label, id) {
      list(
        maker = maker,
        role = role,
        vars = vars,
        args = list(label = label, id = id),
        settings = list()
      )
    }
    recipes <- list()
    edge_est <- est[is_edge]
    for (i in seq_len(nrow(edges))) {
      pid <- paste(edges$lhs[i], edges$op[i], edges$rhs[i])
      ends <- c(edges$lhs[i], edges$rhs[i])
      has_parts <- edges$op[i] %in% path_indicator_ops
      recipes[[pid]] <- recipe(
        "path",
        if (has_parts) "loading" else "regression",
        if (has_parts) ends else rev(ends),
        edge_label(edge_est[i]),
        pid
      )
      if (edges$op[i] == "<~") {
        recipes[[pid]]$made <- TRUE
      }
    }
    # the label of a moderated path is out of the way of the arrow
    for (pid in unique(paste(mods$y, "~", mods$x))) {
      if (S7::S7_inherits(recipes[[pid]]$args$label, ob_label)) {
        ends <- mods$at[paste(mods$y, "~", mods$x) == pid]
        recipes[[pid]]$args$label@position <- max(0.15, min(0.3, min(ends) - 0.25))
      }
    }
    for (v in self$lhs[has_error]) {
      pid <- paste0("e_", v, " -> ", v)
      on_path <- if (style@show_ones) {
        "1"
      } else if (shows("path")) {
        value[match(v, self$lhs)]
      } else {
        ""
      }
      recipes[[pid]] <- recipe("path", "error", v, edge_label(on_path), pid)
      if (missing(path) && !identical(style, residual_style("error"))) {
        # these are short
        recipes[[pid]]$args$resect <- 1
      }
    }
    for (i in seq_len(nrow(ints))) {
      v <- ints$lhs[i]
      pid <- paste(v, "~1")
      recipes[[pid]] <- recipe("path", "intercept", v, edge_label(int_est[i]), pid)
    }
    if (residuals == "error" && shows("loop")) {
      for (i in which(has_error)) {
        v <- self$lhs[i]
        pid <- paste(v, "~~", v)
        recipes[[pid]] <- recipe("variance", "variance", v, value[i], pid)
        recipes[[pid]]$on_error <- TRUE
        # large enough for its arrowheads on a small node
        recipes[[pid]]$args$looseness <- 3
      }
    }
    loops <- (residuals == "variance" & has_residual) |
      (residuals != "none" & !endogenous & style@exogenous == "variance")
    for (i in which(loops)) {
      v <- self$lhs[i]
      pid <- paste(v, "~~", v)
      text <- if (!endogenous[i]) self_est[i] else if (shows("beside")) value[i] else ""
      recipes[[pid]] <- recipe("variance", "variance", v, text, pid)
    }
    pairs <- pt[is_covariance, , drop = FALSE]
    pair_est <- est[is_covariance]
    for (i in seq_len(nrow(pairs))) {
      pid <- paste(pairs$lhs[i], "~~", pairs$rhs[i])
      recipes[[pid]] <- recipe(
        "covariance",
        "covariance",
        c(pairs$lhs[i], pairs$rhs[i]),
        edge_label(pair_est[i]),
        pid
      )
    }
    x@recipes <- recipes
    if (by_wave) {
      x <- path_wave_connectors(x, members, by_wave_layout$spanning)
    } else if (in_columns) {
      x <- path_columns_connectors(x, node_sizes)
    } else if (residuals != "none") {
      x <- path_clear_sides(x)
      x <- path_turn_variances(x)
      x <- path_residuals_off_paths(x)
    }
    x <- path_place_moderators(x, mods, outside, split(main$lhs, main$rhs))
    recipes <- x@recipes
    for (i in seq_len(nrow(main))) {
      pid <- paste(main$lhs[i], "~", main$rhs[i])
      recipes[[pid]] <- recipe(
        "path",
        "regression",
        c(main$rhs[i], main$lhs[i]),
        edge_label(main$label_text[i]),
        pid
      )
    }
    for (i in seq_len(nrow(mods))) {
      pid <- paste(mods$y[i], "~", mods$product[i])
      recipes[[pid]] <- recipe(
        "path",
        "moderation",
        c(mods$w[i], mods$y[i]),
        edge_label(mods$label[i]),
        pid
      )
      recipes[[pid]]$on_path <- paste(mods$y[i], "~", mods$x[i])
      recipes[[pid]]$at <- mods$at[i]
      if (missing(path)) {
        # near the path it ends on
        recipes[[pid]]$args$resect <- 1
      }
    }
    x@recipes <- recipes
    x <- path_spread_moderator_labels(x, rebuild = FALSE)
    recipes <- x@recipes
    if (any(has_error)) {
      # those whose side has changed since they were placed
      turned <- Filter(\(v) !identical(x@outward[[v]], placed[[v]]), self$lhs[has_error])
      for (v in turned) {
        x@errors[paste0("e_", v)] <- path_place_error(x, v)
      }
      if (length(turned) > 0) {
        x@error_labels <- path_error_labels(x)
      }
    }
    if (!rlang::is_bool(align_loadings)) {
      cli::cli_abort(
        "{.arg align_loadings} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {align_loadings}}.",
        call = call
      )
    }
    # known before the connectors are drawn, so that labels are lined up, and
    # others slid clear of them, only once
    loadings <- names(Filter(\(r) r$role == "loading", recipes))
    if (align_loadings && length(loadings) > 0) {
      x@alignments <- list(list(ids = loadings, position = loading_position, value = NULL, from_construct = TRUE))
      # those of growth factors are evenly spaced nearer the waves
      for (g in growth) {
        ids <- names(Filter(\(r) r$role == "loading" && r$vars[1] %in% g, x@recipes))
        x@alignments <- c(
          lapply(x@alignments, \(a) {
            a$ids <- setdiff(a$ids, ids)
            a
          }),
          list(list(ids = ids, position = loading_position, value = NULL, share = 1 / (length(g) + 1)))
        )
      }
      x@alignments <- Filter(\(a) length(a$ids) > 0, x@alignments)
    }
    x <- path_rebuild(x, names(recipes))
    path_color_by(x, color_by, call = call)
  }
)

# methods ----

#' @keywords internal
#' @noRd
path_diagram_parts <- function(x) {
  parts <- lapply(
    stats::setNames(path_diagram_part_names, path_diagram_part_names),
    \(nm) S7::prop(x, nm)
  )
  Filter(Negate(is.null), parts)
}

S7::method(
  update_ggplot,
  list(ob_path_diagram, class_ggplot)
) <- function(object, plot, ...) {
  if (length(object@groups) > 0) {
    return(path_add_groups(object, plot))
  }
  object <- path_place_effects(object)
  if (!is.null(object@bands)) {
    plot <- plot + mark_band(with_geom_defaults(plot, as.geom(object@bands)))
  }
  if (length(object@interval_settings) > 0) {
    drawn <- path_draw_intervals(object, page_color(ggplot2::complete_theme(plot@theme)))
    object <- drawn$diagram
    for (b in drawn$bands) {
      plot <- plot + mark_band(with_geom_defaults(plot, as.geom(b)))
    }
  }
  parts <- path_diagram_parts(object)
  parts$bands <- NULL
  on_paths <- any(vapply(object@recipes, \(r) !is.null(r$rider), logical(1)))
  for (nm in names(parts)) {
    layers <- if (nm %in% c("observed", "latent", "composites")) {
      path_node_layers(object, nm)
    } else {
      unname(parts[nm])
    }
    for (i in seq_along(layers)) {
      g <- with_geom_defaults(plot, as.geom(layers[[i]]))
      if (nm == "latent" && on_paths) {
        g <- mark_on_path(g)
      }
      # what is drawn over a node to show its shares is not another shape
      plot <- plot + if (i > 1) mark_node_part(g) else g
    }
  }
  plot
}

S7::method(print, ob_path_diagram) <- function(x, ...) {
  count <- function(o) {
    if (is.null(o)) {
      0L
    } else if (S7::S7_inherits(o, ob_shape_list)) {
      length(o)
    } else {
      o@length
    }
  }
  cat("<ob_path_diagram>\n")
  parts <- c(
    observed = count(x@observed),
    latent = count(x@latent),
    composites = if (length(x@composites) > 0) count(x@composites),
    errors = count(x@errors),
    "error labels" = count(x@error_labels),
    "corner labels" = if (length(x@corner_labels) > 0) count(x@corner_labels),
    intercepts = count(x@intercepts),
    paths = count(x@paths),
    variances = count(x@variances),
    covariances = count(x@covariances)
  )
  cat(paste0("* ", names(parts), ": ", parts, "\n"), sep = "")
  if (nrow(x@effects) > 0) {
    listed <- if (is.null(x@effect_labels)) " (list them with `show_effects()`)"
    cat("* defined effects: ", nrow(x@effects), listed, "\n", sep = "")
  }
  if (nrow(x@intervals) > 0) {
    cat("* bands for confidence intervals: ", nrow(x@intervals), " (what they mean is in `@interval_note`)\n", sep = "")
  }
  if (length(x@groups) > 0) {
    cat(if (length(x@models) > 0) "* models: " else "* groups: ", paste(names(x@groups), collapse = ", "), "\n", sep = "")
  }
  cat("Add it to a plot with `ggdiagram() + x`.\n")
  invisible(x)
}


S7::method(str, ob_path_diagram) <- function(object, ...) {
  cat("<ob_path_diagram>\n")
  for (nm in path_diagram_part_names) {
    o <- S7::prop(object, nm)
    what <- if (is.null(o)) {
      "NULL"
    } else if (S7::S7_inherits(o, ob_shape_list)) {
      paste0("<ob_shape_list> of ", length(o))
    } else {
      paste0("<", S7::S7_class(o)@name, "> of ", o@length)
    }
    cat(" @ ", format(nm, width = 12), ": ", what, "\n", sep = "")
  }
  cat(" @ layout      : ", nrow(object@layout), " variables\n", sep = "")
  cat(" @ data        : ", nrow(object@data), " parameters\n", sep = "")
  if (length(object@groups) > 0) {
    cat(" @ groups      : ", paste(names(object@groups), collapse = ", "), "\n", sep = "")
  }
  invisible(object)
}
