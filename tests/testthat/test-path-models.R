# tables with estimates, so that nothing is fitted
model_table <- function(paths, est) {
  key <- strsplit(paths, " ")
  data.frame(
    lhs = vapply(key, `[`, "", 1),
    op = vapply(key, `[`, "", 2),
    rhs = vapply(key, `[`, "", 3),
    est = est,
    std.all = est,
    free = ifelse(est == 0, 0, seq_along(est))
  )
}
two_models <- function() {
  variances <- c("x ~~ x", "m ~~ m", "y ~~ y")
  list(
    Full = model_table(c("m ~ x", "y ~ m", "y ~ x", variances), c(.5, .3, .2, 1, .75, .81)),
    Partial = model_table(c("m ~ x", "y ~ m", variances), c(.5, .4, 1, .75, .84))
  )
}
label_of <- \(d, id) d@recipes[[id]]$args$label@label

test_that("models share one layout, and missing paths are dashed", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(two_models())
  expect_named(dg@groups, c("Full", "Partial"))
  expect_equal(dg@groups$Full@layout, dg@groups$Partial@layout)
  expect_output(print(dg), "models: Full, Partial")
  expect_equal(label_of(dg@groups$Full, "y ~ m"), ".30")
  expect_equal(label_of(dg@groups$Partial, "y ~ m"), ".40")
  gone <- dg@groups$Partial@paths["y ~ x"]
  expect_equal(gone@linetype, "22")
  expect_false(isTRUE(gone@color == "black"))
  expect_false(identical(dg@groups$Full@paths["y ~ x"]@linetype, "22"))
  # no number, not even 0
  text <- path_label_text(dg@groups$Partial)
  expect_equal(unname(text[grepl("y ~ x$", names(text))]), "")
  expect_match(dg@model_note, "dashed")
  # facets have the names
  b <- ggplot2::ggplot_build(ggdiagram() + dg)
  expect_equal(as.character(b@layout$layout$.group), c("Full", "Partial"))
})

test_that("a path fixed at 0 is missing if another model has it", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  m <- two_models()
  m$Partial <- rbind(m$Partial, model_table("y ~ x", 0))
  shared <- path_model_tables(m)
  k <- which(shared$tables[[2]]$rhs == "x" & shared$tables[[2]]$lhs == "y")
  expect_true(shared$missing[[2]][k])
  expect_true(is.na(shared$tables[[2]]$est[k]))
  # and is drawn as in one model if every model fixes it
  m$Full$est[3] <- m$Full$std.all[3] <- m$Full$free[3] <- 0
  shared <- path_model_tables(m)
  expect_false(any(unlist(shared$missing)))
  expect_false(any(shared$tables[[1]]$differs))
})

test_that("keywords choose missing and differing paths", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(two_models(), residuals = "none")
  red <- restyle(dg, "differing", color = "red")
  expect_equal(red@groups$Full@paths["y ~ x"]@color, "red")
  expect_equal(red@groups$Partial@paths["y ~ x"]@color, dg@groups$Partial@paths["y ~ x"]@color)
  expect_equal(red@groups$Partial@paths["y ~ m"]@color, dg@groups$Partial@paths["y ~ m"]@color)
  solid <- restyle(dg, "missing", linetype = "solid")
  expect_equal(solid@groups$Partial@paths["y ~ x"]@linetype, "solid")
  out <- omit(dg, "missing")
  expect_true("y ~ x" %in% names(out@groups$Full@recipes))
  expect_false("y ~ x" %in% names(out@groups$Partial@recipes))
  expect_length(out@model_note, 0)
  expect_error(restyle(ob_path_diagram("y ~ x"), "missing", color = "red"), "missing")
})

test_that("a variable that a model lacks is left out of its diagram", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(list(A = "y ~ .3*x", B = "y ~ .3*x + .2*w"))
  expect_setequal(dg@groups$A@observed@id, c("x", "y"))
  expect_setequal(dg@groups$B@observed@id, c("x", "w", "y"))
  expect_equal(dg@groups$A@observed["y"]@center, dg@groups$B@observed["y"]@center)
  # it has no missing paths, as its variable is not there
  expect_length(dg@model_note, 0)
})

test_that("a covariance in one model and a path in another are not missing", {
  skip_if_not_installed("lavaan")
  shared <- path_model_tables(list("y ~ x + m\nx ~~ m", "y ~ x + m\nm ~ x"))
  expect_false(any(unlist(shared$missing)))
  expect_equal(sum(shared$tables[[1]]$differs), 2)
  # a path in the other direction is
  shared <- path_model_tables(list("m ~ x", "x ~ m"))
  expect_equal(vapply(shared$missing, sum, 1), c(1, 1))
  # a covariance can be written in either order
  shared <- path_model_tables(list("x ~~ y", "y ~~ x"))
  expect_false(any(shared$tables[[1]]$differs))
})

test_that("models can be combined in one diagram", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(two_models(), groups = "combined")
  expect_length(dg@groups, 0)
  expect_equal(label_of(dg, "y ~ m"), ".30 / .40")
  expect_equal(label_of(dg, "y ~ x"), ".20 / \u2013")
  expect_match(dg@model_note, "Full / Partial")
  expect_equal(restyle(dg, "differing", color = "red")@paths["y ~ x"]@color, "red")
  expect_error(show_variance(dg), "groups or models")
})

test_that("shares and effects are those of each model", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  m <- two_models()
  m$Full$label <- c("a", "b", "", "", "", "")
  m$Full[7, ] <- list("ind", ":=", "a*b", .15, .15, 0, "ind")
  dg <- ob_path_diagram(m)
  expect_equal(dg@effects$name, "ind")
  expect_equal(nrow(dg@groups$Partial@effects), 0)
  r2 <- show_variance(dg)
  expect_gt(nrow(r2@groups$Partial@shares), 0)
})

test_that("fit measures are below the names of the models", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  hs <- lavaan::HolzingerSwineford1939
  fits <- list(
    Full = lavaan::sem("x4 ~ x1\nx7 ~ x4 + x1", hs),
    Partial = lavaan::sem("x4 ~ x1\nx7 ~ x4", hs)
  )
  v <- lavaan::fitMeasures(fits$Partial)
  dg <- ob_path_diagram(fits, fit_measures = c("chisq", "cfi", "aic"))
  expect_named(dg@models, names(fits))
  expect_equal(dg@models[["Partial"]], paste0(
    "Partial\n\u03c7\u00b2(1) = ", sprintf("%.2f", v[["chisq"]]),
    ", CFI = ", sub("^0", "", sprintf("%.2f", v[["cfi"]])),
    ", AIC = ", formatC(v[["aic"]], format = "f", digits = 2, big.mark = ",")
  ))
  # groups are still chosen by name
  expect_no_error(restyle(dg, "x1", fill = "red", group = "Partial"))
  expect_error(ob_path_diagram(fits, fit_measures = "cif"), "cif")
  expect_error(ob_path_diagram(fits$Full, fit_measures = "cfi"), "list of models")
  expect_error(ob_path_diagram(list("y ~ x", "y ~ w"), fit_measures = "cfi"), "fitted")
})

test_that("fit measures are written as APA style writes them", {
  v <- c(chisq = 12.346, df = 5, pvalue = .0304, cfi = 1, rmsea = 0, cfi.robust = .987, npar = 1200, srmr = NA)
  shown <- vapply(setdiff(names(v), "df"), path_fit_measure, "", v = v, USE.NAMES = FALSE)
  expect_equal(shown, c(
    "\u03c7\u00b2(5) = 12.35", "p = .030", "CFI = 1.00", "RMSEA = .00",
    "CFI = .99", "parameters = 1,200", "SRMR = NA"
  ))
  expect_equal(path_fit_measure("pvalue", c(pvalue = 1e-5)), "p < .001")
})

test_that("lists that cannot be compared are errors", {
  skip_if_not_installed("lavaan")
  expect_error(ob_path_diagram(list("y ~ x")), "at least two")
  expect_error(ob_path_diagram(list(a = "y ~ x", a = "y ~ w")), "different names")
  expect_error(ob_path_diagram(list("y ~ x", 3)), "Model 2")
  expect_error(ob_path_diagram(list("f =~ x1 + x2", "y ~ f")), "latent variable")
  g <- data.frame(lhs = "y", op = "~", rhs = "x", group = 1:2)
  expect_error(ob_path_diagram(list("y ~ x", g)), "several groups")
})
