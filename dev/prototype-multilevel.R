# Prototype: path diagrams of multilevel models, in the style of Curran and
# Bauer (2007), from a fitted lme4 model (2026-12-23).
#
#   fit <- lme4::lmer(y ~ x1 * w + x2 * w + (x1 + x2 | school), data)
#   ggdiagram() + multilevel_diagram(multilevel_parts(fit), labels = "symbols")
#
# Run from the package folder, after devtools::load_all(). Two levels and one
# grouping variable.

# Reading the model ----

# Every column of the fixed effects is a level-1 part times a level-2 part,
# either of which can be 1. The column `x1:w` is the effect of `w` on the
# slope of `x1`, and `w` is its effect on the intercept (the slope of 1).
multilevel_parts <- function(fit) {
  if (!inherits(fit, "lmerMod")) {
    cli::cli_abort("{.arg fit} must be a model fitted with {.fn lme4::lmer}.")
  }
  groups <- lme4::getME(fit, "flist")
  if (length(groups) != 1 || length(lme4::VarCorr(fit)) != 1) {
    cli::cli_abort(c(
      "Only models with one grouping variable and one set of random effects can be drawn.",
      i = "This one groups by {.val {names(groups)}}, in {length(lme4::VarCorr(fit))} set{?s}."
    ))
  }
  g <- groups[[1]]
  X <- lme4::getME(fit, "X")
  b <- lme4::fixef(fit)
  pieces <- strsplit(names(b), ":", fixed = TRUE)
  singles <- setdiff(unique(unlist(pieces)), "(Intercept)")
  missing <- setdiff(singles, colnames(X))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.val {missing}} {?is/are} only in {?an interaction/interactions}, so {?its/their} level cannot be told."
    )
  }
  # a level-2 variable has one value in each group
  is_l2 <- vapply(singles, \(v) all(stats::ave(X[, v], g, FUN = \(z) max(z) - min(z)) < 1e-10), TRUE)
  part_of <- \(p, l2) {
    p <- p[p != "(Intercept)" & p %in% singles[is_l2 == l2]]
    if (length(p) == 0) "1" else paste(p, collapse = " \u00d7 ")
  }
  fixed <- tibble::tibble(
    l1 = vapply(pieces, part_of, "", l2 = FALSE),
    l2 = vapply(pieces, part_of, "", l2 = TRUE),
    gamma = unname(b)
  )
  v <- lme4::VarCorr(fit)[[1]]
  random <- vapply(strsplit(rownames(v), ":", fixed = TRUE), part_of, "", l2 = FALSE)
  tau <- matrix(c(v), nrow(v), dimnames = list(random, random))
  l1 <- unique(c("1", fixed$l1, random))
  list(
    outcome = as.character(stats::formula(fit)[[2]])[1],
    group = names(groups),
    l1 = l1,
    l2 = unique(c("1", fixed$l2)),
    fixed = fixed,
    tau = tau,
    sigma2 = stats::sigma(fit)^2
  )
}

# Drawing ----

multilevel_diagram <- function(
  m,
  labels = c("symbols", "estimates"),
  colors = c("#6B4B5E", "#515E72", "#376E6E", "#487956", "#747C3F", "#8A5A44"),
  row_sep = 3.2
) {
  labels <- rlang::arg_match(labels)
  number <- \(x) sub("-", "\u2212", formatC(x, digits = 2, format = "f"), fixed = TRUE)
  symbol <- \(letter, sub) paste0("*", letter, "*~", sub, "~")
  text <- \(letter, sub, value) if (labels == "symbols") symbol(letter, sub) else number(value)
  P <- length(m$l1)
  Q <- length(m$l2)
  l1_color <- rep_len(colors[1:3], P)
  l1_color[-1] <- rep_len(colors[2:3], P - 1)
  y_color <- colors[4]
  l2_color <- c(colors[1], rep_len(colors[5:6], Q - 1))
  box <- \(center, name, sub, fill) {
    ob_observed(center, m1 = 10, color = NA, fill = fill, label = ob_label(
      paste0(name, "~*", sub, "*~"), color = "white", fill = NA
    ))
  }
  one <- \(center, sub, fill) {
    ob_intercept(center, width = 2, fill = fill, color = NA, label = ob_label(
      paste0("1~", sub, "~"), color = "white", fill = NA
    ))
  }
  out <- list()
  add <- \(...) out <<- c(out, list(...))

  # level 1: predictors on the left, the outcome on the right
  at_y <- -(seq_len(P) - 1) * row_sep
  right <- 7 + 2.6 * P
  y <- box(ob_point(right, mean(at_y)), m$outcome, "ij", y_color)
  from <- lapply(seq_len(P), \(i) {
    if (i == 1) one(ob_point(0, 0), "1", l1_color[1]) else box(ob_point(0, at_y[i]), m$l1[i], "ij", l1_color[i])
  })
  # A coefficient is a circle on its path if it varies among the groups or
  # depends on a level-2 variable. Otherwise the path has its own label.
  is_random <- m$l1 %in% rownames(m$tau)
  is_circle <- is_random | m$l1 %in% m$fixed$l1[m$fixed$l2 != "1"]
  circles <- vector("list", P)
  paths <- list()
  for (i in seq_len(P)) {
    gamma <- m$fixed$gamma[m$fixed$l1 == m$l1[i] & m$fixed$l2 == "1"]
    args <- list(from[[i]], y, resect = 2, color = l1_color[i])
    if (!is_circle[i]) {
      args$label <- ob_label(text("&gamma;", paste0(i - 1, "0"), gamma), angle = 0, position = 0.3)
    }
    p <- do.call(connect, args)
    paths <- c(paths, list(p))
    if (is_circle[i]) {
      across <- (3.6 + 2.3 * (i - 1)) / right
      circles[[i]] <- ob_circle(p@midpoint(across), radius = 0.6, color = NA, fill = l1_color[i], label = ob_label(
        paste0("*&beta;*~", i - 1, "*j*~"), color = "white", fill = NA
      ))
    }
  }

  # level 2: above, with an arrow to each coefficient it predicts
  top <- row_sep + 0.8
  l2_x <- if (Q == 1) 5 else seq(5, right, length.out = Q)
  l2 <- lapply(seq_len(Q), \(q) {
    if (q == 1) one(ob_point(l2_x[1], top), "2", l2_color[1]) else box(ob_point(l2_x[q], top), m$l2[q], "j", l2_color[q])
  })
  arrows <- m$fixed[m$fixed$l1 %in% m$l1[is_circle], ]
  arrows$i <- match(arrows$l1, m$l1)
  arrows$q <- match(arrows$l2, m$l2)
  used <- seq_len(Q) %in% arrows$q
  join <- \(k, ...) connect(l2[[arrows$q[k]]], circles[[arrows$i[k]]], resect = 2, color = l2_color[arrows$q[k]], ...)
  ends <- lapply(seq_len(nrow(arrows)), \(k) {
    a <- join(k)
    rbind(c(a@p1@x, a@p1@y), c(a@p2@x, a@p2@y))
  })
  level_1 <- lapply(paths, \(a) rbind(c(a@p1@x, a@p1@y), c(a@p2@x, a@p2@y)))
  spots <- label_spots(ends, others = level_1)
  gammas <- lapply(seq_len(nrow(arrows)), \(k) {
    sub <- paste0(arrows$i[k] - 1, arrows$q[k] - 1)
    join(k, label = ob_label(text("&gamma;", sub, arrows$gamma[k]), angle = 0, position = spots[k]))
  })

  # random effects: below and left of their coefficients
  u <- list()
  for (i in which(is_random)) {
    ui <- place(
      ob_circle(radius = 0.45, color = NA, fill = l1_color[i], label = ob_label(
        paste0("*u*~", i - 1, "*j*~"), color = "white", fill = NA
      )),
      circles[[i]], "southwest", 0.5
    )
    u[[m$l1[i]]] <- ui
    add(connect(ui, circles[[i]], resect = 1, color = l1_color[i], linewidth = 0.5))
    add(ob_variance(ui, "east", looseness = 1.9, resect = 1, linewidth = 0.5, color = l1_color[i], label = ob_label(
      text("&tau;", paste0(i - 1, i - 1), m$tau[m$l1[i], m$l1[i]]), color = l1_color[i], fill = NA, hjust = 0
    )))
  }
  ids <- names(u)
  for (a in seq_along(ids)) {
    for (b in seq_along(ids)) {
      if (a < b) {
        ij <- match(ids[c(a, b)], m$l1)
        add(ob_covariance(
          u[[b]]@point_at(degree(180 + 15 * (b - a - 1))),
          u[[a]]@point_at(degree(270 - 25 * (b - a - 1))),
          linewidth = 0.5, resect = 1, color = "gray35",
          bend = 10 * (b - a - 1),
          label = ob_label(text("&tau;", paste0(ij[1] - 1, ij[2] - 1), m$tau[ids[a], ids[b]]), color = "gray35")
        ))
      }
    }
  }

  # the level-1 residual
  e <- place(
    ob_circle(radius = 0.6, color = NA, fill = y_color, label = ob_label("*e*~*ij*~", color = "white", fill = NA)),
    y, "right", 0.9
  )
  add(connect(e, y, resect = 2, color = y_color))
  add(ob_variance(e, "east", looseness = 1.7, color = y_color, label = ob_label(
    if (labels == "symbols") "*&sigma;*^2^" else number(m$sigma2), color = y_color, fill = NA, hjust = 0
  )))
  c(paths, gammas, out, l2[used], from, list(y, e), Filter(Negate(is.null), circles), unname(u))
}

# Where along each arrow its label goes: as far as it can be from the other
# arrows and the labels already placed. Labels are wider than tall, so
# distances up and down count double.
label_spots <- function(ends, others = list(), tries = seq(0.2, 0.7, by = 0.05)) {
  wide <- \(e) cbind(e[, 1], 2 * e[, 2])
  ends <- lapply(ends, wide)
  others <- lapply(others, wide)
  at <- \(e, t) e[1, ] + t * (e[2, ] - e[1, ])
  gap <- \(p, e) {
    d <- e[2, ] - e[1, ]
    t <- min(max(sum((p - e[1, ]) * d) / sum(d^2), 0), 1)
    sqrt(sum((p - at(e, t))^2))
  }
  out <- rep(0.4, length(ends))
  placed <- list()
  for (k in seq_along(ends)) {
    room <- vapply(tries, \(t) {
      p <- at(ends[[k]], t)
      min(
        # past a point, more room does not matter, and the middle is best
        1.4,
        vapply(c(ends[-k], others), \(e) gap(p, e), 0),
        vapply(placed, \(q) sqrt(sum((p - q)^2)) / 1.5, 0)
      ) - 0.2 * abs(t - 0.4)
    }, 0)
    out[k] <- tries[which.max(room)]
    placed <- c(placed, list(at(ends[[k]], out[k])))
  }
  out
}
