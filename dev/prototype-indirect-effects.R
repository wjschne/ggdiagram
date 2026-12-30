# Prototype: indirect effects in ob_path_diagram() (priorities.md, section 5;
# idea 27 in figure-ideas.md)
#
# lavaan's defined parameters (`ind := a*b`) are not drawn. Two places for
# them, to compare:
#
# - "mediators": an effect that goes through one mediator (or one chain of
#   them) is beside it, and all others are in a list under the diagram
# - "list": all are in the list, each with its chain of variables
#
# The list was clear in all six models, so it is the default. Beside the
# mediators, text reads well with one or two mediators and no variances. With
# three, the middle one has no free side. In serial mediation, chains share
# paths, so colors cannot show a whole chain.
#
# Run from the package root: source("dev/prototype-indirect-effects.R")
# (set PROTO_DRAW=1 to draw the models, and PROTO_OUT to choose where the
# pictures go)

devtools::load_all(quiet = TRUE)

# What a defined parameter is made of ----

# A formula as a sum of products: a list of terms, each with a number (`k`)
# and the labels it multiplies (`by`, sorted). NULL if it is anything else.
effect_terms <- function(e, defined = list()) {
  combine <- function(terms) {
    if (length(terms) == 0) {
      return(list())
    }
    key <- vapply(terms, \(t) paste(t$by, collapse = "*"), "")
    out <- lapply(split(terms, factor(key, unique(key))), \(s) {
      list(k = sum(vapply(s, \(t) t$k, 0)), by = s[[1]]$by)
    })
    unname(Filter(\(t) t$k != 0, out))
  }
  times <- function(a, b) {
    combine(unlist(lapply(a, \(s) lapply(b, \(t) list(k = s$k * t$k, by = sort(c(s$by, t$by))))), recursive = FALSE))
  }
  if (is.numeric(e)) {
    return(list(list(k = e, by = character(0))))
  }
  if (is.name(e)) {
    v <- as.character(e)
    if (!is.null(defined[[v]])) {
      return(effect_terms(defined[[v]], defined[names(defined) != v]))
    }
    return(list(list(k = 1, by = v)))
  }
  f <- as.character(e[[1]])[1]
  a <- lapply(as.list(e)[-1], effect_terms, defined = defined)
  if (!(f %in% c("(", "+", "-", "*", "/", "^")) || any(vapply(a, is.null, NA))) {
    return(NULL)
  }
  minus <- \(t) times(list(list(k = -1, by = character(0))), t)
  constant <- \(t) length(t) == 1 && length(t[[1]]$by) == 0
  switch(
    f,
    "(" = a[[1]],
    "+" = if (length(a) == 1) a[[1]] else combine(c(a[[1]], a[[2]])),
    "-" = if (length(a) == 1) minus(a[[1]]) else combine(c(a[[1]], minus(a[[2]]))),
    "*" = times(a[[1]], a[[2]]),
    "/" = if (constant(a[[2]])) times(a[[1]], list(list(k = 1 / a[[2]][[1]]$k, by = character(0)))),
    "^" = if (constant(a[[2]]) && a[[2]][[1]]$k %in% 1:5) Reduce(times, rep(a[1], a[[2]][[1]]$k))
  )
}

# The variables that a product of labels runs through, first to last, or
# NULL if its paths do not make one chain. A label can be on several paths
# that are held equal, so each of them is tried.
effect_chain <- function(by, paths) {
  use <- lapply(by, \(l) which(paths$label == l))
  if (length(by) == 0 || any(lengths(use) == 0)) {
    return(NULL)
  }
  tries <- expand.grid(use)
  if (nrow(tries) > 500) {
    return(NULL)
  }
  found <- lapply(seq_len(nrow(tries)), \(i) {
    p <- paths[unlist(tries[i, ]), ]
    if (anyDuplicated(p$from) || anyDuplicated(p$to)) {
      return(NULL)
    }
    start <- setdiff(p$from, p$to)
    if (length(start) != 1) {
      return(NULL)
    }
    v <- start
    while (length(v) <= nrow(p)) {
      v <- c(v, p$to[p$from == v[length(v)]])
    }
    v
  })
  found <- unique(Filter(Negate(is.null), found))
  # (paths held equal can make the same product in more than one place)
  if (length(found) == 1) found[[1]]
}

# Each defined parameter: its kind, chains, and mediators
defined_effects <- function(fit) {
  pt <- lavaan::parTable(fit)
  own <- pt[pt$op == ":=", ]
  if (nrow(own) == 0) {
    cli::cli_abort(c(
      "The model has no defined effects.",
      i = "Label the paths and define them, e.g., {.code m ~ a*x}, {.code y ~ b*m}, and {.code indirect := a*b}."
    ))
  }
  is_path <- pt$op == "~" & (if (is.null(pt$group)) TRUE else pt$group <= 1)
  paths <- data.frame(
    from = pt$rhs[is_path],
    to = pt$lhs[is_path],
    label = ifelse(nzchar(pt$label[is_path]), pt$label[is_path], pt$plabel[is_path])
  )
  formulas <- stats::setNames(lapply(own$rhs, str2lang), own$lhs)
  lapply(stats::setNames(names(formulas), names(formulas)), \(n) {
    terms <- effect_terms(formulas[[n]], formulas[names(formulas) != n])
    chains <- lapply(terms, \(t) effect_chain(t$by, paths))
    k <- vapply(terms, \(t) t$k, 0)
    known <- length(chains) > 0 && !any(vapply(chains, is.null, NA))
    if (!known) {
      return(list(name = n, kind = "other", via = character(0), chains = list()))
    }
    inner <- unique(lapply(chains, \(v) v[-c(1, length(v))]))
    # x:w stands for the path from x that w changes
    from <- unique(vapply(chains, \(v) v[1], ""))
    focal <- unique(sub(":.*", "", from))
    to <- unique(vapply(chains, \(v) v[length(v)], ""))
    same <- length(to) == 1 && length(focal) == 1
    kind <- if (same && length(chains) == 1 && k == 1 && length(inner[[1]]) > 0) {
      "indirect"
    } else if (same && length(inner) == 1 && length(inner[[1]]) > 0) {
      # one route, at some value of a moderator
      "conditional"
    } else if (same && length(from) == 1 && all(k == 1)) {
      if (length(chains) == 1) {
        "direct"
      } else if (any(lengths(chains) == 2)) {
        "total"
      } else {
        "total indirect"
      }
    } else {
      "other"
    }
    list(
      name = n,
      kind = kind,
      via = if (kind %in% c("indirect", "conditional")) inner[[1]] else character(0),
      from = from[1],
      to = to[1],
      chains = chains
    )
  })
}

# Text ----

effect_numbers <- function(fit, names, standardized = TRUE, digits = 2) {
  d <- if (standardized) {
    lavaan::standardizedSolution(fit)
  } else {
    lavaan::parameterEstimates(fit)
  }
  est <- if (standardized) d$est.std else d$est
  i <- match(names, ifelse(d$op == ":=", d$lhs, NA))
  num <- function(x) {
    s <- formatC(x, digits = digits, format = "f")
    s <- sub("^-(0*\\.?0*)$", "\\1", s)
    if (standardized) s <- sub("^(-?)0\\.", "\\1.", s)
    sub("-", "\u2212", s, fixed = TRUE)
  }
  paste0(num(est[i]), " [", num(d$ci.lower[i]), ", ", num(d$ci.upper[i]), "]")
}

# Drawing ----

# everything drawn, as points, to place text past it
drawn_points <- function(dg) {
  b <- ggplot2::ggplot_build(ggdiagram() + dg)
  do.call(rbind, lapply(b@data, \(d) {
    if (all(c("x", "y") %in% names(d))) {
      data.frame(x = as.numeric(d$x), y = as.numeric(d$y))
    }
  })) |>
    stats::na.omit()
}

mediation_diagram <- function(
  fit,
  where = c("list", "mediators"),
  names = NULL, # readable names: c(ind1 = "Indirect through m1")
  color = NULL, # one for each mediator, for its chain and effect
  standardized = TRUE,
  ...
) {
  where <- match.arg(where)
  dots <- list(...)
  effects <- defined_effects(fit)
  text <- stats::setNames(effect_numbers(fit, names(effects), standardized), names(effects))
  estimates <- if (standardized) "std.all" else "est"
  dg <- ob_path_diagram(fit, estimates = estimates, ...)

  # several effects of one route (e.g., at values of a moderator) are told
  # apart by their own names
  route <- vapply(effects, \(e) paste(e$via, collapse = "\r"), "")
  alike <- stats::setNames(nzchar(route) & route %in% route[duplicated(route)], names(effects))
  spelled <- function(v) paste(v, collapse = " \u2192 ")
  title <- function(e) {
    given <- names[e$name]
    if (!is.null(names) && !is.na(given)) {
      return(unname(given))
    }
    if (alike[[e$name]]) {
      return(paste0(e$name, ", ", spelled(c(e$from, e$via, e$to))))
    }
    switch(
      e$kind,
      indirect = spelled(e$chains[[1]]),
      direct = paste("Direct,", spelled(c(e$from, e$to))),
      total = paste("Total,", spelled(c(e$from, e$to))),
      "total indirect" = paste("Total indirect,", spelled(c(e$from, e$to))),
      e$name
    )
  }

  beside <- if (where == "mediators") Filter(\(e) length(e$via) > 0, effects) else list()
  lay <- dg@layout
  # mediators between others in their layer have no free side unless there
  # is room for the text between neighbors
  middle <- vapply(beside, \(e) {
    length(e$via) == 1 && any(vapply(e$via, \(v) {
      i <- match(v, lay$id)
      peers <- lay$order[which(lay$rank == lay$rank[i])]
      lay$order[i] > min(peers) && lay$order[i] < max(peers) && lay$type[i] == "observed"
    }, NA))
  }, NA)
  if (any(middle) && is.null(dots$node_sep)) {
    dg <- ob_path_diagram(fit, estimates = estimates, node_sep = 3, ...)
    lay <- dg@layout
  }
  at <- \(v) c(lay$x[match(v, lay$id)], lay$y[match(v, lay$id)])
  pts <- drawn_points(dg)
  em <- path_em(lay)

  if (!is.null(color)) {
    vias <- unique(vapply(beside, \(e) paste(e$via, collapse = "\r"), ""))
    color <- stats::setNames(rep_len(color, length(vias)), vias)
    ids <- lapply(beside, \(e) unique(unlist(lapply(e$chains, \(v) paste(v[-1], "~", v[-length(v)])))))
    groups <- split(ids, factor(vapply(beside, \(e) paste(e$via, collapse = "\r"), ""), vias))
    groups <- lapply(groups, \(g) intersect(unique(unlist(g)), names(dg@recipes)))
    # a path in two chains stays black
    shared <- names(which(table(unlist(groups)) > 1))
    for (g in names(groups)) {
      own <- setdiff(groups[[g]], shared)
      if (length(own) > 0) dg <- restyle(dg, own, color = color[[g]])
    }
  }

  labels <- list()
  # effects that share a route are one block of text
  routes <- split(beside, factor(
    vapply(beside, \(e) paste(e$via, collapse = "\r"), ""),
    unique(vapply(beside, \(e) paste(e$via, collapse = "\r"), ""))
  ))
  # one mediator first, so that longer chains go outside them
  routes <- routes[order(lengths(lapply(routes, \(r) r[[1]]$via)))]
  for (r in names(routes)) {
    es <- routes[[r]]
    via <- es[[1]]$via
    ends <- rbind(at(es[[1]]$from), at(es[[1]]$to))
    if (anyNA(ends)) ends <- cbind(range(lay$x), mean(lay$y))
    m <- colMeans(do.call(rbind, lapply(via, at)))
    rows <- vapply(es, \(e) {
      given <- !is.null(names) && !is.na(names[e$name])
      if (!given && length(es) > 1) {
        return(paste(e$name, text[[e$name]]))
      }
      paste0(if (given || length(es) > 1 || e$kind != "indirect") {
        title(e)
      } else if (length(via) > 1) {
        paste("Indirect through", paste(via, collapse = " and "))
      } else {
        "Indirect"
      }, if (length(es) > 1) " " else "<br>", text[[e$name]])
    }, "")
    size <- label_size_estimate(rows, em)
    half <- max(size$width) / 2 / if (length(es) > 1) 1 else 1.5
    is_middle <- isTRUE(middle[es[[1]]$name])
    level <- dg@direction %in% c("left", "right") || any(lay$type == "latent")
    # away from the line between the cause and the effect
    line <- if (level) mean(ends[, 2]) else mean(ends[, 1])
    off <- m[if (level) 2 else 1] - line
    side <- if (abs(off) > 1e-6) {
      sign(off)
    } else {
      # on the line: away from the direct path, which passes on the side
      # without the variance
      a <- dg@outward[[via[1]]] * pi / 180
      s <- round(if (level) sin(a) else cos(a))
      if (s == 0) 1 else s
    }
    k <- if (level) 2 else 1
    if (is_middle) {
      # opposite its variance, just beyond the node
      out <- dg@outward[[via]] * pi / 180 + pi
      p <- m + (1 + 0.5 * em) * c(cos(out), sin(out))
      just <- c(0.5, if (sin(out) > 0) 0 else 1)
    } else {
      near <- pts[abs(pts[[3 - k]] - m[3 - k]) < half + 0.2, k]
      p <- m
      p[k] <- side * max(side * near) + side * 1.9 * em
      just <- if (level) c(0.5, if (side > 0) 0 else 1) else c(if (side > 0) 0 else 1, 0.5)
    }
    l <- ob_label(
      paste(rows, collapse = "<br>"),
      center = ob_point(p[1], p[2]),
      hjust = just[1],
      vjust = just[2],
      color = if (is.null(color)) "black" else color[[r]],
      fill = NA
    )
    labels <- c(labels, list(l))
    # later text goes past this text
    high <- 1.6 * em * (if (length(es) > 1) length(es) else 2)
    pts <- rbind(pts, data.frame(
      x = p[1] + c(-half, half),
      y = p[2] + (0.5 - just[2]) * 2 * high * c(1, 1)
    ))
  }

  listed <- effects[setdiff(names(effects), names(beside))]
  if (length(listed) > 0) {
    y <- min(pts$y) - 2 * em
    x <- mean(range(pts$x))
    labels <- c(labels, list(
      ob_label(paste(vapply(listed, title, ""), collapse = "<br>"), center = ob_point(x, y), hjust = 1, vjust = 1, halign = 1, fill = NA),
      ob_label(paste(text[names(listed)], collapse = "<br>"), center = ob_point(x, y), hjust = 0, vjust = 1, halign = 0, fill = NA)
    ))
  }
  list(diagram = dg, labels = labels, effects = effects)
}

# Models ----

out <- Sys.getenv("PROTO_OUT", tempdir())
save_as <- function(name, m, width = 7, height = 5) {
  p <- ggdiagram() + m$diagram + m$labels + label_room()
  ggplot2::ggsave(file.path(out, paste0(name, ".png")), p, width = width, height = height, dpi = 100, bg = "white")
  invisible(p)
}

proto_data <- function(n = 600) {
  set.seed(3)
  d <- data.frame(x = rnorm(n), w = rnorm(n))
  d$m1 <- .5 * d$x + .2 * d$w + .25 * d$x * d$w + rnorm(n)
  d$m2 <- -.4 * d$x + .4 * d$m1 + rnorm(n)
  d$m3 <- .3 * d$x + rnorm(n)
  d$y <- .4 * d$m1 - .3 * d$m2 + .3 * d$m3 + .15 * d$x + rnorm(n)
  for (f in c("x", "m1", "m2", "y")) {
    for (i in 1:3) d[[paste0(f, "_", i)]] <- d[[f]] + rnorm(n, sd = .6)
  }
  d
}

proto_mediation <- list(
  one = "m1 ~ a*x\n y ~ b*m1 + c*x\n ind := a*b\n total := ind + c",
  parallel = "m1 ~ a1*x\n m2 ~ a2*x\n y ~ b1*m1 + b2*m2 + c*x\n m1 ~~ m2
    ind1 := a1*b1\n ind2 := a2*b2\n total := ind1 + ind2 + c\n difference := ind1 - ind2",
  parallel_three = "m1 ~ a1*x\n m2 ~ a2*x\n m3 ~ a3*x\n y ~ b1*m1 + b2*m2 + b3*m3 + c*x
    ind1 := a1*b1\n ind2 := a2*b2\n ind3 := a3*b3\n total := ind1 + ind2 + ind3 + c",
  serial = "m1 ~ a1*x\n m2 ~ a2*x + d*m1\n y ~ b1*m1 + b2*m2 + c*x
    ind1 := a1*b1\n ind2 := a2*b2\n serial := a1*d*b2\n indirect := ind1 + ind2 + serial\n total := indirect + c",
  latent = "X =~ x_1 + x_2 + x_3\n M =~ m1_1 + m1_2 + m1_3\n Y =~ y_1 + y_2 + y_3
    M ~ a*X\n Y ~ b*M + c*X\n ind := a*b\n total := ind + c",
  moderated = "m1 ~ a*x + w + aw*x:w\n y ~ b*m1 + c*x
    low := (a - aw)*b\n average := a*b\n high := (a + aw)*b\n index := aw*b"
)

proto_draw <- function(k) {
  fit <- lavaan::sem(proto_mediation[[k]], proto_data())
  save_as(paste0(k, "_mediators"), mediation_diagram(fit, "mediators"))
  save_as(paste0(k, "_list"), mediation_diagram(fit, "list"))
}
if (nzchar(Sys.getenv("PROTO_DRAW"))) {
  for (k in names(proto_mediation)) proto_draw(k)
}
