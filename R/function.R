fn_styles <- c(path_styles, "n")

# Function geometry ----

# Points along y = f(x) for x from xlim[1] to xlim[2], mapped to the plot:
# (x * x_scale, f(x) * y_scale), turned by `angle` (radians) about the
# origin, then moved to (x0, y0). Points where f(x) is not finite are
# dropped, and `piece` numbers each unbroken run of points, so that a curve
# with a gap (e.g., 1 / x around 0) is drawn in pieces.
fn_points <- function(f, xlim, x0, y0, x_scale, y_scale, angle, n) {
  u <- seq(xlim[1], xlim[2], length.out = max(2, n))
  v <- f(u)
  ok <- is.finite(v)
  xy <- fn_map(u, v, x0, y0, x_scale, y_scale, angle)
  piece <- cumsum(c(TRUE, diff(ok) != 0))
  d <- tibble::tibble(x = xy$x, y = xy$y, piece = piece)[ok, ]
  # number the pieces 1, 2, ... and drop runs of a single point, which
  # cannot be drawn as a line
  d$piece <- match(d$piece, unique(d$piece))
  keep <- d$piece %in% which(tabulate(d$piece) > 1)
  d <- d[keep, ]
  d$piece <- match(d$piece, unique(d$piece))
  d
}

# Maps the function's coordinates (u = x, v = f(x)) to the plot: stretched,
# turned by `angle` (radians), and moved to (x0, y0)
fn_map <- function(u, v, x0, y0, x_scale, y_scale, angle) {
  u <- u * x_scale
  v <- v * y_scale
  list(
    x = x0 + u * cos(angle) - v * sin(angle),
    y = y0 + u * sin(angle) + v * cos(angle)
  )
}

# The direction of a curve in the plot at x (the derivative of the
# mapping, from a central difference), as a unit vector
fn_direction <- function(f, x, x_scale, y_scale, angle) {
  h <- 1e-5 * max(1, abs(x))
  dv <- (f(x + h) - f(x - h)) / (2 * h)
  d <- fn_map(1, dv, 0, 0, x_scale, y_scale, angle)
  len <- sqrt(d$x^2 + d$y^2)
  list(x = d$x / len, y = d$y / len)
}

# Pairs curves with values: one curve takes every value, and otherwise
# curves and values are matched (each recycled when it has one)
fn_pairs <- function(object, value, arg, call = rlang::caller_env()) {
  if (!is.numeric(value) || length(value) == 0) {
    cli::cli_abort(
      "{.arg {arg}} must be one or more numbers, not {.obj_type_friendly {value}}.",
      call = call
    )
  }
  k <- object@length
  if (k > 1 && length(value) > 1 && length(value) != k) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must have one value or one for each curve.",
        x = "There {cli::qty(k)}{?is/are} {k} curve{?s} and {length(value)} values."
      ),
      call = call
    )
  }
  n <- max(k, length(value))
  list(i = rep_len(seq_len(k), n), value = rep_len(value, n))
}

# The point of each curve at function x values, and the curve's direction
# there
fn_at <- function(object, x, call = rlang::caller_env()) {
  pr <- fn_pairs(object, x, "x", call = call)
  d <- object@tibble
  i <- pr$i
  x <- pr$value
  a <- d$angle[i] * pi / 180
  v <- purrr::map2_dbl(i, x, \(ii, xx) d$f[[ii]](xx))
  v[!is.finite(v)] <- NA_real_
  p <- fn_map(x, v, d$x[i], d$y[i], d$x_scale[i], d$y_scale[i], a)
  dir <- purrr::pmap(
    list(i, x, a),
    \(ii, xx, aa) {
      fn_direction(d$f[[ii]], xx, d$x_scale[ii], d$y_scale[ii], aa)
    }
  )
  list(
    x = p$x,
    y = p$y,
    dx = purrr::map_dbl(dir, "x"),
    dy = purrr::map_dbl(dir, "y")
  )
}

# Values of the function's x (u) on curve i of tibble `d` where g(X, Y),
# a function of plot coordinates, is 0 or changes sign, in order along the
# curve. A grid of points finds sign changes, which are then solved: with
# uniroot() if g is continuous (e.g., a distance from a line), keeping only
# roots where g is near 0, so that a jump across a pole (e.g., 1 / x at 0)
# is not a root; by bisection if g gives only a sign (e.g., inside()).
fn_solve <- function(d, i, g, continuous = TRUE) {
  f <- d$f[[i]]
  a <- d$angle[i] * pi / 180
  h <- \(u) {
    p <- fn_map(u, f(u), d$x[i], d$y[i], d$x_scale[i], d$y_scale[i], a)
    g(p$x, p$y)
  }
  n <- d[["n"]][i] %||% 101
  u_grid <- seq(d$xlim[[i]][1], d$xlim[[i]][2],
                length.out = max(1001, 10 * n))
  gu <- h(u_grid)
  ok <- is.finite(gu)
  if (!any(ok)) {
    return(numeric(0))
  }
  # grid points within rounding error of 0 count as on it (e.g., sin(2 * pi)
  # is not exactly 0)
  tol <- if (continuous) 1e-10 * max(1, abs(gu[ok])) else 0
  on <- ok & abs(gu) <= tol
  m <- length(gu)
  bracket <- which(ok[-m] & ok[-1] & !on[-m] & !on[-1] & gu[-m] * gu[-1] < 0)
  roots <- purrr::map_dbl(bracket, \(j) {
    lo <- u_grid[j]
    hi <- u_grid[j + 1]
    if (continuous) {
      return(stats::uniroot(h, c(lo, hi), tol = 1e-12)$root)
    }
    s_lo <- sign(gu[j])
    for (k in 1:60) {
      mid <- (lo + hi) / 2
      s_mid <- sign(h(mid))
      if (s_mid == 0) {
        return(mid)
      }
      if (s_mid == s_lo) lo <- mid else hi <- mid
    }
    (lo + hi) / 2
  })
  if (continuous) {
    roots <- roots[abs(h(roots)) <= 1e-6 * max(1, abs(gu[ok]))]
  }
  sort(c(u_grid[on], roots))
}

# The points of curve i of tibble `d` at function x values `u`
fn_points_at_u <- function(d, i, u) {
  fn_map(u, d$f[[i]](u), d$x[i], d$y[i], d$x_scale[i], d$y_scale[i],
         d$angle[i] * pi / 180)
}

# Where the curves cross the vertical (axis "x") or horizontal (axis "y")
# lines at `value`, in plot coordinates, within each curve's domain: curve
# by curve, then value by value, in order along the curve
fn_point_at <- function(object, value, axis = c("x", "y"),
                        call = rlang::caller_env()) {
  axis <- rlang::arg_match(axis, error_call = call)
  if (!is.numeric(value)) {
    cli::cli_abort(
      "{.arg {axis}} must be numeric, not {.obj_type_friendly {value}}.",
      call = call
    )
  }
  value <- value[!is.na(value)]
  d <- object@tibble
  xy <- purrr::map(seq_len(nrow(d)), \(i) {
    purrr::map(value, \(v) {
      g <- if (axis == "x") \(X, Y) X - v else \(X, Y) Y - v
      uu <- fn_solve(d, i, g)
      if (length(uu) == 0) {
        return(NULL)
      }
      p <- fn_points_at_u(d, i, uu)
      p[[axis]] <- rep(v, length(uu))
      cbind(p$x, p$y)
    })
  }) |>
    purrr::list_flatten() |>
    purrr::compact()
  fn_bind_xy(xy)
}

# One ob_point from a list of two-column matrices, empty if there are none
fn_bind_xy <- function(xy, ...) {
  xy <- purrr::compact(xy)
  if (length(xy) == 0) {
    return(ob_point(numeric(0), numeric(0)))
  }
  m <- do.call(rbind, xy)
  ob_point(m[, 1], m[, 2], ...)
}

# Pairs the curves of an ob_function with the shapes of another object:
# one of either goes with every one of the other, and otherwise they are
# matched
fn_pair_shapes <- function(x, y, call = rlang::caller_env()) {
  k <- x@length
  m <- y@length
  if (k > 1 && m > 1 && k != m) {
    cli::cli_abort(
      "Objects have incompatible lengths ({k} and {m}).",
      call = call
    )
  }
  n <- max(k, m)
  list(i = rep_len(seq_len(k), n), j = rep_len(seq_len(m), n))
}

# Where curves of an ob_function cross other shapes: `g_of(yy)` gives, for
# one shape, a function of plot coordinates that is 0 on the shape (or
# changes sign there, if `continuous` is FALSE); `keep(yy, X, Y)` can drop
# crossings (e.g., beyond the ends of a segment)
fn_intersect <- function(x, y, g_of, continuous = TRUE, keep = NULL,
                         ..., call = rlang::caller_env()) {
  pr <- fn_pair_shapes(x, y, call = call)
  d <- x@tibble
  ys <- unbind(y)
  xy <- purrr::map2(pr$i, pr$j, \(i, j) {
    yy <- ys[[j]]
    uu <- fn_solve(d, i, g_of(yy), continuous = continuous)
    if (length(uu) == 0) {
      return(NULL)
    }
    p <- fn_points_at_u(d, i, uu)
    if (!is.null(keep)) {
      k <- keep(yy, p$x, p$y)
      p$x <- p$x[k]
      p$y <- p$y[k]
    }
    if (length(p$x) == 0) NULL else cbind(p$x, p$y)
  })
  fn_bind_xy(xy, ...)
}

# The point of curve i nearest to the point q: the nearest grid point,
# refined with optimize() between its neighbors
fn_nearest <- function(d, i, q) {
  dist2 <- \(u) {
    p <- fn_points_at_u(d, i, u)
    r <- (p$x - q@x)^2 + (p$y - q@y)^2
    r[!is.finite(r)] <- Inf
    r
  }
  n <- d[["n"]][i] %||% 101
  u_grid <- seq(d$xlim[[i]][1], d$xlim[[i]][2],
                length.out = max(1001, 10 * n))
  r <- dist2(u_grid)
  j <- which.min(r)
  if (length(j) == 0) {
    return(c(NA_real_, NA_real_))
  }
  lo <- u_grid[max(1, j - 1)]
  hi <- u_grid[min(length(u_grid), j + 1)]
  u <- stats::optimize(dist2, c(lo, hi), tol = 1e-12)$minimum
  if (dist2(u) > r[j]) {
    u <- u_grid[j]
  }
  p <- fn_points_at_u(d, i, u)
  c(p$x, p$y)
}

# The point of each curve nearest to points `q`, paired as in
# fn_pair_shapes()
fn_nearest_points <- function(x, q, call = rlang::caller_env()) {
  pr <- fn_pair_shapes(x, q, call = call)
  d <- x@tibble
  qs <- unbind(q)
  xy <- purrr::map2(pr$i, pr$j, \(i, j) {
    matrix(fn_nearest(d, i, qs[[j]]), nrow = 1)
  })
  fn_bind_xy(xy)
}

# The point at `position` (a fraction of its length) along each curve,
# measured along its drawn points (the gaps between pieces have no length)
fn_midpoint <- function(x, position, ..., call = rlang::caller_env()) {
  pr <- fn_pairs(x, position, "position", call = call)
  d <- x@tibble
  n <- rep_len(d[["n"]] %||% 101, nrow(d))
  xy <- purrr::map2(pr$i, pr$value, \(i, pos) {
    if (is.na(pos) || pos < 0 || pos > 1) {
      return(matrix(c(NA_real_, NA_real_), nrow = 1))
    }
    pts <- fn_points(
      d$f[[i]], d$xlim[[i]], d$x[i], d$y[i], d$x_scale[i], d$y_scale[i],
      d$angle[i] * pi / 180, n[i]
    )
    m <- nrow(pts)
    if (m < 2) {
      return(matrix(c(NA_real_, NA_real_), nrow = 1))
    }
    step <- sqrt(diff(pts$x)^2 + diff(pts$y)^2)
    step[diff(pts$piece) != 0] <- 0
    cum <- c(0, cumsum(step))
    target <- pos * cum[m]
    # the step that ends at or after the target; at a gap, the end of the
    # earlier piece
    j <- max(1, min(which(cum >= target)) - 1)
    t <- if (step[j] > 0) (target - cum[j]) / step[j] else 0
    matrix(
      c(pts$x[j] + t * (pts$x[j + 1] - pts$x[j]),
        pts$y[j] + t * (pts$y[j + 1] - pts$y[j])),
      nrow = 1
    )
  })
  fn_bind_xy(xy, ...)
}

# The region between each curve and its baseline (the function's
# y = baseline), from x = `from` to x = `to`, as an ob_polygon. Curves and
# values are paired as in fn_pairs(); `from` and `to` default to each
# curve's domain.
fn_area <- function(object, from, to, baseline, ..., call = rlang::caller_env()) {
  d <- object@tibble
  k <- object@length
  if (is.null(from)) from <- purrr::map_dbl(d$xlim, 1)
  if (is.null(to)) to <- purrr::map_dbl(d$xlim, 2)
  args <- list(from = from, to = to, baseline = baseline)
  for (nm in names(args)) {
    v <- args[[nm]]
    if (!is.numeric(v) || length(v) == 0 || !all(is.finite(v))) {
      cli::cli_abort(
        "{.arg {nm}} must be one or more finite numbers, not {.obj_type_friendly {v}}.",
        call = call
      )
    }
  }
  lens <- c(curves = k, purrr::map_int(args, length))
  n <- max(lens)
  if (!all(lens %in% c(1L, n))) {
    cli::cli_abort(
      c(
        "{.arg from}, {.arg to}, and {.arg baseline} must have one value or the same number as each other (and as the curves, when there are several).",
        x = "Curves: {k}; {.arg from}: {lens[['from']]}; {.arg to}: {lens[['to']]}; {.arg baseline}: {lens[['baseline']]}."
      ),
      call = call
    )
  }
  i <- rep_len(seq_len(k), n)
  from <- rep_len(from, n)
  to <- rep_len(to, n)
  baseline <- rep_len(baseline, n)
  if (any(from == to)) {
    cli::cli_abort("{.arg from} and {.arg to} must differ.", call = call)
  }
  n_pts <- rep_len(d[["n"]] %||% 101, k)
  p <- purrr::map(seq_len(n), \(j) {
    ii <- i[j]
    u <- seq(from[j], to[j], length.out = max(2, n_pts[ii]))
    v <- d$f[[ii]](u)
    ok <- is.finite(v)
    uu <- c(u[ok], rev(u))
    vv <- c(v[ok], rep(baseline[j], length(u)))
    xy <- fn_map(uu, vv, d$x[ii], d$y[ii], d$x_scale[ii], d$y_scale[ii],
                 d$angle[ii] * pi / 180)
    ob_point(xy$x, xy$y)
  })
  s <- ob_style(color = NA_character_, fill = "gray80") + ob_style(...)
  ob_polygon(p = p, style = s)
}

# The y_scale that puts the farthest point of each curve from its axis
# (the largest |f(x)| over the domain) `height` from it
fn_height_scale <- function(f, xlim, n, height, call = rlang::caller_env()) {
  purrr::pmap_dbl(list(f, xlim, n, height), \(ff, xl, nn, h) {
    v <- ff(seq(xl[1], xl[2], length.out = max(2, nn)))
    m <- max(abs(v[is.finite(v)]), -Inf)
    if (!is.finite(m) || m == 0) {
      cli::cli_abort(
        "{.arg height} cannot be used with a function that is 0 (or not finite) everywhere on its domain.",
        call = call
      )
    }
    h / m
  })
}

# Checks a list of functions on their domains, and wraps functions that do
# not take a vector with Vectorize()
fn_check <- function(f, xlim, call = rlang::caller_env()) {
  wrapped <- integer(0)
  for (i in seq_along(f)) {
    if (!is.function(f[[i]])) {
      cli::cli_abort(
        "{.arg f} must be a function or a list of functions, not {.obj_type_friendly {f[[i]]}}.",
        call = call
      )
    }
    u <- seq(xlim[[i]][1], xlim[[i]][2], length.out = 3)
    # a function that fails on a vector, or returns one value for it (e.g.,
    # one with `if (x > 0)`), may still work one value at a time
    v <- tryCatch(suppressWarnings(f[[i]](u)), error = function(e) NULL)
    if (length(v) != length(u)) {
      f[[i]] <- Vectorize(f[[i]])
      v <- try_fn(f[[i]], u, i, call)
      wrapped <- c(wrapped, i)
    }
    if (!is.numeric(v) || length(v) != length(u)) {
      cli::cli_abort(
        c(
          "{.arg f} must return one number for each value of x.",
          x = "Function {i} returned {.obj_type_friendly {v}}."
        ),
        call = call
      )
    }
  }
  if (length(wrapped) > 0) {
    cli::cli_inform(
      c(
        "{cli::qty(wrapped)}Function{?s} {wrapped} in {.arg f} {?does/do} not take a vector of x values, so {?it was/they were} wrapped with {.fn Vectorize}.",
        i = "A vectorized function is faster."
      ),
      class = "ggdiagram_vectorized"
    )
  }
  f
}

try_fn <- function(f, u, i, call) {
  tryCatch(
    suppressWarnings(f(u)),
    error = function(e) {
      cli::cli_abort(
        "Function {i} in {.arg f} failed on its domain.",
        parent = e,
        call = call
      )
    }
  )
}

# Turns `xlim` into a list of domains, each two different finite numbers
fn_xlim <- function(xlim, call = rlang::caller_env()) {
  if (is.numeric(xlim)) {
    xlim <- list(xlim)
  }
  ok <- is.list(xlim) &&
    length(xlim) > 0 &&
    all(purrr::map_lgl(xlim, \(l) {
      is.numeric(l) && length(l) == 2 && all(is.finite(l)) && l[1] != l[2]
    }))
  if (!ok) {
    cli::cli_abort(
      c(
        "{.arg xlim} must be two different finite numbers, or a list of them.",
        i = "For example, {.code xlim = c(-4, 4)}."
      ),
      call = call
    )
  }
  xlim
}

fn_props <- list(
  # primary ----
  primary = list(
    f = S7::new_property(
      class = S7::class_list,
      setter = function(self, value) {
        if (is.function(value)) {
          value <- list(value)
        }
        self@f <- value
        self
      }
    ),
    xlim = S7::new_property(
      class = S7::class_list,
      setter = function(self, value) {
        if (is.numeric(value)) {
          value <- list(value)
        }
        self@xlim <- value
        self
      }
    ),
    origin = S7::new_property(class = ob_point),
    x_scale = S7::new_property(class = S7::class_numeric),
    y_scale = S7::new_property(class = S7::class_numeric),
    angle = S7::new_property(ob_angle_or_numeric)
  ),
  extra = list(
    label = label_or_character_or_angle,
    label_sloped = pr_label_sloped
  ),
  styles = ob_style@properties[fn_styles],
  # derived ----
  derived = list(
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- self@polygon |>
        dplyr::summarise(
          xmin = min(x),
          xmax = max(x),
          ymin = min(y),
          ymax = max(y)
        )
      ob_rectangle(
        fill = NA,
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    length = S7::new_property(getter = function(self) {
      length(self@f)
    }),
    path = S7::new_property(getter = function(self) {
      fn_path(self)
    }),
    polygon = S7::new_property(getter = function(self) {
      get_tibble(self) |>
        dplyr::select(group, x, y)
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(fn_styles, prop, object = self) |>
          `names<-`(fn_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% fn_styles]
        rlang::inject(S7::set_props(self, !!!s_list))
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        f = self@f,
        xlim = self@xlim,
        x = self@origin@x,
        y = self@origin@y,
        x_scale = self@x_scale,
        y_scale = self@y_scale,
        angle = c(self@angle) * 360,
        alpha = self@alpha,
        arrow_head = self@arrow_head,
        arrow_fins = self@arrow_fins,
        arrowhead_length = self@arrowhead_length,
        distort = self@distort,
        force_arrow = self@force_arrow,
        gradient = self@gradient,
        length_head = self@length_head,
        length_fins = self@length_fins,
        color = self@color,
        fill = self@fill,
        lineend = self@lineend,
        linejoin = self@linejoin,
        linewidth = self@linewidth,
        linewidth_fins = self@linewidth_fins,
        linewidth_head = self@linewidth_head,
        linetype = self@linetype,
        mark = self@mark,
        resect = self@resect,
        resect_fins = self@resect_fins,
        resect_head = self@resect_head,
        stroke_color = self@stroke_color,
        stroke_width = self@stroke_width,
        n = self@n,
        id = self@id
      )
      shape_tibble(d)
    })
  ),
  # functions ----
  funs = list(
    area = S7::new_property(S7::class_function, getter = function(self) {
      \(from = NULL, to = NULL, baseline = 0, ...) {
        fn_area(self, from, to, baseline, ...)
      }
    }),
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    midpoint = S7::new_property(S7::class_function, getter = function(self) {
      \(position = 0.5, ...) midpoint(self, position = position, ...)
    }),
    normal_at = S7::new_property(S7::class_function, getter = function(self) {
      \(x = 0, distance = 1, ...) {
        a <- fn_at(self, x)
        # to the left of the direction of increasing x
        ob_point(
          a$x - distance * a$dy,
          a$y + distance * a$dx,
          ...
        )
      }
    }),
    point_at = S7::new_property(S7::class_function, getter = function(self) {
      \(x = 0, ...) {
        a <- fn_at(self, x)
        ob_point(a$x, a$y, ...)
      }
    }),
    point_at_x = S7::new_property(S7::class_function, getter = function(self) {
      \(x = 0) {
        fn_point_at(self, x, axis = "x")
      }
    }),
    point_at_y = S7::new_property(S7::class_function, getter = function(self) {
      \(y = 0) {
        fn_point_at(self, y, axis = "y")
      }
    }),
    tangent_at = S7::new_property(S7::class_function, getter = function(self) {
      \(x = 0, ...) {
        a <- fn_at(self, x)
        # the line through the point in the curve's direction
        ob_line(
          a = a$dy,
          b = -a$dx,
          c = a$dx * a$y - a$dy * a$x,
          ...
        )
      }
    })
  ),
  # info ----
  info = list(
    aesthetics = path_props$info$aesthetics
  )
)

# ob_function ----

#' The ob_function class
#'
#' A curve traced from a function, \eqn{y = f(x)}, over a domain, such as a
#' normal density. Unlike [ggplot2::stat_function()], the curve is an object
#' that can be moved, stretched, and turned without changing the plot's
#' scales: `origin` says where the point \eqn{(0, 0)} of the function goes in
#' the plot, `x_scale` and `y_scale` stretch the curve, and `angle` turns it
#' about `origin`.
#'
#' The curve is drawn as an [`ob_path`] (see the `path` property), so it takes
#' the same styles, arrowheads, and labels. Where the function is not finite
#' (e.g., \eqn{1/x} at 0), the curve is drawn in pieces.
#'
#' [nudge()], [rotate()], and [rescale()] move, turn, and stretch the curve
#' (through `origin`, `angle`, and the scales). [midpoint()] measures along
#' its length. [intersection()] solves where it crosses lines, segments,
#' circles, ellipses, rectangles, and polygons, along the function rather
#' than between drawn points. [connect()] joins it at its point nearest to
#' the other object (that object's center, if it has one).
#' @param f a function of one argument, `x`, or a list of functions (one curve
#'   each). A function that does not take a vector of `x` values is wrapped
#'   with [Vectorize()], with a message.
#' @param xlim the domain of `f`: two numbers (the first and last values of
#'   `x`), or a list of them (one for each curve)
#' @param origin the point in the plot ([`ob_point`]) where the function's
#'   point \eqn{(0, 0)} goes
#' @param x_scale,y_scale numbers that stretch the curve along the function's
#'   x and y directions. The point \eqn{(x, f(x))} is drawn at \eqn{(x \cdot
#'   x\_scale, f(x) \cdot y\_scale)} from `origin`, before it is turned by
#'   `angle`.
#' @param height the distance from the curve's axis to its farthest point
#'   (the largest \eqn{|f(x)|} over `xlim`), in plot units, in place of
#'   `y_scale`, which it sets. For example, `height = 4` draws a density 4
#'   units high, whatever its standard deviation. Give `height` or
#'   `y_scale`, not both.
#' @param angle the angle by which the curve is turned about `origin`, in
#'   degrees, or an [`ob_angle`]
#' @param label A character, angle, or [`ob_label`] object, set along the
#'   curve at its `position`
#' @param label_sloped A logical value indicating whether the label should
#'   be sloped. Defaults to `TRUE`
#' @param n Number of points used to draw each curve (default 101)
#' @param fill Stored with the curve but not drawn.
#' @param style a style list
#' @param x overrides the x-coordinate of `origin`
#' @param y overrides the y-coordinate of `origin`
#' @inherit ob_style params
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @prop aesthetics A list of information about the curve's aesthetic
#'   properties
#' @prop area A function that makes an [`ob_polygon`] of the region between
#'   each curve and its baseline, from the function's `x = from` to
#'   `x = to` (each curve's `xlim` by default), for shading under a curve
#'   (e.g., the tail of a density). `baseline` (default 0) is a value of the
#'   function's y, so the region turns and stretches with the curve. With one
#'   curve, `from`, `to`, and `baseline` take any number of values (one
#'   region each); with several, one value or one for each curve. Points
#'   where the function is not finite are left out. The region has no outline
#'   and a `"gray80"` fill unless styles are given in `...` (passed to
#'   [ob_polygon()]). Add it to the plot before the curve, so the curve is
#'   drawn on top.
#' @prop bounding_box A rectangle that contains all the curves
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to `ggarrow::geom_arrow`.
#' @prop length The number of curves in the object
#' @prop midpoint A function that finds the point at `position` (default
#'   0.5), a fraction of each curve's drawn length, as [midpoint()] does.
#'   Additional arguments are passed to [ob_point()].
#' @prop normal_at A function that finds the point `distance` (default 1)
#'   from each curve, perpendicular to it, at the function's `x`, to the left
#'   of the direction in which `x` increases (above the curve when it is not
#'   turned). Additional arguments are passed to [ob_point()].
#' @prop point_at A function that finds the point of each curve at the
#'   function's `x` (not the plot's): the point \eqn{(x, f(x))}, mapped to
#'   the plot. `x` need not be in `xlim`. With one curve, it takes any number
#'   of values; with several, one value or one for each curve. Additional
#'   arguments are passed to [ob_point()].
#' @prop point_at_x A function that finds the points where the drawn curves
#'   (within `xlim`) cross the vertical line at the plot's `x`. It returns
#'   one `ob_point` with every crossing (curve by curve, then for each value
#'   of `x`, in order along the curve), as [intersection()] does. The
#'   `ob_point` is empty when no curve crosses.
#' @prop point_at_y A function that finds the points where the drawn curves
#'   (within `xlim`) cross the horizontal line at the plot's `y`, returned
#'   as by `point_at_x`.
#' @prop path The curves as an [`ob_path`], one path for each unbroken piece
#' @prop polygon A [`tibble::tibble`] of the points used to draw the curves,
#'   with a `group` column for each curve
#' @prop tangent_at A function that finds the tangent line ([`ob_line`]) of
#'   each curve at the function's `x`. Additional arguments are passed to
#'   [ob_line()].
#' @prop tibble Gets a [`tibble::tibble`] containing the functions, domains,
#'   origins, scales, angles, and styles of each curve
#' @examples
#' # A normal density with mean 50 and sd 10, shrunk to 8 units wide and
#' # 3 units high, with lines from the mean and one sd above it up to the curve
#' mu <- 50
#' sigma <- 10
#' nd <- ob_function(
#'   \(x) dnorm(x, mean = mu, sd = sigma),
#'   xlim = mu + c(-4, 4) * sigma,
#'   x_scale = 0.1,
#'   height = 3,
#'   linewidth = 1,
#'   color = "dodgerblue"
#' )
#' top <- nd@point_at(c(mu, mu + sigma))
#' ggdiagram(font_size = 14) +
#'   # shade the upper tail, from one sd above the mean
#'   nd@area(from = mu + sigma, fill = "dodgerblue", alpha = 0.3) +
#'   nd +
#'   ob_segment(ob_point(top@x, 0), top, linetype = "dashed") +
#'   ob_label(c("Mean", "Mean + 1 SD"), ob_point(top@x, 0), vjust = 1)
#'
#' # The same function, turned and moved, and a sine curve. (`label` writes
#' # text along each curve.)
#' ggdiagram(font_size = 14) +
#'   ob_function(
#'     list(dnorm, sin),
#'     xlim = list(c(-3, 3), c(0, 2 * pi)),
#'     origin = ob_point(c(0, 4), c(0, 0)),
#'     y_scale = c(3, 1),
#'     angle = c(90, 0),
#'     color = c("dodgerblue", "firebrick")
#'   )
#' @export
#' @returns ob_function object
#' @template properties
ob_function <- S7::new_class(
  name = "ob_function",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!fn_props$primary,
    !!!fn_props$extra,
    !!!fn_props$styles,
    !!!fn_props$derived,
    !!!fn_props$funs,
    !!!fn_props$info
  ),
  constructor = function(
    f = S7::class_missing,
    xlim = c(-1, 1),
    origin = ob_point(0, 0),
    x_scale = 1,
    y_scale = 1,
    height = numeric(0),
    angle = 0,
    label = character(0),
    label_sloped = TRUE,
    n = 101,
    alpha = numeric(0),
    arrow_head = S7::class_missing,
    arrow_fins = S7::class_missing,
    arrowhead_length = diagram_option("arrowhead_length"),
    distort = character(0),
    force_arrow = logical(0),
    gradient = list(),
    length_head = numeric(0),
    length_fins = numeric(0),
    color = character(0),
    fill = character(0),
    lineend = numeric(0),
    linejoin = numeric(0),
    linewidth = numeric(0),
    linewidth_fins = numeric(0),
    linewidth_head = numeric(0),
    linetype = numeric(0),
    mark = list(),
    resect = numeric(0),
    resect_fins = numeric(0),
    resect_head = numeric(0),
    stroke_color = character(0),
    stroke_width = numeric(0),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, fn_styles)
    id <- as.character(id)

    if (is.function(f)) {
      f <- list(f)
    }
    if (!is.list(f) || length(f) == 0) {
      cli::cli_abort(
        "{.arg f} must be a function or a list of functions, not {.obj_type_friendly {f}}."
      )
    }
    xlim <- fn_xlim(xlim)
    if (length(height) > 0) {
      if (!missing(y_scale)) {
        cli::cli_abort(
          "Give {.arg height} or {.arg y_scale}, not both."
        )
      }
      if (!is.numeric(height) || !all(is.finite(height)) || any(height == 0)) {
        cli::cli_abort(
          "{.arg height} must be one or more finite numbers other than 0, not {.obj_type_friendly {height}}."
        )
      }
    }
    if ((length(x) > 0) || (length(y) > 0)) {
      origin <- ob_point(
        if (length(x) > 0) x else 0,
        if (length(y) > 0) y else 0
      )
    }
    if (!S7::S7_inherits(origin, ob_point) || origin@length == 0) {
      cli::cli_abort(
        "{.arg origin} must be an {.cls ob_point} object with one or more points."
      )
    }
    for (nm in c("x_scale", "y_scale")) {
      v <- get(nm)
      if (!is.numeric(v) || length(v) == 0 || !all(is.finite(v))) {
        cli::cli_abort(
          "{.arg {nm}} must be one or more finite numbers, not {.obj_type_friendly {v}}."
        )
      }
    }
    if (!S7::S7_inherits(angle, ob_angle)) {
      angle <- degree(angle)
    }

    # The origin's style, then `style`, then supplied arguments, then `...`
    # (ARG-2a)
    fn_style <- origin@style +
      style +
      ob_style(
        alpha = alpha,
        arrow_head = arrow_head,
        arrow_fins = arrow_fins,
        arrowhead_length = arrowhead_length,
        distort = distort,
        force_arrow = force_arrow,
        gradient = gradient,
        length_head = length_head,
        length_fins = length_fins,
        color = color,
        fill = fill,
        lineend = lineend,
        linejoin = linejoin,
        linewidth = linewidth,
        linewidth_fins = linewidth_fins,
        linewidth_head = linewidth_head,
        linetype = linetype,
        mark = mark,
        resect = resect,
        resect_fins = resect_fins,
        resect_head = resect_head,
        stroke_color = stroke_color,
        stroke_width = stroke_width,
        n = n,
        id = id
      ) +
      ob_style(...)

    d <- get_non_empty_tibble(list(
      f = f,
      xlim = xlim,
      x = origin@x,
      y = origin@y,
      x_scale = x_scale,
      y_scale = y_scale,
      height = height,
      angle = c(angle) * 360
    ))

    non_empty_list <- get_non_empty_props(fn_style)
    non_empty_list <- non_empty_list[
      names(non_empty_list) %in% c(fn_styles, "id")
    ]
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    own_color <- label_own_color(label)
    if (
      is.character(label) ||
        is.numeric(label) ||
        S7::S7_inherits(label, ob_angle)
    ) {
      if (length(label) > 0) {
        label <- ob_label(label)
        label@style <- fn_style + label@style
      }
    }
    if (length(label) == 0) {
      label <- character(0)
    }
    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      label <- fill_label_sloped(label, label_sloped)
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    label <- label_line_color(
      label,
      own_color,
      d[["color"]],
      d[["gradient"]],
      nrow(d)
    )

    d$f <- fn_check(d$f, d$xlim)
    if ("height" %in% names(d)) {
      n_d <- rep_len(d[["n"]] %||% n, nrow(d))
      d$y_scale <- fn_height_scale(d$f, d$xlim, n_d, d$height)
      d$height <- NULL
    }
    origin <- set_props(origin, x = d$x, y = d$y)

    S7::new_object(
      S7::S7_object(),
      f = d$f,
      xlim = d$xlim,
      origin = origin,
      x_scale = d$x_scale,
      y_scale = d$y_scale,
      angle = degree(d$angle),
      label = label,
      label_sloped = label_sloped,
      alpha = d[["alpha"]] %||% alpha,
      arrow_head = d[["arrow_head"]] %||% arrow_head,
      arrow_fins = d[["arrow_fins"]] %||% arrow_fins,
      arrowhead_length = d[["arrowhead_length"]] %||% arrowhead_length,
      distort = d[["distort"]] %||% distort,
      force_arrow = d[["force_arrow"]] %||% force_arrow,
      gradient = d[["gradient"]] %||% gradient,
      length_head = d[["length_head"]] %||% length_head,
      length_fins = d[["length_fins"]] %||% length_fins,
      color = d[["color"]] %||% color,
      fill = d[["fill"]] %||% fill,
      lineend = d[["lineend"]] %||% lineend,
      linejoin = d[["linejoin"]] %||% linejoin,
      linewidth = d[["linewidth"]] %||% linewidth,
      linewidth_fins = d[["linewidth_fins"]] %||% linewidth_fins,
      linewidth_head = d[["linewidth_head"]] %||% linewidth_head,
      linetype = d[["linetype"]] %||% linetype,
      mark = d[["mark"]] %||% mark,
      resect = d[["resect"]] %||% resect,
      resect_fins = d[["resect_fins"]] %||% resect_fins,
      resect_head = d[["resect_head"]] %||% resect_head,
      stroke_color = d[["stroke_color"]] %||% stroke_color,
      stroke_width = d[["stroke_width"]] %||% stroke_width,
      n = d[["n"]] %||% n,
      id = d[["id"]] %||% id
    )
  }
)

# The drawn points of each curve, one row per point, with `group` for the
# curve and `piece` for its unbroken runs
fn_get_points <- function(x) {
  d <- x@tibble
  k <- nrow(d)
  n <- rep_len(d[["n"]] %||% 101, k)
  purrr::map(seq_len(k), \(i) {
    p <- fn_points(
      d$f[[i]],
      d$xlim[[i]],
      d$x[i],
      d$y[i],
      d$x_scale[i],
      d$y_scale[i],
      d$angle[i] * pi / 180,
      n[i]
    )
    p$group <- rep(i, nrow(p))
    p
  }) |>
    dplyr::bind_rows()
}

# The curves as an ob_path, with one path for each unbroken piece. A label
# goes on the longest piece of its curve.
fn_path <- function(x) {
  pts <- fn_get_points(x)
  if (nrow(pts) == 0) {
    cli::cli_abort(
      "{.fn ob_function} has no finite values to draw.",
      call = NULL
    )
  }
  pieces <- unique(pts[c("group", "piece")])
  p <- purrr::map2(pieces$group, pieces$piece, \(g, pc) {
    pp <- pts[pts$group == g & pts$piece == pc, ]
    ob_point(pp$x, pp$y)
  })
  sizes <- purrr::map_int(p, \(pp) pp@length)
  d <- fast_slice(x@tibble, pieces$group)
  d <- d[setdiff(colnames(d), c("f", "xlim", "x", "y", "x_scale",
                                "y_scale", "angle", "n"))]
  d$p <- p
  o <- data2shape(d, ob_path)
  if (S7::S7_inherits(x@label, ob_label)) {
    longest <- purrr::map_lgl(seq_len(nrow(pieces)), \(j) {
      same <- pieces$group == pieces$group[j]
      j == which(same)[which.max(sizes[same])]
    })
    l <- slice_label(x, pieces$group)
    if (!all(longest)) {
      l@label[!longest] <- NA_character_
    }
    o@label <- l
  }
  o@label_sloped <- rep_len(pick_label_sloped(x), x@length)[pieces$group]
  o
}

S7::method(str, ob_function) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c("xlim", "origin", "x_scale", "y_scale", "angle")
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev, additional = FALSE)
}

S7::method(get_tibble, ob_function) <- function(x) {
  pts <- fn_get_points(x)
  d <- x@tibble
  d <- d[setdiff(colnames(d), c("f", "xlim", "x", "y", "x_scale",
                                "y_scale", "angle", "n"))]
  d$group <- seq_len(nrow(d))
  dplyr::left_join(
    pts[c("x", "y", "group")],
    d,
    by = "group"
  )
}

S7::method(get_tibble_defaults, ob_function) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_arrow(),
    required_aes = c("x", "y", "group")
  )
}

S7::method(as.geom, ob_function) <- function(x, ...) {
  as.geom(x@path, ...)
}

S7::method(`[`, ob_function) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  z <- data2shape(slice_styles(x@tibble, i), ob_function)
  z@label <- slice_label(x, i)
  z@label_sloped <- pick_label_sloped(x, i)
  z
}

S7::method(midpoint, list(ob_function, S7::class_missing)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  fn_midpoint(x, position, ..., call = rlang::caller_env())
}

# nudge ----

S7::method(
  nudge,
  list(ob_function, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y, ...) {
  object@origin <- object@origin + ob_point(x, y)
  object
}

S7::method(
  nudge,
  list(ob_function, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  object@origin <- object@origin + ob_point(x, 0)
  object
}

S7::method(
  nudge,
  list(ob_function, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  object@origin <- object@origin + ob_point(0, y)
  object
}

S7::method(
  nudge,
  list(ob_function, S7::class_missing, S7::class_missing)
) <- function(object, x, y, ...) {
  object
}

S7::method(nudge, list(ob_function, ob_point, S7::class_missing)) <- function(
  object,
  x,
  y,
  ...
) {
  object@origin <- object@origin + x
  object
}
