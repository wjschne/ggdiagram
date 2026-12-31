# Intersection angle----
#' Compute the angle of the intersection of two objects
#'
#' @param x an object (e.g., [ob_point], [ob_segment], [ob_line])
#' @param y an object (e.g., [ob_point], [ob_segment], [ob_line])
#' @export
#' @returns [ob_angle] object
#' @examples
#' l1 <- ob_line(slope = 1, intercept = 0)
#' l2 <- ob_line(slope = -1, intercept = 2)
#' intersection_angle(l1, l2)
intersection_angle <- S7::new_generic(
  "intersection_angle",
  c("x", 'y'),
  function(x, y) S7::S7_dispatch()
)
S7::method(intersection_angle, list(ob_line, ob_line)) <- function(x, y) {
  y@angle - x@angle
}
S7::method(intersection_angle, list(ob_segment, ob_segment)) <- function(x, y) {
  if (length(intersection(x, y)) > 0) {
    y@line@angle - x@line@angle
  } else {
    NA_real_
  }
}
S7::method(intersection_angle, list(ob_line, ob_segment)) <- function(x, y) {
  if (length(intersection(x, y)) > 0) {
    y@line@angle - x@angle
  } else {
    NA_real_
  }
}
S7::method(intersection_angle, list(ob_segment, ob_line)) <- function(x, y) {
  if (length(intersection(x, y)) > 0) {
    y@angle - x@line@angle
  } else {
    NA_real_
  }
}

# intersection helpers ----

ob_arc_or_bezier <- S7::new_union(ob_arc, ob_bezier)
segmented <- S7::new_union(
  ob_path, ob_ngon, ob_polygon, ob_star, ob_trapezoid, ob_block_arrow
)

#' @keywords internal
arc_overlap <- function(x, y) {
  tibble::tibble(
    x1 = x@center@x,
    x2 = y@center@x,
    y1 = x@center@y,
    y2 = y@center@y,
    start_1 = x@start@degree,
    end_1 = x@end@degree,
    start_2 = y@start@degree,
    end_2 = y@end@degree
  ) |>
    dplyr::mutate(
      min_1 = min(.data$start_1, .data$end_1),
      max_1 = max(.data$start_1, .data$end_1),
      min_2 = min(.data$start_2, .data$end_2),
      max_2 = max(.data$start_2, .data$end_2),
      max_start = max(.data$min_1, .data$min_2),
      min_end = min(.data$max_1, .data$max_2)
    ) |>
    dplyr::filter(
      .data$max_start <= .data$min_end,
      .data$x1 == .data$x2,
      .data$y1 == .data$y2
    ) |>
    dplyr::select(x = "x1", y = "y2", start = "max_start", end = "min_end") |>
    data2shape(ob_arc)
}

#' @keywords internal
intersection1arc1point <- function(x, y, ...) {
  xy <- intersection(x@circle, y)

  if (length(xy) > 0) {
    xy[turns_between(c(x@angle_at(xy)) %% 1, c(x@start), c(x@end))]
  } else {
    ob_point(numeric(0), numeric(0))
  }
}

#' Whether an angle is between two others
#' @param th the angle, from 0 to 1 turns
#' @param st,en where an arc starts and ends, in turns
#' @keywords internal
#' @noRd
turns_between <- function(th, st, en) {
  ((st <= th & th <= en) | (en <= th & th <= st)) |
    ((st <= th + 1 & th + 1 <= en) | (en <= th + 1 & th + 1 <= st)) |
    ((st <= th - 1 & th - 1 <= en) | (en <= th - 1 & th - 1 <= st))
}

#' Where one arc crosses one circle, found without making points and circles
#'
#' The same as `intersection()`, with the same steps in the same order, for
#' connectors, which ask often.
#' @param x an `ob_arc`
#' @param y an `ob_circle`
#' @returns an `ob_point`, or `NULL` unless they cross at just one point
#' @keywords internal
#' @noRd
cross1arc1circle <- function(x, y) {
  c0 <- x@center
  c1 <- y@center
  dx <- c1@x - c0@x
  dy <- c1@y - c0@y
  r0 <- x@radius
  r1 <- y@radius
  dd <- sqrt(dx^2 + dy^2)
  a <- (r0^2 - r1^2 + dd^2) / (2 * dd)
  # touching, apart, or one inside the other
  if (!isTRUE(dd > 0) || !isTRUE(r0^2 - a^2 > 0)) {
    return(NULL)
  }
  h <- sqrt(r0^2 - a^2)
  px <- c0@x + (a / dd) * dx + c(-1, 1) * dy * (h / dd)
  py <- c0@y + (a / dd) * dy + c(1, -1) * dx * (h / dd)
  vx <- px - c0@x
  vy <- py - c0@y
  tol <- sqrt(.Machine$double.eps) * max(1, r0)
  th <- c(radian(atan2(vy, vx))) %% 1
  on_arc <- abs(sqrt(vx^2 + vy^2) - r0) < tol & turns_between(th, c(x@start), c(x@end))
  if (sum(on_arc) != 1) {
    return(NULL)
  }
  ob_point(px[on_arc], py[on_arc])
}

#' @keywords internal
intersect1line1circle <- function(x, y, ...) {
  # https://cp-algorithms.com/geometry/circle-line-intersection.html
  c0 <- ob_circle(center = ob_point(0, 0), radius = y@radius)
  A <- x@a
  B <- x@b
  C <- x@c + A * y@center@x + B * y@center@y
  d0 <- abs(C) / sqrt(A^2 + B^2)
  A2B2 <- (A * A + B * B)
  x0 <- -A * C / A2B2
  y0 <- -B * C / A2B2
  if (C * C > y@radius * y@radius * A2B2 + .Machine$double.eps) {
    p <- ob_point(double(0), double(0))
  } else if (
    abs(C * C - y@radius * y@radius * A2B2) < 3 * .Machine$double.eps
  ) {
    p <- y@center + ob_point(x0, y0, ...)
  } else {
    d <- y@radius * y@radius - C * C / A2B2
    m <- sqrt(d / A2B2)
    ax <- x0 + B * m
    bx <- x0 - B * m
    ay <- y0 - A * m
    by <- y0 + A * m
    p <- y@center + ob_point(c(ax, bx), c(ay, by), ...)
  }
  p
}

#' @keywords internal
intersect1line1ellipse <- function(x, y, ...) {
  rx <- rotate(x, theta = y@angle, origin = y@center)

  A <- rx@a
  B <- rx@b
  C <- rx@c + A * y@center@x + B * y@center@y
  a <- y@a
  b <- y@b
  m1 <- y@m1
  m2 <- y@m2

  # Normalize direction vector perpendicular to line
  norm_factor <- sqrt(A^2 + B^2)
  dx <- -B / norm_factor
  dy <- A / norm_factor

  # Find a particular point on the line
  x0 <- double(x@length)
  y0 <- double(x@length)
  x0[B == 0 & A != 0] <- -C[B == 0 & A != 0] / A[B == 0 & A != 0]
  y0[B != 0] <- -C[B != 0] / B[B != 0]

  # Parametric form of line: (x(t), y(t)) = (x0 + dx * t, y0 + dy * t)
  superellipse_eq <- function(t) {
    xt <- x0 + dx * t
    yt <- y0 + dy * t
    (abs(xt / a)^m1 + abs(yt / b)^m2) - 1
  }

  # Root finding over a large enough range
  t_vals <- seq(-10 * max(a, b), 10 * max(a, b), length.out = 2000)
  sign_change <- which(diff(sign(superellipse_eq(t_vals))) != 0)

  roots <- vapply(
    sign_change,
    function(i) {
      tryCatch(
        {
          stats::uniroot(
            superellipse_eq,
            lower = t_vals[i],
            upper = t_vals[i + 1]
          )$root
        },
        error = function(e) NA_real_
      )
    },
    numeric(1)
  )

  roots <- roots[!is.na(roots)]

  if (length(roots) > 0) {
    p <- ob_point(x0 + dx * roots, y0 + dy * roots, ...)
    theta <- y@angle
    rotate(p, theta = y@angle) + y@center
  } else {
    ob_point(numeric(0), numeric(0))
  }
}

#' @keywords internal
intersection1point1bezier <- function(
  x,
  b,
  samples = 1001
) {
  p <- as.numeric(x@xy)
  cp <- b@p[[1]]@xy

  bb <- b@p[[1]]@bounding_box

  tolerance <- max(bb@width, bb@height) / 10000

  evaluate_bezier <- function(t) {
    cps <- cp
    degree <- nrow(cps) - 1

    for (r in seq_len(degree)) {
      cps <- (1 - t) *
        cps[-nrow(cps), , drop = FALSE] +
        t * cps[-1, , drop = FALSE]
    }

    as.numeric(cps)
  }

  distances <- vapply(
    seq(0, 1, length.out = samples),
    function(t) sqrt(sum((evaluate_bezier(t) - p)^2)),
    numeric(1)
  )

  min_distance <- min(distances)

  if (min_distance <= tolerance) {
    x
  } else {
    ob_point(double(0), double(0))
  }
}

#' @keywords internal
find_theta_on_object <- function(x, y, theta1, theta2, i1, i2, iteration = 1) {
  if (i1 == 0) {
    return(theta1)
  }
  if (iteration == 6) {
    return(theta1) # nocov
  }

  purrr::map2_df(unbind(x), unbind(y), \(xx, yy) {
    tibble::tibble(
      x = unbind(xx),
      y = unbind(yy),
      th1 = seq(theta1, theta2, (theta2 - theta1) / 100)
    ) |>
      dplyr::mutate(
        th2 = dplyr::lead(.data$th1),
        i1 = inside(xx@point_at(.data$th1), yy),
        i2 = dplyr::lead(i1),
        iteration = iteration + 1
      ) |>
      dplyr::filter(!is.na(.data$th2)) |>
      dplyr::filter(i1 == 0 | i1 == -i2) |>
      dplyr::rename(theta1 = "th1", theta2 = "th2") |>
      dplyr::slice(1)
  }) |>
    purrr::pmap_dbl(find_theta_on_object)
}

# intersection----
#' intersection of 2 objects (e.g., lines)
#'
#' @param x object
#' @param y object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @export
#' @returns shape object
#' @examples
#' l1 <- ob_line(slope = 1, intercept = 0)
#' c1 <- ob_circle(radius = 2)
#' p <- intersection(l1, c1)
#' p
#' ggdiagram() + c1 + l1 + p
intersection <- S7::new_generic("intersection", c("x", "y"), function(x, y, ...) {
  # an object with no shapes meets nothing
  if (is_empty_shape(x) || is_empty_shape(y)) {
    return(ob_point(double(0), double(0)))
  }
  S7::S7_dispatch()
})

## point by x ----

S7::method(intersection, list(ob_point, ob_point)) <- function(x, y, ...) {
  if (length(x) == 0 || length(y) == 0) {
    return(ob_point(double(0), double(0)))
  }
  map2_ob(x, y, \(xx, yy) {
    if (xx == yy) {
      xx
    } else {
      ob_point(double(0), double(0))
    }
  }) |>
    unique()
}

S7::method(intersection, list(ob_point, ob_line)) <- function(x, y, ...) {
  is_on_line <- tibble::tibble(
    ya = y@a,
    xx = x@x,
    yb = y@b,
    xy = x@y,
    yc = y@c,
    is_on = abs(ya * xx + yb * xy + yc) < .Machine$double.eps * 2
  ) |>
    dplyr::pull(is_on)

  if (!any(is_on_line)) {
    ob_point(double(0), double(0))
  } else {
    s <- rlang::list2(...)
    if (x@length == 1) {
      rlang::inject(set_props(x, !!!s))
    } else {
      rlang::inject(set_props(x[is_on_line], !!!s))
    }
  }
}

S7::method(intersection, list(ob_point, ob_segment)) <- function(x, y, ...) {
  # no points (e.g., where a segment's line misses a circle) are on no
  # segment
  if (x@length == 0 || all(is.na(x@x))) {
    return(ob_point(double(0), double(0)))
  }
  tol <- 1e-9
  p <- map2_ob(x, y, \(xx, yy) {
    cross_product <- (xx@x - yy@p1@x) *
      (yy@p2@y - yy@p1@y) -
      (xx@y - yy@p1@y) * (yy@p2@x - yy@p1@x)
    if (abs(cross_product) > tol) {
      pp <- ob_point(double(0), double(0))
    } else {
      within_x <- xx@x >= min(yy@p1@x, yy@p2@x) - tol &&
        xx@x <= max(yy@p1@x, yy@p2@x) + tol
      within_y <- xx@y >= min(yy@p1@y, yy@p2@y) - tol &&
        xx@y <= max(yy@p1@y, yy@p2@y) + tol

      if (within_x && within_y) {
        pp <- xx
      } else {
        pp <- ob_point(double(0), double(0))
      }
    }
    pp
  })
  s <- rlang::list2(...)
  rlang::inject(set_props(p, !!!s))
}

S7::method(intersection, list(ob_point, ob_circle)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_point, ob_arc)) <- function(x, y, ...) {
  intersection(y, x, ...)
}


S7::method(intersection, list(ob_point, ob_ellipse)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_point, ob_rectangle)) <- function(x, y, ...) {
  unique(c(
    intersection(x, y@side@east, ...),
    intersection(x, y@side@west, ...),
    intersection(x, y@side@north, ...),
    intersection(x, y@side@south, ...)
  )) |>
    bind()
}


S7::method(intersection, list(ob_point, ob_bezier)) <- function(x, y, ...) {
  p <- map2_ob(x, y, \(xx, yy) {
    intersection1point1bezier(xx, yy)
  })

  s <- rlang::list2(...)
  rlang::inject(set_props(p, !!!s))
}

S7::method(intersection, list(ob_point, segmented)) <- function(x, y, ...) {
  p <- map2_ob(x, y, \(xx, yy) {
    map_ob(yy@segment, \(s) {
      intersection(xx, s)
    })
  }) |>
    unique()

  s <- rlang::list2(...)
  rlang::inject(set_props(p, !!!s))
}

## line by x ----

S7::method(intersection, list(ob_line, ob_point)) <- function(x, y, ...) {
  intersection(y, x, ...)
}


S7::method(intersection, list(ob_line, ob_line)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    c_p <- xx@a * yy@b - yy@a * xx@b
    if (c_p == 0) {
      p <- ob_point(double(0), double(0), ...)
    } else {
      a_p <- (xx@b * yy@c - yy@b * xx@c)
      b_p <- (xx@c * yy@a - yy@c * xx@a)

      p <- ob_point(a_p / c_p, b_p / c_p, ...)
    }
    p
  })
}

S7::method(intersection, list(ob_line, ob_segment)) <- function(x, y, ...) {
  ll <- intersection(x, y@line, ...)
  if (length(ll) > 0) {
    intersection(ll, y, ...)
  } else {
    ll
  }
}

S7::method(intersection, list(ob_line, ob_circle)) <- function(x, y, ...) {
  purrr::map2(unbind(x), unbind(y), \(xx, yy) {
    intersect1line1circle(xx, yy, ...)
  }) |>
    bind()
}

S7::method(intersection, list(ob_line, ob_arc)) <- function(x, y, ...) {
  intersection(intersection(x, y@circle), y, ...)
}

S7::method(intersection, list(ob_line, ob_ellipse)) <- function(x, y, ...) {
  purrr::map2(unbind(x), unbind(y), \(xx, yy) {
    intersect1line1ellipse(xx, yy, ...)
  }) |>
    bind()
}

S7::method(intersection, list(ob_line, ob_rectangle)) <- function(x, y, ...) {
  unique(c(
    intersection(x, ob_segment(p1 = y@northeast, p2 = y@northwest), ...),
    intersection(x, ob_segment(p1 = y@northwest, p2 = y@southwest), ...),
    intersection(x, ob_segment(p1 = y@southwest, p2 = y@southeast), ...),
    intersection(x, ob_segment(p1 = y@southeast, p2 = y@northeast), ...)
  )) |>
    bind()
}

S7::method(intersection, list(ob_line, segmented)) <- function(
  x,
  y,
  ...
) {
  intersection(y, x, ...)
}

## segment by x ----

S7::method(intersection, list(ob_segment, ob_point)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_segment, ob_line)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_segment, ob_segment)) <- function(x, y, ...) {
  # i_line <- intersection(x@line, y@line, ...)
  tol <- 1e-09
  # https://stackoverflow.com/a/1968345/4513316

  d <- tibble::tibble(
    p0_x = x@p1@x,
    p0_y = x@p1@y,
    p1_x = x@p2@x,
    p1_y = x@p2@y,
    p2_x = y@p1@x,
    p2_y = y@p1@y,
    p3_x = y@p2@x,
    p3_y = y@p2@y,
    s1_x = p1_x - p0_x,
    s1_y = p1_y - p0_y,
    s2_x = p3_x - p2_x,
    s2_y = p3_y - p2_y,
    s12_x = p0_x - p2_x,
    s12_y = p0_y - p2_y,
    xa = y@line@a,
    xb = y@line@b,
    xc = y@line@c,
    ya = y@line@a,
    yb = y@line@b,
    yc = y@line@c,
    denom = -s2_x * s1_y + s1_x * s2_y
  )

  d1 <- d |>
    dplyr::filter(abs(denom) > tol) |>
    dplyr::mutate(
      s = (-s1_y * s12_x + s1_x * s12_y) / denom,
      u = (s2_x * s12_y - s2_y * s12_x) / denom
    ) |>
    dplyr::filter(
      s >= -tol & s <= 1 + tol & u >= -tol & u <= 1 + tol
    ) |>
    unique()

  if (nrow(d1) > 0) {
    p <- d1 |>
      dplyr::mutate(i_x = p0_x + (u * s1_x), i_y = p0_y + (u * s1_y)) |>
      dplyr::select(x = i_x, y = i_y) |>
      ob_point(style = x@style + y@style + ob_style(...))
  } else {
    p <- ob_point(double(0), double(0))
  }

  d_collinear <- d |>
    dplyr::filter(abs(denom) < tol) |>
    dplyr::mutate(collinear = s12_x * s1_y - s12_y * s1_x) |>
    dplyr::filter(abs(collinear) < tol) |>
    dplyr::mutate(r2 = s1_x^2 + s1_y^2)

  # What if x is a degenerate segment where p1 == p2? It meets y only if it
  # is on y's line, between y's ends.

  d_degenerate <- dplyr::filter(d_collinear, r2 < tol) |>
    dplyr::filter(
      abs(s2_x * s12_y - s2_y * s12_x) < tol,
      p0_x >= pmin(p2_x, p3_x) - tol,
      p0_x <= pmax(p2_x, p3_x) + tol,
      p0_y >= pmin(p2_y, p3_y) - tol,
      p0_y <= pmax(p2_y, p3_y) + tol
    )

  if (nrow(d_degenerate) > 0) {
    p_degenerate <- d_degenerate |>
      dplyr::select(x = p0_x, y = p0_y) |>
      ob_point()
    p <- bind(c(p, p_degenerate))
  }

  # What if on same line and overlap?

  d_overlap <- dplyr::filter(d_collinear, r2 >= tol)

  if (nrow(d_overlap) > 0) {
    d_overlap <- d_overlap |>
      dplyr::mutate(
        s20_x = p2_x - p0_x,
        s20_y = p2_y - p0_y,
        s30_x = p3_x - p0_x,
        s30_y = p3_y - p0_y,
        t0 = (s20_x * s1_x + s20_y * s1_y) / r2,
        t1 = (s30_x * s1_x + s30_y * s1_y) / r2,
        t_start = pmax(0, pmin(t0, t1)),
        t_end = pmin(1, pmax(t0, t1)),
        p_start_x = p0_x + t_start * s1_x,
        p_start_y = p0_y + t_start * s1_y,
        p_end_x = p0_x + t_end * s1_x,
        p_end_y = p0_y + t_end * s1_y,
      ) |>
      dplyr::filter(t_start <= t_end + tol)

    # What if overlap is only a single point?
    d_ends <- dplyr::filter(d_overlap, t_start == t_end)

    if (nrow(d_ends) > 0) {
      p_ends <- d_ends |>
        dplyr::select(x = p_end_x, y = p_end_y) |>
        ob_point()
      p <- bind(c(p, p_ends))
    }

    d_overlap <- dplyr::filter(d_overlap, t_start < t_end)
    if (nrow(d_overlap) > 0) {
      s <- d_overlap |>
        dplyr::select(
          x = p_start_x,
          y = p_start_y,
          xend = p_end_x,
          yend = p_end_y
        ) |>
        data2shape(ob_segment)
      if (p@length == 0) {
        p <- s
      } else {
        p <- bind(c(p, s))
      }
    }
  }
  p
}

S7::method(intersection, list(ob_segment, ob_circle)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    p <- intersection(xx@line, yy, ...)
    map_ob(p, \(pp) {
      intersection(pp, xx)
    })
  }) |>
    unique()
}

S7::method(intersection, list(ob_segment, ob_arc)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    p <- intersection(xx@line, yy, ...)
    map_ob(p, \(pp) {
      intersection(pp, xx)
    })
  }) |>
    unique()
}

S7::method(intersection, list(ob_segment, ob_ellipse)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    p <- intersection(xx@line, yy, ...)
    map_ob(p, \(pp) {
      intersection(pp, xx)
    })
  }) |>
    unique()
}

S7::method(intersection, list(ob_segment, ob_rectangle)) <- function(
  x,
  y,
  ...
) {
  y@width <- ifelse(y@width == 0, 0.0001, y@width)
  y@height <- ifelse(y@height == 0, 0.0001, y@height)

  unique(c(
    intersection(x, ob_segment(p1 = y@northeast, p2 = y@northwest), ...),
    intersection(x, ob_segment(p1 = y@northwest, p2 = y@southwest), ...),
    intersection(x, ob_segment(p1 = y@southwest, p2 = y@southeast), ...),
    intersection(x, ob_segment(p1 = y@southeast, p2 = y@northeast), ...)
  )) |>
    bind()
}


S7::method(intersection, list(ob_segment, segmented)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

## circle by x ----

S7::method(intersection, list(ob_circle, ob_point)) <- function(x, y, ...) {
  # relative to the radius, so that rounding in points computed on large
  # circles does not put them off the circle
  tol <- sqrt(.Machine$double.eps) * pmax(1, x@radius)
  is_on <- abs(distance(x@center, y) - x@radius) < tol
  y[is_on]
}

S7::method(intersection, list(ob_circle, ob_line)) <- function(x, y, ...) {
  intersection(y, x, ...)
}


S7::method(intersection, list(ob_circle, ob_segment)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_circle, ob_circle)) <- function(x, y, ...) {
  dd <- distance(x@center, y@center)
  # https://paulbourke.net/geometry/circlesphere/
  i <- map2_ob(x, y, \(xx, yy) {
    P0 <- xx@center
    P1 <- yy@center
    xr <- xx@radius
    yr <- yy@radius
    dd <- distance(P0, P1)
    if (dd == 0) {
      if (xr == yr) {
        ii <- xx
      } else {
        ii <- ob_point(double(0), double(0))
      }
    } else {
      a <- (xr^2 - yr^2 + dd^2) / (2 * dd)
      if ((xr^2) - (a^2) < 0) {
        ii <- ob_point(double(0), double(0))
      } else {
        h <- sqrt(xr^2 - a^2)
        P10 <- P1 - P0
        P2 <- P0 + (a / dd) * P10
        P3 <- P2 +
          ob_point(c(-1, 1), c(1, -1)) * ob_point(P10@y, P10@x) * (h / dd)
        ii <- P3
      }
    }
    ii
  }) |>
    unique()
  s <- rlang::list2(...)

  if (S7::S7_inherits(i, ob_shape_list)) {
    purrr::map(i, \(ii) {
      rlang::inject(set_props(ii, !!!s))
    }) |>
      ob_shape_list()
  } else {
    rlang::inject(set_props(i, !!!s))
  }
}

S7::method(intersection, list(ob_circle, ob_arc)) <- function(x, y, ...) {
  intersection(y, x)
}

## arc by x ----

S7::method(intersection, list(ob_arc, ob_point)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    intersection1arc1point(xx, yy, ...)
  }) |>
    unique()
}

S7::method(intersection, list(ob_arc, ob_line)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    p <- intersection(xx@circle, yy)
    map_ob(p, \(pp) {
      intersection(xx, pp, ...)
    })
  }) |>
    unique()
}

S7::method(intersection, list(ob_arc, ob_segment)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_arc, ob_circle)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    if (xx@circle == yy) {
      xx
    } else {
      intersection(xx, intersection(xx@circle, yy))
    }
  })
}

S7::method(intersection, list(ob_arc, ob_arc)) <- function(x, y, ...) {
  map2_ob(x, y, \(xx, yy) {
    if (xx@circle == yy@circle) {
      a <- arc_overlap(xx, yy)
      # What if the overlap is a single point?
      if (a@length == 0) {
        ob_point(double(0), double(0))
      } else {
        if (all(a@start == a@end)) {
          a@point_at(a@start)
        } else {
          a
        }
      }
    } else {
      intersection(xx, intersection(xx@circle, yy))
    }
  })
}

## ellipse by x ----

S7::method(intersection, list(ob_ellipse, ob_point)) <- function(x, y, ...) {
  is_on <- y == x@point_at(x@angle_at(y))
  y[is_on]
}

S7::method(intersection, list(ob_ellipse, ob_line)) <- function(x, y, ...) {
  intersection(y, x, ...)
}


S7::method(intersection, list(ob_ellipse, ob_segment)) <- function(x, y, ...) {
  intersection(y, x, ...)
}


## rectangle by x ----

S7::method(intersection, list(ob_rectangle, ob_point)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_rectangle, ob_line)) <- function(x, y, ...) {
  intersection(y, x, ...)
}


S7::method(intersection, list(ob_rectangle, ob_segment)) <- function(
  x,
  y,
  ...
) {
  intersection(y, x, ...)
}


## centerpoint by x ----

S7::method(intersection, list(centerpoint, ob_arc)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(centerpoint, centerpoint)) <- function(
  x,
  y,
  ...
) {
  purrr::map2(unbind(x), unbind(y), \(xx, yy) {
    th <- tibble::tibble(
      x = unbind(xx),
      y = unbind(yy),
      theta1 = seq(0, 360, 0.1),
      theta2 = lead_cycle(theta1),
      i1 = inside(xx@point_at(theta1), yy),
      i2 = lead_cycle(i1),
      iteration = 0
    ) |>
      dplyr::filter(i1 == 0 | i1 == -i2) |>
      purrr::pmap_dbl(find_theta_on_object)

    if (length(th) == 0) {
      ob_point(double(0), double(0))
    } else {
      xx@point_at(th)
    }
  }) |>
    bind()
}


## block arrow by x ----

# A block arrow is not star-shaped from its center (the backs of its heads
# cannot be seen from there), so the walk around point_at() above would skip
# parts of its edge and jump between others. It is crossed side by side.
block_arrow_partner <- S7::new_union(
  ob_circle, ob_ellipse, ob_rectangle, ob_ngon, ob_star, ob_trapezoid,
  ob_cylinder, ob_block_arrow
)

#' Where the sides of block arrows cross shapes, pair by pair
#' @keywords internal
#' @noRd
block_arrow_intersection <- function(arrows, shapes) {
  purrr::map2(unbind(arrows), unbind(shapes), \(a, s) {
    p <- lapply(unbind(a@segment), \(seg) intersection(seg, s))
    p <- p[vapply(p, \(pp) pp@length > 0, logical(1))]
    if (length(p) == 0) {
      return(ob_point(double(0), double(0)))
    }
    # a crossing at a corner is found on both of its sides
    unique(bind(p))
  }) |>
    bind()
}

S7::method(intersection, list(ob_block_arrow, block_arrow_partner)) <- function(
  x,
  y,
  ...
) {
  p <- block_arrow_intersection(x, y)
  rlang::inject(set_props(p, !!!rlang::list2(...)))
}

S7::method(
  intersection,
  list(
    S7::new_union(
      ob_circle, ob_ellipse, ob_rectangle, ob_ngon, ob_star, ob_trapezoid,
      ob_cylinder
    ),
    ob_block_arrow
  )
) <- function(x, y, ...) {
  intersection(y, x, ...)
}

## cylinder by x ----

# A line or segment crosses a cylinder's sides, or the outer halves of the
# ellipses at its ends.

#' Where a line or segment crosses each cylinder
#' @keywords internal
#' @noRd
cylinder_intersection <- function(cyl, y) {
  purrr::map(unbind(cyl), \(s) {
    a <- s@width / 2
    ry <- s@cap_height / 2
    yc <- s@height / 2 - ry
    up <- ob_polar(s@angle + degree(90), r = 1)
    right <- ob_polar(s@angle, r = 1)
    corner <- \(sx, sy) s@center + right * (sx * a) + up * (sy * yc)
    sides <- ob_segment(
      bind(list(corner(1, -1), corner(-1, -1))),
      bind(list(corner(1, 1), corner(-1, 1)))
    )
    pts <- list(intersection(y, sides[1]), intersection(y, sides[2]))
    # the line in the cylinder's own frame: A x + B y + C = 0
    ln <- if (S7::S7_inherits(y, ob_segment)) y@line else y
    A <- ln@a * right@x + ln@b * right@y
    B <- ln@a * up@x + ln@b * up@y
    C <- ln@a * s@center@x + ln@b * s@center@y + ln@c
    nn <- A^2 + B^2
    x0 <- -C * A / nn
    y0 <- -C * B / nn
    dx <- -B / sqrt(nn)
    dy <- A / sqrt(nn)
    for (sg in c(1, -1)) {
      # where the line meets the ellipse at (0, sg * yc), exactly
      qa <- dx^2 / a^2 + dy^2 / ry^2
      qb <- 2 * (x0 * dx / a^2 + (y0 - sg * yc) * dy / ry^2)
      qc <- x0^2 / a^2 + (y0 - sg * yc)^2 / ry^2 - 1
      disc <- qb^2 - 4 * qa * qc
      if (disc < 0) {
        next
      }
      tt <- unique((-qb + c(-1, 1) * sqrt(disc)) / (2 * qa))
      lx <- x0 + tt * dx
      ly <- y0 + tt * dy
      # keep the outer half of each end
      keep <- sg * ly >= yc - 1e-9
      if (!any(keep)) {
        next
      }
      p <- s@center + right * lx[keep] + up * ly[keep]
      if (S7::S7_inherits(y, ob_segment)) {
        p <- intersection(p, y)
      }
      pts <- c(pts, list(p))
    }
    pts <- pts[vapply(pts, \(pp) pp@length > 0, logical(1))]
    if (length(pts) == 0) {
      return(ob_point(double(0), double(0)))
    }
    unique(bind(pts))
  }) |>
    bind()
}

S7::method(intersection, list(ob_cylinder, ob_line)) <- function(x, y, ...) {
  p <- cylinder_intersection(x, y)
  rlang::inject(set_props(p, !!!rlang::list2(...)))
}

S7::method(intersection, list(ob_cylinder, ob_segment)) <- function(x, y, ...) {
  p <- cylinder_intersection(x, y)
  rlang::inject(set_props(p, !!!rlang::list2(...)))
}

S7::method(intersection, list(ob_line, ob_cylinder)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_segment, ob_cylinder)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

## callout or cloud by x ----

# Callouts and clouds are outlines of many short sides, and their pointers
# and the dips between puffs can hide part of the edge from the center. They
# are crossed side by side, all sides at once (outline_crossings()).
outlined <- S7::new_union(ob_callout, ob_cloud)

outline_partner <- S7::new_union(
  ob_circle, ob_ellipse, ob_rectangle, ob_ngon, ob_star, ob_trapezoid,
  ob_cylinder, ob_block_arrow, ob_polygon, ob_callout, ob_cloud
)

#' Where the sides of a closed outline cross a line, a segment, or another
#' shape's edge
#'
#' The outline's vertices (`vx`, `vy`) go around once; each side includes
#' its first end but not its last, so that a crossing at a vertex is found
#' once.
#' @returns an `ob_point`
#' @keywords internal
#' @noRd
outline_crossings <- function(vx, vy, y) {
  ax <- vx
  ay <- vy
  rx <- c(vx[-1], vx[1]) - vx
  ry <- c(vy[-1], vy[1]) - vy
  tol <- 1e-9
  hit <- \(t, keep) {
    keep <- keep & !is.na(t)
    ob_point(ax[keep] + t[keep] * rx[keep], ay[keep] + t[keep] * ry[keep])
  }
  # sides of the outline against sides cx -> dx (all pairs)
  sides <- \(cx, cy, dx, dy, closed) {
    sx <- dx - cx
    sy <- dy - cy
    den <- outer(rx, sy) - outer(ry, sx)
    qx <- outer(-ax, cx, "+")
    qy <- outer(-ay, cy, "+")
    t <- (qx * rep(sy, each = length(ax)) - qy * rep(sx, each = length(ax))) / den
    u <- (qx * ry - qy * rx) / den
    ok <- abs(den) > 1e-12 & t >= -tol & t < 1 - tol & u >= -tol &
      (if (closed) u < 1 - tol else u <= 1 + tol)
    i <- which(ok, arr.ind = TRUE)
    ob_point(ax[i[, 1]] + t[ok] * rx[i[, 1]], ay[i[, 1]] + t[ok] * ry[i[, 1]])
  }
  closed_sides <- \(px, py) {
    sides(px, py, c(px[-1], px[1]), c(py[-1], py[1]), closed = TRUE)
  }
  # sides against the unit circle, after moving the shape there
  conic <- \(x0, y0, a, b, th) {
    ct <- cospi(th / 180)
    st <- sinpi(th / 180)
    px <- ((ax - x0) * ct + (ay - y0) * st) / a
    py <- (-(ax - x0) * st + (ay - y0) * ct) / b
    dx <- (rx * ct + ry * st) / a
    dy <- (-rx * st + ry * ct) / b
    qa <- dx^2 + dy^2
    qb <- 2 * (px * dx + py * dy)
    qc <- px^2 + py^2 - 1
    disc <- qb^2 - 4 * qa * qc
    root <- sqrt(pmax(disc, 0))
    t1 <- (-qb - root) / (2 * qa)
    t2 <- (-qb + root) / (2 * qa)
    ok <- disc >= 0
    p1 <- hit(t1, ok & t1 >= -tol & t1 < 1 - tol)
    p2 <- hit(t2, ok & disc > 0 & t2 >= -tol & t2 < 1 - tol)
    bind(list(p1, p2))
  }
  if (S7::S7_inherits(y, ob_line)) {
    # a x + b y + c = 0
    f0 <- y@a * ax + y@b * ay + y@c
    df <- y@a * rx + y@b * ry
    t <- -f0 / df
    return(hit(t, abs(df) > 1e-12 & t >= -tol & t < 1 - tol))
  }
  if (S7::S7_inherits(y, ob_segment)) {
    return(sides(y@p1@x, y@p1@y, y@p2@x, y@p2@y, closed = FALSE))
  }
  if (S7::S7_inherits(y, ob_circle)) {
    return(conic(y@center@x, y@center@y, y@radius, y@radius, 0))
  }
  if (S7::S7_inherits(y, ob_ellipse) && y@m1 == 2 && y@m2 == 2) {
    return(conic(y@center@x, y@center@y, y@a, y@b, c(y@angle) * 360))
  }
  v <- if (S7::S7_inherits(y, ob_ellipse)) {
    y@point_at(degree(seq(0, 359.5, 0.5)))
  } else if (S7::S7_inherits(y, ob_rectangle)) {
    bind(c(y@southwest, y@southeast, y@northeast, y@northwest))
  } else if (S7::S7_inherits(y, ob_polygon)) {
    y@p
  } else if (S7::S7_inherits(y, ob_cylinder)) {
    y@polygon@p
  } else {
    y@vertices
  }
  closed_sides(v@x, v@y)
}

#' Crossings of each callout or cloud with each partner, pairwise
#' @keywords internal
#' @noRd
outline_intersection <- function(x, y, ...) {
  p <- map2_ob(x, y, \(xx, yy) {
    v <- xx@vertices
    outline_crossings(v@x, v@y, yy)
  })
  if (p@length > 0) {
    p <- unique(p)
  }
  rlang::inject(set_props(p, !!!rlang::list2(...)))
}

S7::method(intersection, list(outlined, ob_line)) <- function(x, y, ...) {
  outline_intersection(x, y, ...)
}

S7::method(intersection, list(outlined, ob_segment)) <- function(x, y, ...) {
  outline_intersection(x, y, ...)
}

S7::method(intersection, list(outlined, outline_partner)) <- function(
  x,
  y,
  ...
) {
  outline_intersection(x, y, ...)
}

S7::method(intersection, list(outlined, ob_point)) <- function(x, y, ...) {
  intersection(y, x@polygon, ...)
}

S7::method(intersection, list(ob_point, outlined)) <- function(x, y, ...) {
  intersection(x, y@polygon, ...)
}

S7::method(intersection, list(ob_line, outlined)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_segment, outlined)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(
  intersection,
  list(
    S7::new_union(
      ob_circle, ob_ellipse, ob_rectangle, ob_ngon, ob_star, ob_trapezoid,
      ob_cylinder, ob_block_arrow, ob_polygon
    ),
    outlined
  )
) <- function(x, y, ...) {
  intersection(y, x, ...)
}

## arc or bezier by x ----

S7::method(intersection, list(ob_bezier, ob_point)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

# Arcs and Bezier curves are solved along their own parameter (the angle of
# an arc, t of a Bezier curve): the drawn points find where a curve crosses
# an edge, and bisection on inside() puts the crossing on the edge.

#' Each curve of an arc or Bezier object, as a function of its parameter
#'
#' Returns a list with one element per curve: `f`, which maps parameter
#' values to a two-column matrix of points, and `t`, the parameter values of
#' the drawn points. A wedge's sides are not included.
#' @keywords internal
#' @noRd
curve_params <- function(x) {
  if (S7::S7_inherits(x, ob_arc)) {
    d <- x@tibble
    n <- d[["n"]] %||% rep(360L, nrow(d))
    purrr::map(seq_len(nrow(d)), \(i) {
      X <- d$x[i]
      Y <- d$y[i]
      R <- d$radius[i]
      list(
        f = \(th) cbind(X + cospi(th / 180) * R, Y + sinpi(th / 180) * R),
        t = seq(c(d$start[i]), c(d$end[i]), length.out = n[i])
      )
    })
  } else {
    n <- rep_len(x@n, length(x@p))
    purrr::map2(x@p, n, \(p, nn) {
      cp <- p@xy
      list(
        f = \(tt) bezier::bezier(tt, p = cp),
        t = seq(0, 1, length.out = nn)
      )
    })
  }
}

#' Parameter values where a curve crosses the edge of a shape
#'
#' Drawn points on the edge are kept as they are; between drawn points on
#' either side of the edge, the crossing is found by narrowing the bracket
#' on `inside()`, taking the side of the final bracket outside the shape (so
#' that a trimmed connector has no points inside it). Each step checks 64
#' points of the bracket in one call to `inside()`, which is slow to call,
#' so a bracket as narrow as doubles allow takes about 9 calls (bisection
#' took up to 60). The crossing is as
#' exact as `inside()` is: polygons and n-gons count points within about
#' 1.5e-8 of an edge as on it. Values are in order along the curve.
#' @param cp an element of `curve_params()`
#' @param shape one shape with an inside
#' @keywords internal
#' @noRd
curve_crossings <- function(cp, shape) {
  side <- \(tt) {
    m <- cp$f(tt)
    inside(ob_point(m[, 1], m[, 2]), shape)
  }
  tt <- cp$t
  s <- side(tt)
  k <- length(tt)
  on <- which(s == 0)
  flip <- which(s[-k] * s[-1] == -1)
  roots <- purrr::map_dbl(flip, \(i) {
    a <- tt[i]
    b <- tt[i + 1]
    sa <- s[i]
    for (j in 1:12) {
      g <- seq(a, b, length.out = 66)[2:65]
      sg <- side(g)
      if (any(sg == 0)) {
        return(g[which(sg == 0)[1]])
      }
      # the first of the points on the other side, and the one before it
      k <- which(sg != sa)[1]
      if (is.na(k)) {
        a <- g[64]
      } else {
        b <- g[k]
        if (k > 1) a <- g[k - 1]
      }
      # t can run either way along the curve
      if (abs(b - a) <= 4 * .Machine$double.eps * max(1, abs(a), abs(b))) {
        break
      }
    }
    # the end of the (now tiny) bracket outside the shape
    if (sa == -1) a else b
  })
  c(tt[on], roots)[order(c(on, flip + 0.5))]
}

S7::method(intersection, list(ob_arc_or_bezier, centerpoint)) <- function(
  x,
  y,
  ...
) {
  curve_shape_crossings(x, y, call = rlang::caller_env())
}

S7::method(intersection, list(ob_bezier, ob_polygon)) <- function(x, y, ...) {
  curve_shape_crossings(x, y, call = rlang::caller_env())
}

S7::method(intersection, list(ob_arc, ob_polygon)) <- function(x, y, ...) {
  curve_shape_crossings(x, y, call = rlang::caller_env())
}

S7::method(intersection, list(centerpoint, ob_bezier)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_polygon, ob_arc_or_bezier)) <- function(
  x,
  y,
  ...
) {
  intersection(y, x, ...)
}

#' Crossings of each curve with its shape, as one ob_point
#'
#' One curve is paired with every shape and one shape with every curve;
#' otherwise curves and shapes are paired in order.
#' @keywords internal
#' @noRd
curve_shape_crossings <- function(x, y, call = rlang::caller_env()) {
  cps <- curve_params(x)
  shapes <- unbind(y)
  if (length(cps) == 1 && length(shapes) > 1) {
    cps <- rep(cps, length(shapes))
  }
  if (length(shapes) == 1 && length(cps) > 1) {
    shapes <- rep(shapes, length(cps))
  }
  if (length(cps) != length(shapes)) {
    cli::cli_abort(
      "Objects have incompatible lengths ({length(cps)} and {length(shapes)}).",
      call = call
    )
  }
  m <- purrr::map2(cps, shapes, \(cp, sh) {
    tt <- curve_crossings(cp, sh)
    if (length(tt) == 0) NULL else cp$f(tt)
  })
  m <- do.call(rbind, m)
  if (is.null(m)) {
    return(ob_point(double(0), double(0)))
  }
  ob_point(m[, 1], m[, 2])
}

## ob_function by x ----

# Crossings are solved along the function (fn_solve() in R/function.R):
# exactly for lines and segments, and by bisection on inside() for shapes
# with an inside

has_inside <- S7::new_union(
  ob_circle, ob_ellipse, ob_rectangle, ob_polygon, ob_ngon, ob_reuleaux,
  ob_star, ob_trapezoid, ob_block_arrow, ob_cylinder, ob_callout, ob_cloud
)

S7::method(intersection, list(ob_function, ob_line)) <- function(x, y, ...) {
  fn_intersect(
    x,
    y,
    \(yy) {
      len <- sqrt(yy@a^2 + yy@b^2)
      \(X, Y) (yy@a * X + yy@b * Y + yy@c) / len
    },
    ...
  )
}

S7::method(intersection, list(ob_function, ob_segment)) <- function(x, y, ...) {
  fn_intersect(
    x,
    y,
    \(yy) {
      dx <- yy@p2@x - yy@p1@x
      dy <- yy@p2@y - yy@p1@y
      len <- sqrt(dx^2 + dy^2)
      \(X, Y) (dy * (X - yy@p1@x) - dx * (Y - yy@p1@y)) / len
    },
    keep = \(yy, X, Y) {
      dx <- yy@p2@x - yy@p1@x
      dy <- yy@p2@y - yy@p1@y
      t <- ((X - yy@p1@x) * dx + (Y - yy@p1@y) * dy) / (dx^2 + dy^2)
      t >= -1e-9 & t <= 1 + 1e-9
    },
    ...
  )
}

S7::method(intersection, list(ob_function, has_inside)) <- function(x, y, ...) {
  fn_intersect(
    x,
    y,
    \(yy) \(X, Y) inside(ob_point(X, Y), yy),
    continuous = FALSE,
    ...
  )
}

S7::method(intersection, list(ob_line, ob_function)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(ob_segment, ob_function)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(has_inside, ob_function)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

## segmented by x ----

#' The sides of one shape that could meet a line or segment
#'
#' Sides that are wholly to one side of the line cannot, and leaving them out
#' is much faster for a shape with many sides. If none could, the first side
#' is returned, so that there is something to intersect.
#' @param x a shape with straight sides, of length 1
#' @param y a line or segment, of length 1
#' @keywords internal
#' @noRd
sides_near <- function(x, y) {
  s <- x@segment
  l <- if (S7::S7_inherits(y, ob_segment)) y@line else y
  p1 <- s@p1
  p2 <- s@p2
  d1 <- l@a * p1@x + l@b * p1@y + l@c
  d2 <- l@a * p2@x + l@b * p2@y + l@c
  tol <- 1e-6 * max(1, abs(d1), abs(d2))
  if (length(d1) < 2 || length(d2) != length(d1) || !is.finite(tol)) {
    return(s)
  }
  near <- which(pmin(d1, d2) <= tol & pmax(d1, d2) >= -tol)
  if (length(near) == length(d1)) s else s[if (length(near) > 0) near else 1]
}

S7::method(intersection, list(segmented, ob_point)) <- function(x, y, ...) {
  intersection(y, x, ...)
}

S7::method(intersection, list(segmented, ob_line)) <- function(
  x,
  y,
  ...
) {
  p <- map2_ob(x, y, \(xx, yy) {
    map_ob(sides_near(xx, yy), \(s) {
      intersection(s, yy)
    }) |>
      bind()
  }) |>
    unique()
}


S7::method(intersection, list(segmented, ob_segment)) <- function(x, y, ...) {
  p <- map2_ob(x, y, \(xx, yy) {
    map_ob(sides_near(xx, yy), \(s) {
      intersection(s, yy)
    }) |>
      bind()
  }) |>
    unique()

  s <- rlang::list2(...)
  rlang::inject(set_props(p, !!!s))
}
