# Groups of shapes that act as one ----
#
# A group holds its members in drawing order. It is placed and connected by
# its frame (`group_frame()`): the box around the members, or a member that
# fills that box. Like `ob_shape_list`, it has no style of its own: its style
# properties read and set those of its members.

# Properties ----

# `angle` and `n` are also geometry, and `id` is the group's own
group_styles <- setdiff(names(ob_style@properties), c("angle", "id", "n"))

group_props <- list(
  primary = list(
    members = S7::new_property(
      S7::class_list,
      setter = \(self, value) {
        self@members <- group_members(value)
        self
      }
    ),
    fit_sep = S7::new_property(
      S7::class_numeric,
      default = 0,
      validator = \(value) {
        if (length(value) != 1 || !is.finite(value)) {
          "must be a single finite number"
        }
      }
    ),
    id = S7::class_character
  ),
  styles = stats::setNames(
    lapply(group_styles, \(nm) {
      force(nm)
      S7::new_property(
        S7::class_any,
        getter = \(self) group_get_style(self, nm),
        setter = \(self, value) {
          # set_props() and the constructor may pass an empty value
          if (length(value) == 0) self else group_set_style(self, stats::setNames(list(value), nm))
        }
      )
    }),
    group_styles
  ),
  derived = list(
    # the turn of the frame, in degrees, so that a turned group keeps a tight
    # frame
    turned = S7::new_property(S7::class_numeric, default = 0),
    angle = S7::new_property(
      ob_angle_or_numeric,
      getter = \(self) degree(self@turned),
      setter = \(self, value) {
        rotate(self, degree(value)@degree - self@turned, origin = self@center)
      }
    ),
    bounding_box = S7::new_property(getter = \(self) {
      group_bounds(fit_extremes(group_filled(self), call = NULL))
    }),
    center = S7::new_property(
      ob_point,
      getter = \(self) group_point(self@frame@center),
      setter = \(self, value) {
        if (!S7::S7_inherits(value, ob_point) || value@length != 1) {
          cli::cli_abort(
            "The {.arg center} of a group must be one {.cls ob_point}, not {.obj_type_friendly {value}}.",
            call = NULL
          )
        }
        now <- self@frame@center
        group_nudge(self, value@x - now@x, value@y - now@y)
      }
    ),
    frame = S7::new_property(getter = \(self) group_frame(self)),
    height = S7::new_property(getter = \(self) group_box(self)$height),
    length = S7::new_property(getter = \(self) 1L),
    style = S7::new_property(
      getter = \(self) {
        s <- lapply(stats::setNames(nm = group_styles), \(nm) group_get_style(self, nm))
        rlang::inject(ob_style(!!!s[lengths(s) > 0]))
      },
      setter = \(self, value) group_set_style(self, group_style_list(value))
    ),
    width = S7::new_property(getter = \(self) group_box(self)$width)
  ),
  compass = lapply(
    c(
      east = 0, northeast = 45, north = 90, northwest = 135,
      west = 180, southwest = 225, south = 270, southeast = 315
    ),
    \(theta) {
      force(theta)
      S7::new_property(getter = \(self) group_compass(self@frame, theta))
    }
  ),
  funs = list(
    point_at = S7::new_property(getter = \(self) {
      \(theta = degree(0), ...) group_point(self@frame@point_at(theta, ...))
    })
  )
)

# ob_group ----

#' ob_group class
#'
#' @description
#' Several shapes that act as one. A group is moved, turned, resized,
#' placed, connected, and styled as a single object, and keeps its members
#' in the order they are drawn.
#'
#' @details
#' # The frame
#'
#' A group is placed and connected by its frame, the box around its members.
#' The frame turns with the group. If one member fills the box by itself
#' (e.g., a card or a cloud drawn behind the others), that member is the
#' frame, so that connectors stop at its edge. A label counts as its center,
#' because the size of text is not known until it is drawn.
#'
#' A connector in the group moves with it. A connector drawn from outside the
#' group to it, or to one of its members, does not follow when the group is
#' moved later, so move the group first.
#'
#' # Members
#'
#' `g["a"]` is the member with the `id` `"a"`, also when it is one shape of a
#' member with several, or is in a group in the group. `g[1]` is the first
#' member. Members are replaced the same way (e.g., `g["a"]@fill <- "red"`).
#' `unbind(g)` gives a list of the members. [`bind()`] keeps groups whole and
#' returns an [`ob_shape_list`].
#'
#' # Styles
#'
#' Styles given to `ob_group()` are defaults: they apply to members that do
#' not set them. Black lines and rectangles without a fill count as not set,
#' because objects are made that way. An arrowhead always counts as set. A
#' style set later (e.g., `g@color <- "red"`
#' or `g@style <- ob_style(color = "red")`) replaces the style of every
#' member that takes it, connectors included. Fills are not given to open
#' curves or to labels without a fill.
#'
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> the members: shapes,
#'   connectors, labels, points, other groups, or lists of them. Named
#'   arguments are style properties (see [`ob_style`]) for members that do
#'   not set them.
#' @param fit_sep padding between the members and the frame
#' @param style an [`ob_style`] for members that do not set its properties
#' @param id character string to identify the group
#' @slot angle The turn of the group in degrees. *Settable*; the group turns
#'   around its center.
#' @slot bounding_box A rectangle around all members, square with the axes.
#' @slot center The center of the frame. *Settable*; the group moves.
#' @slot east,north,northeast,northwest,south,southeast,southwest,west Points
#'   on the frame.
#' @slot frame The shape that the group is placed and connected by.
#' @slot height,width The size of the frame before it is turned.
#' @slot length The number of groups (1).
#' @slot members A list of the members. *Settable.*
#' @slot point_at A function that finds the point on the frame at an angle.
#' @slot style The styles of the members, one value where they agree.
#'   *Settable.*
#' @returns An object of class `ob_group`
#' @seealso [`ob_shape_list`], which holds shapes without acting as one, and
#'   the `fit` argument of [`ob_rectangle()`], which draws a box around shapes
#' @export
#' @examples
#' box <- redefault(ob_rectangle, width = 1.8, height = 0.9)
#' nurse <- box(label = "Nurse", id = "nurse")
#' doctor <- box(y = -1.8, label = "Doctor", id = "doctor")
#' clinic <- ob_group(nurse, doctor, connect(nurse, doctor, resect = 2))
#'
#' # A copy of the group, with another label and other colors
#' lab <- place(clinic, clinic, "right", sep = 2)
#' lab["doctor"]@label <- "Chemist"
#' lab@color <- "firebrick"
#'
#' ggdiagram() + clinic + lab + connect(clinic, lab, resect = 2)
#'
#' # Turned and resized as one
#' ggdiagram() + rotate(clinic, 30) + rescale(nudge(clinic, 8, 0), 0.5)
#'
#' # A card behind the others is the group's frame
#' card <- ob_rectangle(fit = clinic, fit_sep = 0.4, fill = "gray90", color = NA)
#' unit <- ob_group(card, clinic)
#' ggdiagram() + unit + connect(unit, ob_point(5, -0.9), resect = 2)
ob_group <- S7::new_class(
  name = "ob_group",
  package = "ggdiagram",
  properties = rlang::list2(
    !!!group_props$primary,
    !!!group_props$styles,
    !!!group_props$derived,
    !!!group_props$compass,
    !!!group_props$funs
  ),
  constructor = function(
    ...,
    fit_sep = 0,
    style = S7::class_missing,
    id = character(0)
  ) {
    dots <- rlang::list2(...)
    named <- rlang::have_name(dots)
    members <- group_members(dots[!named], call = rlang::current_env())
    s <- list()
    if (S7::S7_inherits(style, ob_style)) {
      s <- group_style_list(style)
    }
    if (any(named)) {
      # ob_style() reads other spellings and warns about unknown names
      given <- rlang::inject(ob_style(!!!dots[named]))
      s <- utils::modifyList(s, group_style_list(given))
    }
    members <- lapply(members, group_style_member, style = s, replace = FALSE)
    S7::new_object(
      S7::S7_object(),
      members = members,
      fit_sep = fit_sep,
      turned = 0,
      id = as.character(id)
    )
  }
)

is_group <- function(x) S7::S7_inherits(x, ob_group)

#' The members of a group as a flat list, checked
#' @keywords internal
#' @noRd
group_members <- function(x, call = rlang::caller_env()) {
  out <- lapply(x, \(o) {
    if (S7::S7_inherits(o, ob_shape_list)) {
      unname(S7::S7_data(o))
    } else if (S7::S7_inherits(o, has_style) || is_group(o)) {
      list(o)
    } else if (rlang::is_bare_list(o)) {
      group_members(o, call = call)
    } else if (!is.null(o)) {
      cli::cli_abort(
        "{.fn ob_group} takes shapes, connectors, labels, and other groups, not {.obj_type_friendly {o}}.",
        call = call
      )
    }
  })
  unlist(unname(out), recursive = FALSE) %||% list()
}

# Frame ----

#' The box around the members, turned back to be square with the axes
#' @returns a list with the turned `members` and the box's `center`, `width`,
#'   and `height`
#' @keywords internal
#' @noRd
group_box <- function(g) {
  members <- group_filled(g)
  if (g@turned != 0) {
    members <- lapply(members, rotate, theta = degree(-g@turned))
  }
  # NULL for the call: the user reads a property, not a function
  xy <- fit_extremes(members, call = NULL)
  xr <- range(xy$x)
  yr <- range(xy$y)
  list(
    members = members,
    center = ob_point(mean(xr), mean(yr)),
    width = diff(xr) + 2 * g@fit_sep,
    height = diff(yr) + 2 * g@fit_sep
  )
}

# the members, if there are any
group_filled <- function(g) {
  if (length(g@members) == 0) {
    cli::cli_abort("A group without members has no size or place.", call = NULL)
  }
  g@members
}

# a rectangle around the extremes, which may have no width or height
group_bounds <- function(xy) {
  xr <- range(xy$x)
  yr <- range(xy$y)
  ob_rectangle(
    fill = NA,
    ob_point(mean(xr), mean(yr)),
    width = diff(xr),
    height = diff(yr)
  )
}

group_frame <- function(g) {
  box <- group_box(g)
  frame <- NULL
  if (g@fit_sep == 0) {
    fills <- Position(\(m) group_fills(m, box$width, box$height), box$members)
    if (!is.na(fills)) {
      frame <- box$members[[fills]]
      frame@label <- character(0)
    }
  }
  if (is.null(frame)) {
    frame <- ob_rectangle(box$center, width = box$width, height = box$height, fill = NA)
  }
  if (g@turned != 0) rotate(frame, degree(g@turned)) else frame
}

#' Is a member one closed shape as large as the group?
#' @keywords internal
#' @noRd
group_fills <- function(m, width, height) {
  if (is_group(m) || !S7::S7_inherits(m, centerpoint) || S7::S7_inherits(m, ob_arc)) {
    return(FALSE)
  }
  if (m@length != 1) {
    return(FALSE)
  }
  xy <- fit_extremes(m, call = NULL)
  tol <- 1e-6 * max(1, width, height)
  abs(diff(range(xy$x)) - width) < tol && abs(diff(range(xy$y)) - height) < tol
}

# a point without the frame's styles
group_point <- function(p) ob_point(p@x, p@y)

group_compass <- function(frame, theta) {
  nm <- c(
    "east", "northeast", "north", "northwest",
    "west", "southwest", "south", "southeast"
  )[theta / 45 + 1]
  group_point(
    if (S7::prop_exists(frame, nm)) S7::prop(frame, nm) else frame@point_at(degree(theta))
  )
}

# Moving and changing all members ----

group_map <- function(g, f, turned = g@turned, scale = 1) {
  members <- lapply(g@members, f)
  g@members <- members
  g@turned <- (turned + 180) %% 360 - 180
  g@fit_sep <- g@fit_sep * abs(scale)
  g
}

group_nudge <- function(g, x = 0, y = 0) {
  if (length(x) != 1 || length(y) != 1) {
    cli::cli_abort(
      "A group is moved by one distance, not {max(length(x), length(y))}.",
      call = NULL
    )
  }
  group_map(g, \(m) nudge(m, x, y))
}

S7::method(nudge, list(ob_group, S7::class_numeric, S7::class_numeric)) <-
  function(object, x, y, ...) group_nudge(object, x, y)
S7::method(nudge, list(ob_group, S7::class_numeric, S7::class_missing)) <-
  function(object, x, y, ...) group_nudge(object, x, 0)
S7::method(nudge, list(ob_group, S7::class_missing, S7::class_numeric)) <-
  function(object, x, y, ...) group_nudge(object, 0, y)
S7::method(nudge, list(ob_group, ob_point, S7::class_missing)) <-
  function(object, x, y, ...) group_nudge(object, x@x, x@y)

S7::method(rotate, list(ob_group, ob_angle_or_numeric)) <- function(
  x,
  theta,
  ...,
  origin = ob_point(0, 0)
) {
  theta <- degree(theta)
  group_map(
    x,
    \(m) rotate(m, theta, origin = origin),
    turned = x@turned + theta@degree
  ) |>
    transform_set(...)
}

S7::method(rescale, ob_group) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  group_map(x, \(m) rescale(m, scale = scale, origin = origin), scale = scale)
}

S7::method(reflect, ob_group) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  # a reflection through a point is half a turn, which leaves a box as it was
  turned <- if (m$type == "line") 2 * m$angle - x@turned else x@turned
  group_map(x, \(o) reflect(o, mirror), turned = turned) |>
    transform_set(...)
}

S7::method(affine, ob_group) <- function(x, A, o, ...) {
  # a turned box that is stretched is no longer a box, so the new frame is
  # square with the axes
  group_map(x, \(m) affine(m, A, o), turned = 0) |>
    transform_set(...)
}

# Placing and connecting, by the frame ----

S7::method(place, list(ob_group, S7::class_any)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  if (is_group(from)) {
    from <- from@frame
  }
  frame <- x@frame
  to <- place(frame, from, where = where, sep = sep)
  group_nudge(x, to@center@x - frame@center@x, to@center@y - frame@center@y)
}

S7::method(place, list(S7::class_any, ob_group)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  place(x, from@frame, where = where, sep = sep)
}

#' What a connector starts or ends at: a group's frame
#'
#' A connector takes the color of a shape's outline, or its fill if it has no
#' outline. The fill of a card behind a group is too pale for an arrow.
#' @keywords internal
#' @noRd
group_end <- function(o) {
  if (!is_group(o)) {
    return(o)
  }
  frame <- o@frame
  if (length(frame@color) == 0 || is.na(frame@color)) {
    frame@color <- diagram_option("ink")
  }
  frame
}

S7::method(connect, list(ob_group, S7::class_any)) <- connect_method(
  \(from, to, args, call) connect_points(group_end(from), group_end(to), args)
)
S7::method(connect, list(S7::class_any, ob_group)) <- connect_method(
  \(from, to, args, call) connect_points(from, group_end(to), args)
)

# Drawing ----

S7::method(as.geom, ob_group) <- function(x, ...) {
  unlist(lapply(x@members, \(m) as.geom(m, ...)))
}

S7::method(`+`, list(class_gg, ob_group)) <- function(e1, e2) {
  add_as_geom(e1, e2) # nocov
}

S7::method(update_ggplot, list(ob_group, class_ggplot)) <-
  function(object, plot, ...) {
    add_as_geom(plot, object)
  }

# Members ----

S7::method(bind, ob_group) <- function(x, ...) {
  bind(list(x), ...)
}

S7::method(unbind, ob_group) <- function(x) {
  x@members
}

# the ids in a group, with those of groups in it
group_ids <- function(g) {
  unlist(lapply(g@members, \(m) c(m@id, if (is_group(m)) group_ids(m))))
}

#' Where the member with an id is
#' @returns a list with `at` (its position) and `inside` (`TRUE` if it is in
#'   a group at that position)
#' @keywords internal
#' @noRd
group_find <- function(g, id, call) {
  own <- Position(\(m) id %in% m@id, g@members)
  if (!is.na(own)) {
    return(list(at = own, inside = FALSE))
  }
  nested <- Position(\(m) is_group(m) && id %in% group_ids(m), g@members)
  if (is.na(nested)) {
    cli::cli_abort("The group has no member with the {.arg id} {.val {id}}.", call = call)
  }
  list(at = nested, inside = TRUE)
}

group_positions <- function(g, i, call) {
  at <- seq_along(g@members)
  k <- if (is.logical(i) && length(i) != length(at)) NA else at[i]
  if (anyNA(k)) {
    cli::cli_abort(
      "Can't subset a group of {length(at)} member{?s} at {.val {i}}.",
      call = call
    )
  }
  k
}

S7::method(`[`, ob_group) <- function(x, i) {
  call <- rlang::caller_env()
  if (missing(i)) {
    return(x)
  }
  if (!is.character(i) && !is.factor(i)) {
    return(shape_list_simplify(x@members[group_positions(x, i, call)]))
  }
  shape_list_simplify(lapply(as.character(i), \(id) {
    f <- group_find(x, id, call)
    m <- x@members[[f$at]]
    if (f$inside || m@length > 1) m[id] else m
  }))
}

#' @export
`[<-.ggdiagram::ob_group` <- function(x, i, value) {
  call <- rlang::caller_env()
  values <- if (S7::S7_inherits(value, ob_shape_list)) {
    S7::S7_data(value)
  } else if (rlang::is_bare_list(value)) {
    value
  } else {
    list(value)
  }
  members <- x@members
  if (!is.character(i) && !is.factor(i)) {
    members[group_positions(x, i, call)] <- values
    x@members <- members
    return(x)
  }
  if (length(values) == 1 && length(i) > 1 && !is_group(value)) {
    values <- unbind(values[[1]])
  }
  values <- rep_len(values, length(i))
  for (k in seq_along(i)) {
    id <- as.character(i[k])
    f <- group_find(x, id, call)
    if (f$inside) {
      m <- x@members[[f$at]]
      m[id] <- values[[k]]
      members <- x@members
      members[[f$at]] <- m
    } else {
      # splits a member with several shapes if the new one has another class
      l <- ob_shape_list(x@members)
      l[id] <- values[[k]]
      members <- S7::S7_data(l)
    }
    x@members <- members
  }
  x
}

# Styles ----

#' The styles that are set in an ob_style, as a list
#' @keywords internal
#' @noRd
group_style_list <- function(style) {
  s <- lapply(stats::setNames(nm = group_styles), \(nm) S7::prop(style, nm))
  s[lengths(s) > 0]
}

# Styles that would fill the space under an open curve, or put a box behind
# text
group_fill_styles <- c("fill", "shade", "pattern", "shadow")

#' Does a member take a style?
#' @keywords internal
#' @noRd
group_takes_style <- function(m, nm) {
  if (!S7::prop_exists(m, nm)) {
    return(FALSE)
  }
  if (!nm %in% group_fill_styles) {
    return(TRUE)
  }
  open <- S7::S7_inherits(m, ob_label) ||
    S7::S7_inherits(m, ob_bezier) ||
    S7::S7_inherits(m, ob_path) ||
    S7::S7_inherits(m, ob_function) ||
    (S7::S7_inherits(m, ob_arc) && all(m@type == "arc"))
  !open || any(!is.na(m@fill) & m@fill != "transparent")
}

#' Has a style of a member been left as the constructor makes it?
#'
#' Most classes keep an unset style empty, but rectangles, Reuleaux polygons,
#' and segments (and so connectors) are made with a black line, and
#' rectangles with an `NA` fill.
#' @keywords internal
#' @noRd
group_style_unset <- function(m, nm) {
  v <- S7::prop(m, nm)
  if (length(v) == 0) {
    return(TRUE)
  }
  switch(
    nm,
    color = all(v %in% c("black", diagram_option("ink"))),
    fill = all(v %in% diagram_option("fill")) || (S7::S7_inherits(m, ob_rectangle) && all(is.na(v))),
    arrowhead_length = is.numeric(v) && all(v %in% diagram_option("arrowhead_length")),
    FALSE
  )
}

group_style_member <- function(m, style, replace = TRUE) {
  if (is_group(m)) {
    m@members <- lapply(m@members, group_style_member, style = style, replace = replace)
    return(m)
  }
  for (nm in names(style)) {
    if (group_takes_style(m, nm) && (replace || group_style_unset(m, nm))) {
      S7::prop(m, nm) <- style[[nm]]
    }
  }
  m
}

group_set_style <- function(g, style) {
  members <- lapply(g@members, group_style_member, style = style)
  g@members <- members
  g
}

#' The values of a style in the members that take it: one if they agree
#' @keywords internal
#' @noRd
group_get_style <- function(g, nm) {
  v <- lapply(g@members, \(m) {
    if (is_group(m)) {
      group_get_style(m, nm)
    } else if (group_takes_style(m, nm)) {
      S7::prop(m, nm)
    }
  })
  v <- v[lengths(v) > 0]
  if (length(v) == 0) {
    return(S7::prop(ob_style(), nm))
  }
  if (length(unique(v)) == 1) {
    return(v[[1]])
  }
  if (all(vapply(v, \(o) is.atomic(o) && !inherits(o, "unit"), NA))) {
    return(unique(unlist(v)))
  }
  v
}

# Printing ----

group_describe <- function(g) {
  vapply(g@members, \(m) {
    what <- S7::S7_class(m)@name
    if (m@length != 1) {
      what <- paste0(what, " of ", m@length)
    }
    if (length(m@id) > 0) {
      what <- paste0(what, " (", paste(m@id, collapse = ", "), ")")
    }
    what
  }, character(1))
}

S7::method(print, ob_group) <- function(x, ...) {
  str(x)
  invisible(x)
}

S7::method(str, ob_group) <- function(object, ...) {
  cat("<ob_group>", if (length(object@id) > 0) paste0(" ", object@id), "\n", sep = "")
  cat(sprintf(" [%d] %s\n", seq_along(object@members), group_describe(object)), sep = "")
  invisible(object)
}
