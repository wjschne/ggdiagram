# Prototype: several shapes that act as one (TikZ's `scope` and `pic`)
#
# ob_group() holds shapes, connectors, labels, and other groups in the order
# they are drawn. A group is placed, connected, moved, turned, resized, and
# reflected as one, by its frame: the box around its members, or a member
# that fills that box (e.g., a cloud drawn behind the others). Members are
# picked out with `[`, by id or position.
#
# Run from the package root: source("dev/prototype-group.R")

devtools::load_all(quiet = TRUE)

# Class ----

ob_group <- S7::new_class(
  "ob_group",
  # has_style, so that a group can be in a shape list or another group
  parent = has_style,
  properties = list(
    members = S7::class_list,
    # the turn of the frame, so that a turned group keeps a tight frame
    angle = S7::new_property(S7::class_numeric, default = 0),
    fit_sep = S7::new_property(S7::class_numeric, default = 0),
    length = S7::new_property(getter = \(self) 1L),
    frame = S7::new_property(getter = \(self) group_frame(self)),
    bounding_box = S7::new_property(getter = \(self) self@frame@bounding_box),
    center = S7::new_property(
      getter = \(self) ob_point(self@frame@center@x, self@frame@center@y),
      setter = \(self, value) {
        now <- self@frame@center
        group_nudge(self, value@x - now@x, value@y - now@y)
      }
    ),
    width = S7::new_property(getter = \(self) group_box(self)$width),
    height = S7::new_property(getter = \(self) group_box(self)$height),
    north = S7::new_property(getter = \(self) self@point_at(90)),
    south = S7::new_property(getter = \(self) self@point_at(-90)),
    east = S7::new_property(getter = \(self) self@point_at(0)),
    west = S7::new_property(getter = \(self) self@point_at(180)),
    point_at = S7::new_property(getter = \(self) {
      \(theta = 0, ...) {
        p <- self@frame@point_at(theta, ...)
        ob_point(p@x, p@y)
      }
    })
  ),
  # `...`: members, then styles (named) for the members that do not set them
  constructor = function(..., id = character(0), fit_sep = 0) {
    dots <- rlang::list2(...)
    named <- rlang::have_name(dots)
    members <- group_members(dots[!named])
    if (any(named)) {
      members <- lapply(members, group_style, style = dots[named], replace = FALSE)
    }
    S7::new_object(
      S7::S7_object(),
      members = members,
      id = id,
      angle = 0,
      fit_sep = fit_sep
    )
  }
)

is_group <- \(x) S7::S7_inherits(x, ob_group)

group_members <- function(x, call = rlang::caller_env()) {
  out <- list()
  for (o in x) {
    out <- if (S7::S7_inherits(o, ob_shape_list)) {
      c(out, S7::S7_data(o))
    } else if (S7::S7_inherits(o, has_style)) {
      c(out, list(o))
    } else if (rlang::is_bare_list(o)) {
      c(out, group_members(o, call = call))
    } else {
      cli::cli_abort(
        "{.fn ob_group} takes ggdiagram objects, not {.obj_type_friendly {o}}.",
        call = call
      )
    }
  }
  out
}

# Frame ----

# the box around the members, turned back to be square with the axes
group_box <- function(g) {
  members <- g@members
  if (length(members) == 0) {
    cli::cli_abort("A group without members has no size or place.", call = NULL)
  }
  if (g@angle != 0) {
    members <- lapply(members, rotate, theta = degree(-g@angle))
  }
  # fit_box() refuses a box without width or height (e.g., of one label)
  box <- fit_box(members, 0.0005)
  list(
    members = members,
    center = box$center,
    width = box$width - 0.001 + 2 * g@fit_sep,
    height = box$height - 0.001 + 2 * g@fit_sep
  )
}

group_frame <- function(g) {
  box <- group_box(g)
  members <- box$members
  width <- box$width
  height <- box$height
  frame <- ob_rectangle(box$center, width = width, height = height)
  if (g@fit_sep == 0) {
    fills <- Position(\(m) group_fills(m, width, height), members)
    if (!is.na(fills)) {
      frame <- members[[fills]]
    }
  }
  if (g@angle != 0) rotate(frame, degree(g@angle)) else frame
}

# Is a member a single closed shape as large as the group?
group_fills <- function(m, width, height) {
  if (is_group(m) || S7::S7_inherits(m, ob_label) || !S7::S7_inherits(m, centerpoint)) {
    return(FALSE)
  }
  if (!S7::prop_exists(m, "point_at") || !identical(as.integer(m@length), 1L)) {
    return(FALSE)
  }
  b <- m@bounding_box
  abs(b@width - width) < 1e-6 && abs(b@height - height) < 1e-6
}

# Moving and changing all members ----

group_map <- function(g, f, angle = g@angle, scale = 1) {
  g@members <- lapply(g@members, f)
  g@angle <- (angle + 180) %% 360 - 180
  g@fit_sep <- g@fit_sep * abs(scale)
  g
}

group_nudge <- function(g, x = 0, y = 0) {
  group_map(g, \(m) nudge(m, x, y))
}

num <- S7::class_numeric
none <- S7::class_missing
S7::method(nudge, list(ob_group, num, num)) <- \(object, x, y, ...) group_nudge(object, x, y)
S7::method(nudge, list(ob_group, num, none)) <- \(object, x, y, ...) group_nudge(object, x, 0)
S7::method(nudge, list(ob_group, none, num)) <- \(object, x, y, ...) group_nudge(object, 0, y)
S7::method(nudge, list(ob_group, ob_point, none)) <- \(object, x, y, ...) {
  group_nudge(object, x@x, x@y)
}

S7::method(rotate, list(ob_group, ob_angle_or_numeric)) <- function(
  x, theta, ..., origin = ob_point(0, 0)
) {
  theta <- degree(theta)
  group_map(
    x,
    \(m) rotate(m, theta, ..., origin = origin),
    angle = x@angle + theta@degree
  )
}

S7::method(rescale, ob_group) <- function(x, scale = 1, origin = ob_point(0, 0), ...) {
  group_map(x, \(m) rescale(m, scale = scale, origin = origin, ...), scale = scale)
}

S7::method(reflect, ob_group) <- function(x, mirror = ob_line(xintercept = 0), ...) {
  across <- reflect_mirror(mirror)$angle
  group_map(
    x,
    \(m) reflect(m, mirror, ...),
    angle = 2 * degree(across)@degree - x@angle
  )
}

S7::method(affine, ob_group) <- function(x, A, o, ...) {
  # a stretched box is no longer a box unless it is square with the axes
  group_map(x, \(m) affine(m, A, o, ...), angle = 0)
}

# Placing and connecting, by the frame ----

S7::method(place, list(ob_group, S7::class_any)) <- function(x, from, where = "right", sep = 1) {
  if (is_group(from)) from <- from@frame
  frame <- x@frame
  # a plain frame, whose label or own center does not matter
  to <- place(frame, from, where = where, sep = sep)
  group_nudge(x, to@center@x - frame@center@x, to@center@y - frame@center@y)
}
S7::method(place, list(S7::class_any, ob_group)) <- function(x, from, where = "right", sep = 1) {
  place(x, from@frame, where = where, sep = sep)
}

# connectors take their style from what they start at: the frame has none
# unless it is a member
S7::method(connect, list(ob_group, S7::class_any)) <- connect_method(
  \(from, to, args, call) connect_points(from@frame, if (is_group(to)) to@frame else to, args)
)
S7::method(connect, list(S7::class_any, ob_group)) <- connect_method(
  \(from, to, args, call) connect_points(from, to@frame, args)
)

# Drawing ----

S7::method(as.geom, ob_group) <- function(x, ...) {
  unlist(lapply(x@members, \(m) as.geom(m, ...)), recursive = TRUE)
}

# Members ----

group_find <- function(g, i, call = rlang::caller_env()) {
  if (is.numeric(i)) {
    if (length(i) != 1 || i < 1 || i > length(g@members)) {
      cli::cli_abort("The group has {length(g@members)} member{?s}, not one at {.val {i}}.", call = call)
    }
    return(list(at = i))
  }
  for (k in seq_along(g@members)) {
    m <- g@members[[k]]
    if (i %in% m@id) {
      return(list(at = k, inside = if (length(m@id) > 1) i))
    }
    # an id in a group in the group
    if (is_group(m) && i %in% group_ids(m)) {
      return(list(at = k, inside = i))
    }
  }
  cli::cli_abort("No member of the group has the {.arg id} {.val {i}}.", call = call)
}
group_ids <- function(g) {
  unlist(lapply(g@members, \(m) c(m@id, if (is_group(m)) group_ids(m))))
}

S7::method(`[`, ob_group) <- function(x, i) {
  f <- group_find(x, i)
  m <- x@members[[f$at]]
  if (is.null(f$inside)) m else m[f$inside]
}
`[<-.ob_group` <- function(x, i, value) {
  f <- group_find(x, i)
  if (is.null(f$inside)) {
    x@members[[f$at]] <- value
  } else {
    m <- x@members[[f$at]]
    m[f$inside] <- value
    x@members[[f$at]] <- m
  }
  x
}
registerS3method("[<-", "ob_group", `[<-.ob_group`)

# Styling ----

# Sets styles of a member that takes them. With `replace = FALSE`, only those
# that it leaves unset.
group_style <- function(m, style, replace = TRUE) {
  if (is_group(m)) {
    m@members <- lapply(m@members, group_style, style = style, replace = replace)
    return(m)
  }
  for (n in names(style)) {
    if (!S7::prop_exists(m, n)) next
    if (!replace && length(S7::prop(m, n)) > 0) next
    S7::prop(m, n) <- style[[n]]
  }
  m
}

# every member that takes the style, whether or not it has one of its own
style_group <- function(g, ...) {
  group_style(g, rlang::list2(...))
}

S7::method(print, ob_group) <- function(x, ...) {
  what <- vapply(x@members, \(m) sub("^ggdiagram::", "", class(m)[1]), "")
  n <- vapply(x@members, \(m) length(m@id) > 0, NA)
  what[n] <- paste0(what[n], " (", vapply(x@members[n], \(m) paste(m@id, collapse = ", "), ""), ")")
  cat("<ob_group>", x@id, "\n  members:", paste(what, collapse = ", "), "\n")
  invisible(x)
}

# Tries ----

box <- redefault(ob_rectangle, width = 1.8, height = 0.9)
nurse <- box(label = "Nurse", id = "nurse")
doctor <- box(y = -1.8, label = "Doctor", id = "doctor")
teacher <- box(label = "Teacher", id = "teacher")
counselor <- box(x = 2.6, label = "Counselor", id = "counselor")

# a group on a background: the background is the frame
on_card <- function(...) {
  inner <- ob_group(...)
  card <- ob_rectangle(fit = inner, fit_sep = 0.4, fill = "#FFF2E8", color = NA)
  ob_group(card, inner)
}
clinic <- on_card(nurse, doctor, connect(nurse, doctor, resect = 2))
school <- on_card(teacher, counselor, connect(teacher, counselor, resect = 1)) |>
  place(clinic, "right", sep = 2.5)

p <- ggdiagram(font_size = 12) +
  clinic +
  school +
  connect(clinic, school, label = ob_label("refers", color = "black", fill = NA), color = "black", resect = 2) +
  connect(school["counselor"], clinic["doctor"], route = "vh", resect = 2)
print(check_diagram(p, 7, 3.5))
print(p)
