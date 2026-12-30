# the diagrams used below, made once
med <- data.frame(
  from = c("M", "M", "T", "S", "T"),
  to = c("T", "A", "S", "A", "A")
)
dg <- ob_graph(med)
steps <- data.frame(
  from = c("Apply", "Ok?", "Ok?", "Revise"),
  to = c("Ok?", "Review", "Revise", "Apply"),
  label = c(NA, "Yes", "No", NA)
)
chart <- ob_graph(
  steps,
  nodes = data.frame(id = "Ok?", type = "decision"),
  node = list(
    step = redefault(ob_rectangle, width = 2.5, height = 1),
    decision = redefault(ob_ellipse, a = 1.6, b = 0.9, m1 = 1)
  ),
  direction = "down",
  route = "elbow"
)

edge_objects <- function(x) {
  o <- part_objects(x@edges)
  stats::setNames(o, vapply(o, \(e) e@id, character(1)))
}
# the points an arrow is drawn through
edge_points <- function(o) {
  if (S7::S7_inherits(o, ob_segment)) {
    graph_legs(rbind(o@p1@xy, o@p2@xy))
  } else if (S7::S7_inherits(o, ob_arc)) {
    as.matrix(o@polygon[c("x", "y")])
  } else {
    graph_legs(o@p[[1]]@xy)
  }
}
# does any arrow run over a node it does not join?
hits <- function(x) {
  boxes <- graph_boxes(x@nodes)
  o <- edge_objects(x)
  any(vapply(names(o), \(e) {
    r <- x@recipes[[e]]
    any(graph_inside(edge_points(o[[e]]), boxes[!(boxes$id %in% c(r$from, r$to)), ]))
  }, logical(1)))
}
# how far a point is from the edge of a node, along the line from its center
# (arcs are cut at shapes approximately)
off_edge <- function(p, node) {
  distance(p, node@point_at((p - node@center)@theta))
}
where_is <- \(x, id) unlist(x@layout[match(id, x@layout$id), c("x", "y")])

# layout ----

test_that("nodes are in layers, past the nodes that point to them", {
  skip_on_cran()
  lay <- dg@layout
  expect_equal(lay$rank[match(c("M", "T", "S", "A"), lay$id)], 1:4)
  # layers are layer_sep apart, from edge to edge
  expect_equal(diff(sort(lay$x)), rep(2.8 + 1.5, 3))
  # the four directions turn the same layout
  small <- data.frame(from = "a", to = "b")
  step <- \(d) {
    unname(where_is(g <- ob_graph(small, direction = d), "b") - where_is(g, "a"))
  }
  expect_equal(step("right"), c(4.3, 0))
  expect_equal(step("left"), c(-4.3, 0))
  expect_equal(step("down"), c(0, -2.7))
  expect_equal(step("up"), c(0, 2.7))
})

test_that("neighbors are node_sep apart, and parents are centered", {
  tree <- ob_graph(
    data.frame(from = "a", to = c("b", "c", "d")),
    node = ob_circle,
    direction = "down",
    node_sep = 0.5
  )
  kids <- tree@layout[tree@layout$id != "a", ]
  expect_equal(diff(sort(kids$x)), c(2.5, 2.5))
  expect_equal(where_is(tree, "a")[["x"]], mean(kids$x))
})

test_that("a chain is in line, also beside a loop", {
  skip_on_cran()
  x <- ob_graph(
    data.frame(from = c("a", "b", "c", "c"), to = c("b", "c", "d", "a")),
    direction = "down"
  )
  expect_equal(x@layout$x, rep(0, 4))
  expect_equal(x@layout$rank, 1:4)
})

test_that("layers are ordered so that arrows do not cross", {
  skip_on_cran()
  # in the order given, all three arrows cross
  lay <- ob_graph(
    data.frame(from = c("a", "b", "c", "a"), to = c("z", "y", "x", "y")),
    nodes = data.frame(id = c("a", "b", "c", "x", "y", "z"))
  )@layout
  at <- stats::setNames(lay$y, lay$id)
  s <- sign(at[["a"]] - at[["c"]])
  expect_equal(sign(at[["z"]] - at[["x"]]), s)
  expect_equal(sign(at[["y"]] - at[["x"]]), s)
})

test_that("graph_loops() leaves no loops", {
  e <- data.frame(from = c("a", "b", "c", "c", "d"), to = c("b", "c", "a", "d", "b"))
  back <- graph_loops(letters[1:4], e)
  expect_equal(back, c(FALSE, FALSE, TRUE, FALSE, TRUE))
})

test_that("graph_boxes() measures nodes of every kind", {
  o <- list(
    ob_circle(ob_point(1:2, 0), radius = 1:2, id = c("a", "b")),
    ob_ellipse(a = 2, b = 1, id = "c"),
    ob_ellipse(a = 2, b = 1, angle = 90, id = "d"),
    ob_rectangle(ob_point(1, 1), width = 3, height = 2, id = "e"),
    ob_rectangle(width = 3, height = 2, angle = 90, id = "f"),
    ob_ngon(n = 3, radius = 1, angle = 90, id = "g")
  )
  b <- graph_boxes(ob_shape_list(o))
  expect_equal(b$id, letters[1:7])
  expect_equal(b$width, c(2, 4, 4, 2, 3, 2, sqrt(3)), tolerance = 1e-3)
  expect_equal(b$height, c(2, 4, 2, 4, 2, 3, 1.5), tolerance = 1e-3)
  # the center of a triangle is not that of its box
  expect_equal(b$y, c(0, 0, 0, 0, 1, 0, 0))
  expect_equal(b$box_y[7], 0.25, tolerance = 1e-3)
})

test_that("graph_crossings() counts crossings", {
  links <- expand.grid(from = c("a", "b", "c"), to = c("x", "y", "z"), stringsAsFactors = FALSE)
  pos <- c(a = 1, b = 2, c = 3, x = 1, y = 2, z = 3)
  rank <- c(a = 1, b = 1, c = 1, x = 2, y = 2, z = 2)
  # the complete graph of 3 and 3 has 9 however it is ordered
  expect_equal(graph_crossings(pos, rank, links), 9)
  expect_equal(graph_crossings(pos, rank, links[links$from == "a", ]), 0)
})

test_that("nodes keep a position of their own", {
  skip_on_cran()
  x <- ob_graph(med, nodes = data.frame(id = "M", x = 3, y = 5))
  expect_equal(unname(where_is(x, "M")), c(3, 5))
  expect_equal(x@nodes["M"]@center@y, 5)
})

# arrows ----

test_that("arrows join their nodes and go around the others", {
  skip_on_cran()
  expect_equal(names(edge_objects(dg)), paste(med$from, "->", med$to))
  expect_false(hits(dg))
  expect_false(hits(chart))
  # in a row, the arrow over the middle node bends
  row <- ob_graph(
    data.frame(from = c("a", "b", "a"), to = c("b", "c", "c")),
    nodes = data.frame(id = c("a", "b", "c"), x = c(0, 4, 8), y = 0)
  )
  expect_true(S7::S7_inherits(row@edges["a -> c"], ob_arc))
  expect_true(S7::S7_inherits(row@edges["a -> b"], ob_segment))
  expect_false(hits(row))
  # it starts and ends on the edges of its nodes
  ends <- edge_points(row@edges["a -> c"])
  ends <- ob_point(ends[c(1, nrow(ends)), 1], ends[c(1, nrow(ends)), 2])
  expect_equal(off_edge(ends[1], row@nodes["a"]), 0, tolerance = 1e-3)
  expect_equal(off_edge(ends[2], row@nodes["c"]), 0, tolerance = 1e-3)
})

test_that("graph_arc() is the arc that connect() draws", {
  a <- ob_point(0, 0)
  b <- ob_point(4, 2)
  for (k in c(0.4, -0.4, 1)) {
    arc <- connect(a, b, arc_bend = k)
    p <- graph_arc(c(0, 0), c(4, 2), k)
    expect_equal(
      distance(ob_point(p[, 1], p[, 2]), arc@center),
      rep(arc@radius, nrow(p))
    )
    expect_equal(p[c(1, 60), ], rbind(c(0, 0), c(4, 2)))
  }
})

test_that("graph_ends() finds where a line meets its nodes", {
  boxes <- data.frame(box_x = c(0, 10), box_y = 0, width = c(2, 4), height = 1)
  p <- graph_legs(rbind(c(0, 0), c(10, 0)), n = 7)
  expect_equal(graph_ends(p, boxes), rbind(c(1, 0), c(8, 0)))
  # on the ellipse, between the points of a curve
  p <- graph_ends(graph_arc(c(0, 0), c(10, 0), 0.6), boxes)
  r <- ((p[, 1] - boxes$box_x) / (boxes$width / 2))^2 + (p[, 2] / 0.5)^2
  expect_equal(r, c(1, 1), tolerance = 0.03)
  # nodes that overlap: the ends of the line
  p <- graph_legs(rbind(c(0, 0), c(0.2, 0)))
  boxes$box_x[2] <- 0.2
  expect_equal(graph_ends(p, boxes), rbind(c(0, 0), c(0.2, 0)))
})

test_that("the heads of curved arrows at one node are apart", {
  skip_on_cran()
  # two curved arrows and a straight one to d
  x <- ob_graph(data.frame(
    from = c("a", "b", "b", "c", "a"),
    to = c("b", "c", "d", "d", "d")
  ))
  heads <- do.call(rbind, lapply(
    edge_objects(x)[c("a -> d", "b -> d", "c -> d")],
    \(o) utils::tail(edge_points(o), 1)
  ))
  expect_gte(min(stats::dist(heads)), 0.3 - 0.01)
  expect_false(hits(x))
  # the straight arrow is still straight, and the longer curve bends more
  expect_true(S7::S7_inherits(x@edges["c -> d"], ob_segment))
  bend <- \(id) abs(x@recipes[[id]]$route$arc_bend)
  expect_gt(bend("a -> d"), bend("b -> d"))
  # a wider margin keeps them farther apart
  wide <- ob_graph(
    data.frame(from = c("a", "b", "b", "c", "a"), to = c("b", "c", "d", "d", "d")),
    margin = 0.3
  )
  heads <- do.call(rbind, lapply(
    edge_objects(wide)[c("a -> d", "b -> d")],
    \(o) utils::tail(edge_points(o), 1)
  ))
  expect_gte(min(stats::dist(heads)), 0.45 - 0.01)
})

test_that("two arrows between the same nodes bend apart", {
  skip_on_cran()
  x <- ob_graph(data.frame(from = c("a", "b"), to = c("b", "a")))
  y <- vapply(edge_objects(x), \(o) o@midpoint()@y, numeric(1))
  expect_equal(y[[1]], -y[[2]])
  expect_gt(abs(y[[1]]), 0.1)
})

test_that("a loop goes around the outside of a flowchart", {
  skip_on_cran()
  back <- edge_points(chart@edges["Revise -> Apply"])
  lay <- chart@layout
  expect_gt(max(abs(back[, 1])), max(abs(lay$x) + lay$width / 2))
  # legs are horizontal or vertical
  p <- chart@edges["Revise -> Apply"]@p[[1]]
  expect_true(all(pmin(abs(diff(p@x)), abs(diff(p@y))) < 1e-6))
  # layers side by side: the same, turned
  turned <- ob_graph(steps, direction = "right", route = "elbow")
  expect_false(hits(turned))
  p <- turned@edges["Revise -> Apply"]@p[[1]]
  expect_gt(max(abs(p@y)), max(abs(turned@layout$y) + turned@layout$height / 2))
})

test_that("elbow arrows do not run along the edge of a node they join", {
  skip_on_cran()
  # a node 2 wide and 1 high at 0, and one below it
  boxes <- data.frame(box_x = c(0, 1), box_y = c(0, -3), width = 2, height = 1, full_x = 1, full_y = 1)
  hv <- \(x) rbind(c(0, 0), c(x, 0), c(x, -3))
  expect_true(graph_hugs(hv(1), boxes, 0.2))
  expect_true(graph_hugs(hv(1.15), boxes, 0.2))
  expect_false(graph_hugs(hv(1.25), boxes, 0.2))
  # a diamond slopes away from the line
  diamond <- graph_boxes(ob_ellipse(ob_point(0, 0), a = 1, b = 0.5, m1 = 1, id = "d"))
  expect_equal(c(diamond$full_x, diamond$full_y), c(0.7, 0.7))
  expect_false(graph_hugs(hv(1), diamond, 0.2))
  oval <- graph_boxes(ob_ellipse(ob_point(0, 0), a = 1, b = 0.5, id = "o"))
  expect_true(graph_hugs(hv(1), oval, 0.2))
  triangle <- graph_boxes(ob_ngon(ob_point(0, 0), n = 3, radius = 1, angle = 90, id = "t"))
  expect_lt(triangle$full_x, 0.8)
  # farther inside, the arrow is straight and leaves from the bottom
  expect_false(graph_hugs(hv(0.8), boxes, 0.2))
  # through the middle of both, and along the edge of the second
  boxes$box_x <- 3
  boxes$box_x[1] <- 0
  expect_false(graph_hugs(rbind(c(0, 0), c(3, 0), c(3, -3)), boxes, 0.2))
  expect_true(graph_hugs(rbind(c(0, 0), c(2, 0), c(2, -3), c(3, -3)), boxes, 0.2))

  # under the edge, the arrow leaves from the bottom and turns
  start_of <- \(x) {
    g <- ob_graph(
      data.frame(from = "a", to = c("b", "c")),
      nodes = data.frame(id = c("a", "b", "c"), x = c(0, x, -4), y = c(0, -3, -3)),
      direction = "down",
      route = "elbow",
      node = redefault(ob_rectangle, width = 2, height = 1)
    )
    unname(g@edges["a -> b"]@p[[1]]@xy[1, ])
  }
  expect_equal(start_of(1.05), c(0, -0.5))
  expect_equal(start_of(0.8), c(0.8, -0.5))
  expect_equal(start_of(3), c(1, 0))
})

test_that("columns of the tables set labels, types, and styles", {
  skip_on_cran()
  x <- ob_graph(
    data.frame(from = "a", to = c("b", "c"), color = c("red", NA), label = c("yes", NA)),
    nodes = data.frame(id = c("a", "d"), label = c("Start", NA), fill = c("gold", NA))
  )
  expect_equal(x@edges["a -> b"]@color, "red")
  expect_equal(x@edges["a -> c"]@color, "black")
  expect_equal(x@edges["a -> b"]@label@label, "yes")
  expect_equal(x@nodes["a"]@fill, "gold")
  expect_equal(x@nodes["a"]@label@label, "Start")
  # a node only in `nodes`, and named by its id
  expect_equal(x@nodes["d"]@label@label, "d")
  expect_true(S7::S7_inherits(chart@nodes["Ok?"], ob_ellipse))
  expect_true(S7::S7_inherits(chart@nodes["Apply"], ob_rectangle))
  # a row with no `to` adds a node
  y <- ob_graph(data.frame(from = c("a", "z"), to = c("b", NA)))
  expect_equal(y@layout$id, c("a", "b", "z"))
  expect_length(y@recipes, 1)
})

test_that("vertex_radius rounds every elbow, also around the outside", {
  skip_on_cran()
  x <- ob_graph(
    steps,
    route = "elbow",
    edge = redefault(connect, vertex_radius = 0.2)
  )
  expect_gt(x@edges["Revise -> Apply"]@p[[1]]@length, 10)
})

# two-headed arrows ----

# a -> b -> c, with b <-> c beside it and a <-> c around
both <- ob_graph(data.frame(
  from = c("a", "b", "b", "a"),
  to = c("b", "c", "c", "c"),
  heads = c(1, NA, 2, 2)
))

test_that("two-headed arrows have a head at each end", {
  o <- edge_objects(both)
  expect_equal(names(o), c("a -> b", "b -> c", "b <-> c", "a <-> c"))
  expect_length(o[["a -> b"]]@arrow_fins, 0)
  expect_length(o[["b <-> c"]]@arrow_fins, 1)
  expect_equal(o[["b <-> c"]]@arrow_fins, o[["b <-> c"]]@arrow_head)
  # they curve, also beside the arrow between the same nodes
  expect_true(S7::S7_inherits(o[["b <-> c"]], ob_arc))
  expect_true(S7::S7_inherits(o[["b -> c"]], ob_segment))
  expect_false(hits(both))
})

test_that("two-headed arrows curve with elbows, and between opposite arrows", {
  skip_on_cran()
  x <- ob_graph(
    rbind(
      transform(steps[c("from", "to")], heads = 1),
      data.frame(from = "Review", to = "Revise", heads = 2)
    ),
    direction = "down",
    route = "elbow"
  )
  expect_true(S7::S7_inherits(x@edges["Review <-> Revise"], ob_arc))
  expect_false(hits(x))
  # a -> b, b -> a, and a <-> b are three different curves
  y <- ob_graph(data.frame(from = c("a", "b", "a"), to = c("b", "a", "b"), heads = c(1, 1, 2)))
  mid <- vapply(edge_objects(y), \(o) o@midpoint()@y, numeric(1))
  expect_gt(min(diff(sort(mid))), 0.3)
})

test_that("two-headed arrows do not put nodes in layers", {
  skip_on_cran()
  rank_of <- \(x) stats::setNames(x@layout$rank, x@layout$id)
  expect_equal(rank_of(both)[c("a", "b", "c")], c(a = 1L, b = 2L, c = 3L))
  # a node with no other arrows goes beside its partner, with room between
  x <- ob_graph(data.frame(from = c("a", "z"), to = c("b", "b"), heads = c(1, 2)))
  expect_equal(rank_of(x)[["z"]], rank_of(x)[["b"]])
  expect_equal(abs(where_is(x, "z")[["y"]] - where_is(x, "b")[["y"]]), 1.2 + 1.5)
  # two-headed arrows alone
  y <- ob_graph(data.frame(from = "a", to = "b", heads = 2))
  expect_equal(y@layout$rank, c(1L, 1L))
  expect_true(S7::S7_inherits(y@edges, ob_arc))
})

test_that("graph_line_crossings() counts the lines crossed", {
  p <- graph_legs(rbind(c(0, 0), c(10, 0)))
  up <- \(x) graph_legs(rbind(c(x, -1.03), c(x, 1)))
  none <- data.frame(box_x = numeric(), box_y = numeric(), width = numeric(), height = numeric())
  ways <- list(up(2.01), up(5.01), up(20), graph_legs(rbind(c(0, 1), c(10, 1))))
  expect_equal(graph_line_crossings(p, ways, none), 2)
  # not where it is inside its own nodes
  box <- data.frame(box_x = 2, box_y = 0, width = 2, height = 2)
  expect_equal(graph_line_crossings(p, ways, box), 1)
})

test_that("two-headed arrows are chosen, restyled, and moved like others", {
  skip_on_cran()
  color_of <- \(x) vapply(edge_objects(x), \(o) o@color, character(1), USE.NAMES = FALSE)
  red <- \(x) color_of(x) == "red"
  expect_equal(red(restyle(both, contains("<->"), color = "red")), c(FALSE, FALSE, TRUE, TRUE))
  # they point to both nodes, and start at neither
  expect_equal(red(restyle(both, paths_to("b"), color = "red")), c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(red(restyle(both, paths_from("b"), color = "red")), c(FALSE, TRUE, FALSE, FALSE))
  # a new head is used at both ends, and kept when a node moves
  head <- ggarrow::arrow_head_wings(offset = 30)
  x <- restyle(both, "b <-> c", arrow_head = head) |>
    nudge(y = 1, id = "c")
  o <- x@edges["b <-> c"]
  expect_equal(o@arrow_fins, o@arrow_head)
  expect_false(identical(o@arrow_fins, both@edges["b <-> c"]@arrow_fins))
  expect_length(restyle(both, "b <-> c", length_head = 3)@edges["b <-> c"]@length_fins, 1)
  expect_equal(names(omit(both, "a <-> c")@recipes), c("a -> b", "b -> c", "b <-> c"))
})

test_that("the heads of two-headed arrows are apart from others", {
  skip_on_cran()
  x <- ob_graph(data.frame(
    from = c("n2", "n1", "n2", "n1", "n1", "n4", "n3", "n1", "n2"),
    to = c("n6", "n5", "n4", "n2", "n3", "n5", "n5", "n4", "n5"),
    heads = c(1, 1, 1, 1, 1, 1, 2, 2, 2)
  ))
  o <- edge_objects(x)
  # the arrows that reach n5, which are all heads
  heads <- do.call(rbind, lapply(
    o[grepl("n5$", names(o))],
    \(o) utils::tail(edge_points(o), 1)
  ))
  expect_equal(nrow(heads), 4)
  expect_gte(min(stats::dist(heads)), 0.3 - 0.01)
})

test_that("a two-headed arrow between nodes that overlap is straight", {
  for (x in c(0, 0.5)) {
    y <- ob_graph(
      data.frame(from = "a", to = "b", heads = 2),
      nodes = data.frame(id = c("a", "b"), x = c(0, x), y = 0)
    )
    expect_true(S7::S7_inherits(y@edges, ob_segment))
  }
})

# moving ----

test_that("arrows follow a node that is moved", {
  skip_on_cran()
  to_edge <- function(x) {
    p <- edge_points(x@edges["M -> T"])
    off_edge(ob_point(p[1, 1], p[1, 2]), x@nodes["M"])
  }
  up <- nudge(dg, y = 2, id = "M")
  expect_equal(where_is(up, "M") - where_is(dg, "M"), c(x = 0, y = 2))
  expect_equal(to_edge(up), 0, tolerance = 1e-3)
  expect_equal(is.na(up@layout$rank), up@layout$id == "M")
  # the same with place(), and with @
  placed <- place(dg, "M", from = "S", where = "above", sep = 1)
  expect_equal(unname(where_is(placed, "M") - where_is(placed, "S")), c(0, 2.2))
  expect_equal(to_edge(placed), 0, tolerance = 1e-3)
  by_hand <- dg
  by_hand@nodes["M"]@center <- ob_point(0, 4)
  expect_equal(unname(where_is(by_hand, "M")), c(0, 4))
  expect_equal(to_edge(by_hand), 0, tolerance = 1e-3)
  # several shapes, in a list
  far <- nudge(chart, x = 3, id = "Revise")
  expect_equal(far@nodes["Revise"]@center@x, chart@nodes["Revise"]@center@x + 3)
  expect_equal(far@nodes["Revise"]@label@center@xy, far@nodes["Revise"]@center@xy)
  expect_false(hits(far))
  # all of them
  all <- nudge(dg, x = 1)
  expect_equal(all@layout$x, dg@layout$x + 1)
})

test_that("an arrow elsewhere bends around a node moved into its way", {
  skip_on_cran()
  x <- ob_graph(
    data.frame(from = c("a", "c"), to = c("b", NA)),
    nodes = data.frame(id = c("a", "b", "c"), x = c(0, 8, 4), y = c(0, 0, 5))
  )
  expect_true(S7::S7_inherits(x@edges, ob_segment))
  y <- nudge(x, y = -5, id = "c")
  expect_true(S7::S7_inherits(y@edges, ob_arc))
  expect_false(hits(y))
  # and is straight again when it is gone
  expect_true(S7::S7_inherits(omit(y, "c")@edges, ob_segment))
})

test_that("a node that changes size redraws its arrows", {
  x <- restyle(dg, "M", a = 2)
  p <- edge_points(x@edges["M -> T"])
  expect_equal(off_edge(ob_point(p[1, 1], p[1, 2]), x@nodes["M"]), 0, tolerance = 1e-3)
  expect_equal(x@layout$width[x@layout$id == "M"], 4)
})

test_that("styles are kept when arrows are redrawn", {
  skip_on_cran()
  x <- dg
  x@edges["M -> T"]@linetype <- "dashed"
  x <- restyle(x, "M -> A", color = "red") |>
    nudge(y = 1, id = "M")
  expect_equal(x@edges["M -> T"]@linetype, "dashed")
  expect_equal(x@edges["M -> A"]@color, "red")
  # restyle() keeps other styles, and replaces its own
  x <- restyle(x, "M -> T", color = "blue")
  expect_equal(x@edges["M -> T"]@linetype, "dashed")
  expect_equal(x@edges["M -> T"]@color, "blue")
  expect_equal(restyle(x, "M -> T", linetype = "solid")@edges["M -> T"]@linetype, "solid")
})

# restyle and omit ----

test_that("restyle() chooses nodes, arrows, and labels", {
  skip_on_cran()
  x <- restyle(dg, c("M", "M -> T"), color = c("red", "blue"))
  expect_equal(x@nodes["M"]@color, "red")
  expect_equal(x@edges["M -> T"]@color, "blue")
  x <- restyle(dg, "nodes", fill = c("red", "gold", "blue", "gray"))
  expect_equal(x@nodes@fill, c("red", "gold", "blue", "gray"))
  color_of <- \(x) vapply(edge_objects(x), \(o) o@color, character(1), USE.NAMES = FALSE)
  is_red <- \(x) color_of(x) == "red"
  expect_equal(is_red(restyle(dg, "edges", color = "red")), rep(TRUE, 5))
  expect_equal(is_red(restyle(dg, paths_from("M"), color = "red")), med$from == "M")
  expect_equal(is_red(restyle(dg, paths_to("A"), color = "red")), med$to == "A")
  expect_equal(is_red(restyle(dg, ends_with("-> A"), color = "red")), med$to == "A")
  # labels, and their text
  x <- restyle(dg, "node labels", color = "red", label = toupper)
  expect_equal(x@nodes["T"]@label@color, "red")
  x <- restyle(dg, "M", label = "Motivation")
  expect_equal(x@nodes["M"]@label@label, "Motivation")
  x <- restyle(chart, "edge labels", size = 20) |>
    restyle("Ok? -> Review label", label = "Fine") |>
    nudge(y = 1, id = "Ok?")
  expect_equal(x@edges["Ok? -> Review"]@label@label, "Fine")
  expect_equal(x@edges["Ok? -> Review"]@label@size, 20)
  expect_equal(x@edges["Ok? -> Revise"]@label@label, "No")
  x <- restyle(dg, "M -> T", label = "a")
  expect_equal(x@edges["M -> T"]@label@label, "a")
})

test_that("the ends and the bend of an arrow can be set", {
  x <- restyle(dg, "M -> A", from = "north", arc_bend = -0.5) |>
    nudge(y = 1, id = "M")
  o <- x@edges["M -> A"]
  expect_true(S7::S7_inherits(o, ob_arc))
  p <- edge_points(o)
  expect_equal(unname(p[1, ]), c(x@nodes["M"]@north@xy), tolerance = 1e-6)
})

test_that("omit() removes arrows, and nodes with their arrows", {
  x <- omit(dg, "M -> A")
  expect_equal(names(edge_objects(x)), setdiff(names(edge_objects(dg)), "M -> A"))
  x <- omit(dg, "S")
  expect_equal(x@layout$id, setdiff(dg@layout$id, "S"))
  expect_equal(x@nodes@id, x@layout$id)
  expect_equal(names(edge_objects(x)), c("M -> T", "M -> A", "T -> A"))
  expect_null(omit(dg, "edges")@edges)
  expect_error(omit(dg, "nodes"), "at least one node")
})

test_that("omit() removes the labels of arrows and keeps the arrows", {
  skip_on_cran()
  x <- ob_graph(data.frame(from = c("a", "b"), to = c("b", "c"), label = c("one", "two")))
  has_label <- \(d) vapply(edge_objects(d), \(o) S7::S7_inherits(o@label, ob_label), logical(1))
  expect_equal(unname(has_label(x)), c(TRUE, TRUE))
  one <- omit(x, "a -> b label")
  expect_equal(has_label(one), c("a -> b" = FALSE, "b -> c" = TRUE))
  # it stays removed when the arrows are redrawn
  expect_equal(has_label(nudge(one, y = 1, id = "a")), has_label(one))
  expect_equal(unname(has_label(omit(x, "edge labels"))), c(FALSE, FALSE))
  expect_error(omit(x, "a label"), "labels of nodes")
})

# drawing and printing ----

test_that("graphs are added to plots and printed", {
  skip_on_cran()
  p <- ggdiagram() + dg
  x <- unlist(lapply(seq_along(p$layers), \(i) ggplot2::layer_data(p, i)$x))
  expect_equal(range(x), c(-1.4, 14.3), tolerance = 1e-3)
  expect_output(print(dg), "nodes: 4")
  expect_output(print(dg), "edges: 5")
  expect_output(str(dg), "<ob_ellipse> of 4")
  expect_output(str(omit(dg, "edges")), "edges : NULL")
})

# errors ----

test_that("wrong tables and choices give errors that say what is wrong", {
  skip_on_cran()
  expect_error(ob_graph(data.frame(a = 1)), "from.*to")
  expect_error(ob_graph(1), "data frame")
  expect_error(ob_graph(med, nodes = data.frame(name = "M")), "id")
  expect_error(ob_graph(rbind(med, med)), "more than once")
  expect_error(ob_graph(data.frame(from = NA, to = "a")), "missing")
  expect_error(ob_graph(data.frame(from = "a", to = "b", heads = 3)), "must be 1 or 2")
  # the same arrow, whichever node comes first
  expect_error(
    ob_graph(data.frame(from = c("a", "b"), to = c("b", "a"), heads = 2)),
    "more than once"
  )
  expect_error(ob_graph(med, nodes = data.frame(id = c("M", "M"))), "once")
  expect_error(ob_graph(med, nodes = data.frame(id = "M", x = 1)), "both")
  expect_error(ob_graph(med, nodes = data.frame(id = "M", type = "z")), "not \"z\"")
  expect_error(ob_graph(med, node = ob_label), "could not make")
  expect_error(ob_graph(med, node_sep = -1), "at least 0")
  expect_error(restyle(dg, "z", color = "red"), "no parts named")
  expect_error(restyle(dg, paths_from("z"), color = "red"), "no nodes named")
  expect_error(restyle(dg, "M", center = ob_point()), "place")
  expect_error(restyle(dg, "M", sides = 3), "cannot be set")
  expect_error(place(dg, "z", from = "M"), "names of nodes")
  expect_error(dg@nodes <- dg@nodes[1:2], "keep their")
  expect_error(restyle(ob_circle(), "a"), "ob_graph")
})

# graphs from dagitty and ggdag ----

test_that("a dagitty graph gives nodes, arrows, and roles", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  dag <- dagitty::dagitty('dag{
    X [exposure] Y [outcome] U [latent] Z [adjusted]
    X -> M -> Y ; X <- U -> Y ; Z <-> Y ; "Study time" -> X ; alone
  }')
  tab <- graph_from_dag(dag, NULL, c("other", "exposure", "outcome", "adjusted"))
  expect_setequal(
    graph_edge_ids(tab$edges),
    c("X -> M", "M -> Y", "U -> X", "U -> Y", "Y <-> Z", "Study time -> X")
  )
  n <- split(tab$nodes, tab$nodes$id)
  expect_identical(n$X$type, "exposure")
  expect_identical(n$Y$type, "outcome")
  expect_identical(n$Z$type, "adjusted")
  expect_identical(n$M$type, NA_character_)
  expect_identical(n$U$linetype, "dashed")
  expect_identical(n$X$linetype, NA_character_)
  x <- ob_graph(dag)
  expect_setequal(x@layout$id, names(dag))
  expect_s3_class(ggplot2::ggplot_build(ggdiagram() + x), "ggplot2::ggplot_built")
  expect_true(S7::S7_inherits(x@nodes["Z"], ob_rectangle))
  expect_identical(x@nodes["U"]@linetype, "dashed")
  expect_identical(x@nodes["X"]@fill, "#DEEFEC")
  # an ordinary ob_graph
  moved <- nudge(x, y = 1, id = "X")
  expect_equal(moved@nodes["X"]@center@y, x@nodes["X"]@center@y + 1)
})

test_that("graphs with one node, loops, or no nodes are read", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  one <- ob_graph(dagitty::dagitty("dag{a}"))
  expect_identical(one@layout$id, "a")
  expect_null(one@edges)
  loop <- ob_graph(dagitty::dagitty("digraph{a -> b -> c -> a}"))
  expect_length(loop@recipes, 3)
  expect_error(ob_graph(dagitty::dagitty("dag{}")), "no nodes")
})

test_that("node functions and tables win over the graph", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  dag <- dagitty::dagitty("dag{ X [exposure] U [latent] X -> Y ; U -> Y }")
  # one function for all: the roles are not shown
  x <- ob_graph(dag, node = redefault(ob_circle, radius = 0.6))
  expect_true(S7::S7_inherits(x@nodes, ob_circle))
  # functions for some roles; the others use the first
  x <- ob_graph(
    dag,
    nodes = data.frame(id = c("U", "Y"), label = c("Cause", NA), linetype = c("dotted", NA)),
    node = list(plain = ob_circle, exposure = ob_rectangle)
  )
  expect_true(S7::S7_inherits(x@nodes["X"], ob_rectangle))
  expect_true(S7::S7_inherits(x@nodes["Y"], ob_circle))
  expect_identical(x@nodes["U"]@linetype, "dotted")
  expect_identical(x@nodes["U"]@label@label, "Cause")
  expect_identical(x@nodes["Y"]@label@label, "Y")
})

test_that("positions of a graph are stretched until nodes are apart", {
  skip_on_cran()
  skip_if_not_installed("dagitty")
  dag <- dagitty::dagitty('dag{
    X [pos="0,0"] Y [pos="2,0"] M [pos="1,0"] U [pos="1,-1"]
    X -> M -> Y ; X <- U -> Y
  }')
  l <- ob_graph(dag, positions = "dag")@layout
  l <- split(l, l$id)
  # neighbors are node_sep apart (each is 2.8 wide)
  expect_equal(l$M$x - l$X$x, 2.8 + 0.75)
  expect_equal(l$Y$x - l$M$x, 2.8 + 0.75)
  # both directions are stretched alike, and y runs down in dagitty
  expect_equal(l$U$y - l$M$y, 2.8 + 0.75)
  expect_equal(l$U$x, l$M$x)
  # a position in the table of nodes wins
  own <- ob_graph(dag, data.frame(id = "U", x = 9, y = 9), positions = "dag")
  expect_equal(unlist(own@layout[own@layout$id == "U", c("x", "y")]), c(x = 9, y = 9))
})

test_that("ggdag graphs give labels, positions, and adjusted variables", {
  skip_if_not_installed("ggdag")
  skip_on_cran()
  g <- ggdag::dagify(
    y ~ x + z,
    x ~ z,
    x ~~ w,
    exposure = "x",
    outcome = "y",
    latent = "z",
    labels = c(x = "Smoking", y = "Cancer", z = "Genes", w = "Stress"),
    coords = list(x = c(x = 0, y = 2, z = 1, w = 0), y = c(x = 0, y = 0, z = 1, w = 1))
  )
  tidy <- ggdag::tidy_dagitty(g)
  from_g <- ob_graph(g)
  from_tidy <- ob_graph(tidy)
  expect_setequal(names(from_g@recipes), names(from_tidy@recipes))
  expect_identical(from_g@nodes["x"]@label@label, "Smoking")
  expect_identical(from_tidy@nodes["x"]@label@label, "Smoking")
  # y runs up in ggdag
  l <- ob_graph(tidy, positions = "dag")@layout
  expect_gt(l$y[l$id == "z"], l$y[l$id == "x"])
  # a latent variable can be adjusted
  z <- ob_graph(ggdag::control_for(tidy, "z"))@nodes["z"]
  expect_true(S7::S7_inherits(z, ob_rectangle))
  expect_identical(z@linetype, "dashed")
  # a graph repeated for two adjustment sets, {a} and {b}, is drawn once
  two <- ggdag::dagify(y ~ x + b, b ~ a, x ~ a, exposure = "x", outcome = "y") |>
    ggdag::tidy_dagitty() |>
    ggdag::dag_adjustment_sets() |>
    ob_graph()
  expect_length(two@recipes, 4)
  expect_identical(sum(two@layout$id %in% c("a", "b")), 2L)
})

test_that("graphs that cannot be drawn give errors that say why", {
  skip_if_not_installed("dagitty")
  dag <- dagitty::dagitty("dag{a -> b}")
  expect_error(ob_graph(dagitty::dagitty("pdag{a -- b}")), "arrowhead.*--")
  expect_error(ob_graph(dagitty::dagitty("pag{a @-> b}")), "arrowhead")
  expect_error(ob_graph(dag, positions = "dag"), "no position for")
  expect_error(ob_graph(dag, nodes = data.frame(id = "z")), "no node named")
  expect_error(ob_graph(dag, nodes = data.frame(name = "a")), "id")
  expect_error(ob_graph(dag, nodes = data.frame(id = c("a", "a"))), "once")
  same <- dagitty::dagitty('dag{a [pos="0,0"] b [pos="0,0"] a -> b}')
  expect_error(ob_graph(same, positions = "dag"), "same position")
  expect_error(ob_graph(med, positions = "dag"), "dagitty or ggdag")
})

# arrows from a node to itself ----

test_that("an arrow from a node to itself is a loop on the node's edge", {
  skip_on_cran()
  dg <- ob_graph(data.frame(from = c("a", "b"), to = c("b", "b")))
  expect_equal(names(dg@recipes), c("a -> b", "b -> b"))
  o <- dg@edges["b -> b"]
  expect_s7_class(o, ob_arc)
  b <- dg@nodes["b"]
  ends <- bind(c(o@point_at(o@start), o@point_at(o@end)))
  # both ends are on the ellipse, and the rest is outside it
  expect_equal(((ends@x - b@center@x) / 1.4)^2 + (ends@y / 0.6)^2, c(1, 1), tolerance = 1e-5)
  expect_equal(inside(midpoint(o), b), -1)
  # above, beside the direction of the arrows
  expect_gt(midpoint(o)@y, 0.6)
  # it does not change the layout
  expect_equal(dg@layout, ob_graph(data.frame(from = "a", to = "b"))@layout)
  # a node alone
  expect_s7_class(ob_graph(data.frame(from = "a", to = "a"))@edges, ob_arc)
})

test_that("loops with elbow arrows have square corners", {
  skip_on_cran()
  dg <- ob_graph(
    data.frame(from = c("a", "b"), to = c("b", "b")),
    node = redefault(ob_rectangle, width = 3, height = 1),
    direction = "down",
    route = "elbow"
  )
  p <- dg@edges["b -> b"]@p[[1]]
  expect_equal(p@length, 4)
  b <- dg@nodes["b"]
  # on the right side: out, along, and back
  expect_equal(p@x - b@center@x, c(1.5, 2.25, 2.25, 1.5), tolerance = 1e-5)
  expect_equal(abs(p@y - b@center@y), rep(0.25, 4), tolerance = 1e-5)
  # rounded corners, as for the other arrows
  round <- ob_graph(
    data.frame(from = c("a", "b"), to = c("b", "b")),
    edge = redefault(connect, vertex_radius = 0.1),
    route = "elbow"
  )
  expect_gt(round@edges["b -> b"]@p[[1]]@length, 4)
})

test_that("loops keep clear of other nodes, arrows, and loops", {
  skip_on_cran()
  # b is between a and c, which its loop must miss
  e <- data.frame(from = c("z", "z", "z", "b"), to = c("a", "b", "c", "b"))
  for (route in c("direct", "elbow")) {
    dg <- ob_graph(e, route = route)
    boxes <- graph_boxes(dg@nodes)
    way <- graph_loop_way(boxes[boxes$id == "b", ], dg@recipes[["b -> b"]]$route$loop, route)
    expect_false(any(graph_inside(way, boxes[boxes$id != "b", ])))
  }
  # one-headed and two-headed loops take different sides
  dg <- ob_graph(data.frame(from = "a", to = "a", heads = 1:2))
  expect_equal(names(dg@recipes), c("a -> a", "a <-> a"))
  sides <- vapply(dg@recipes, \(r) r$route$loop[1], numeric(1))
  expect_true(sides[1] != sides[2])
  expect_gt(length(dg@edges["a <-> a"]@arrow_fins), 0)
})

test_that("the side, label, and style of a loop can be set", {
  skip_on_cran()
  e <- data.frame(from = c("a", "a"), to = c("b", "a"), label = c(NA, "again"))
  dg <- ob_graph(e)
  o <- dg@edges["a -> a"]
  expect_equal(o@label@label, "again")
  # the label lies above the top of the loop
  expect_equal(o@label@center@xy, midpoint(o)@xy, tolerance = 1e-5)
  expect_equal(o@label@vjust, 0, tolerance = 0.2)

  below <- restyle(dg, "a -> a", where = "below", color = "red")
  o <- below@edges["a -> a"]
  expect_lt(midpoint(o)@y, -0.6)
  expect_equal(as.character(o@color), "red")
  expect_equal(o@label@label, "again")
  # on a side with an arrow, beside the arrow
  right <- restyle(dg, "a -> a", where = "right")
  expect_true(abs(right@edges["a -> a"]@center@y) > 0.2)
  # as a column, only for the loop
  e$where <- c(NA, "below")
  expect_equal(ob_graph(e)@edges["a -> a"]@center@xy, o@center@xy)
  expect_error(restyle(dg, "a -> a", where = "nowhere"), "one direction")

  # follows its node, and keeps its style
  moved <- nudge(below, x = 1, y = -3, id = "a")
  expect_equal(
    moved@edges["a -> a"]@center@xy - o@center@xy,
    cbind(x = 1, y = -3),
    ignore_attr = TRUE
  )
  expect_equal(as.character(moved@edges["a -> a"]@color), "red")
  expect_length(omit(dg, paths_from("a"))@recipes, 0)
  expect_equal(names(omit(dg, "a -> a")@recipes), "a -> b")
})

# labels of arrows ----

test_that("labels stay in the middle when nothing is in the way", {
  e <- data.frame(from = c("a", "b"), to = c("b", "c"), label = c("x", "y"))
  dg <- ob_graph(e)
  expect_equal(vapply(dg@recipes, \(r) r$position, 1), c("a -> b" = 0.5, "b -> c" = 0.5))
  expect_equal(dg@edges@label@center@xy, midpoint(dg@edges)@xy)
})

test_that("labels slide along their arrows, off crossings", {
  skip_on_cran()
  # a -> d and b -> c cross in the middle
  nodes <- data.frame(id = letters[1:4], x = c(0, 0, 6, 6), y = c(3, 0, 3, 0))
  e <- data.frame(from = c("a", "b"), to = c("d", "c"), label = c("one", "two"))
  dg <- ob_graph(e, nodes)
  at <- dg@edges@label@center
  expect_true(all(abs(at@x - 3) > 0.3))
  # still on their arrows
  expect_equal(at@y, c(3 - at@x[1] / 2, at@x[2] / 2), tolerance = 1e-5)
  # an arrow with no label is kept clear of, too
  e$label[2] <- NA
  expect_gt(abs(ob_graph(e, nodes)@edges["a -> d"]@label@center@x - 3), 0.3)

  # a position set by hand stays
  set <- restyle(dg, "a -> d label", position = 0.5)
  expect_equal(set@edges["a -> d"]@label@center@xy, cbind(x = 3, y = 1.5), ignore_attr = TRUE)
  # with the other arrow gone, the label goes back to the middle
  expect_equal(omit(dg, "b -> c")@recipes[["a -> d"]]$position, 0.5)
  # and an arrow bent by hand is known where it goes
  bent <- restyle(dg, "b -> c", arc_bend = 1)
  expect_equal(bent@recipes[["a -> d"]]$position, 0.5)
})

test_that("a label that slides on a curved arrow is on the curve", {
  skip_on_cran()
  nodes <- data.frame(id = letters[1:4], x = c(0, 0, 6, 6), y = c(3, 0, 3, 0))
  e <- data.frame(from = c("a", "b"), to = c("d", "c"), label = c("one", NA), heads = c(2, 1))
  o <- ob_graph(e, nodes)@edges["a <-> d"]
  expect_s7_class(o, ob_arc)
  from_center <- o@label@center - o@center
  expect_equal(from_center@r, o@radius, tolerance = 1e-5)
})

test_that("graph_label_positions() leaves loops and unknown ways alone", {
  boxes <- data.frame(
    id = c("a", "b"), x = c(0, 6), y = 0, width = 2, height = 1,
    box_x = c(0, 6), box_y = 0
  )
  ways <- list(graph_arc(c(0, 0), c(6, 0), 0), NULL)
  expect_equal(
    graph_label_positions(boxes, c("a", "b"), c("b", "a"), ways, c("x", "y"), c(NA, NA)),
    c(0.5, 0.5)
  )
  expect_equal(
    graph_label_positions(boxes, c("a", "b"), c("b", "a"), ways, c("x", "y"), c(0.2, NA)),
    c(0.2, 0.5)
  )
  expect_equal(along_line(cbind(c(0, 1, 1), c(0, 0, 3)), c(0, 0.5, 1)), cbind(c(0, 1, 1), c(0, 1, 3)))
})

# The same rules for graphs and path diagrams ----

# each of these does the same to a graph and to a path diagram of a -> b,
# b -> c, and a -> c
same_diagrams <- \() list(
  graph = list(
    dg = ob_graph(data.frame(
      from = c("a", "b", "a"),
      to = c("b", "c", "c"),
      label = c("p", "q", "r")
    )),
    part = "edges",
    nodes = "nodes",
    ids = c("a -> b", "b -> c", "a -> c")
  ),
  path = list(
    dg = ob_path_diagram("b ~ 1*a\nc ~ 2*b + 3*a", residuals = "none") |>
      restyle(c("b ~ a", "c ~ b", "c ~ a"), label = c("p", "q", "r")),
    part = "paths",
    nodes = "observed",
    ids = c("b ~ a", "c ~ b", "c ~ a")
  )
)
part_of <- \(dg, part, id) Filter(\(o) o@id == id, part_objects(S7::prop(dg, part)))[[1]]
set_part <- function(dg, part, id, f) {
  objects <- S7::prop(dg, part)
  objects[id] <- f(objects[id])
  S7::prop(dg, part) <- objects
  dg
}

test_that("styles set with @ are kept when connectors are redrawn", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  for (d in same_diagrams()) {
    id <- d$ids[1]
    arrow <- \(dg) part_of(dg, d$part, id)
    red <- set_part(d$dg, d$part, id, \(o) {
      o@color <- "red"
      o@label@color <- "blue"
      o@label@label <- "new"
      o
    })
    look <- \(dg) {
      o <- arrow(dg)
      c(o@color, o@label@color, o@label@label)
    }
    moved <- nudge(red, 0, 1, id = "b")
    expect_equal(look(moved), c("red", "blue", "new"))
    expect_equal(look(nudge(moved, 1, 0, id = "a")), c("red", "blue", "new"))
    expect_equal(look(omit(moved, d$ids[3])), c("red", "blue", "new"))
    expect_equal(look(restyle(red, id, linewidth = 2)), c("red", "blue", "new"))
    # the others do not take them on
    expect_equal(part_of(moved, d$part, d$ids[2])@color, "black")
    # whichever was set last wins
    green <- restyle(red, id, color = "green")
    expect_equal(look(green)[1], "green")
    expect_equal(look(nudge(green, 0, 1, id = "b"))[1], "green")
    expect_equal(look(restyle(red, id, style = ob_style(color = "green")))[1], "green")
    expect_equal(look(restyle(red, paste(id, "label"), color = "green"))[2], "green")
    again <- set_part(green, d$part, id, \(o) {
      o@color <- "red"
      o
    })
    expect_equal(look(nudge(again, 0, 1, id = "b"))[1], "red")
    # a label that is taken away
    bare <- set_part(d$dg, d$part, id, \(o) {
      o@label <- character(0)
      o
    })
    expect_true(is.na(connector_look(arrow(nudge(bare, 0, 1, id = "b")))$text))
  }
})

test_that("restyle() takes the same labels for graphs and path diagrams", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  for (d in same_diagrams()) {
    text <- \(dg, id = d$ids[1]) part_of(dg, d$part, id)@label@label
    node_text <- \(dg) part_of(dg, d$nodes, "b")@label@label
    for (id in c(d$ids[1], paste(d$ids[1], "label"))) {
      expect_equal(text(restyle(d$dg, id, label = "z")), "z")
      expect_equal(text(restyle(d$dg, id, label = toupper)), "P")
      expect_equal(text(restyle(d$dg, id, label = ~ paste0(.x, "!"))), "p!")
      # NA keeps the text
      expect_equal(text(restyle(d$dg, id, label = NA)), "p")
    }
    for (id in c("b", "b label")) {
      expect_equal(node_text(restyle(d$dg, id, label = toupper)), "B")
      expect_equal(node_text(restyle(d$dg, id, label = NA)), "b")
    }
    # a function is given all the labels at once
    all <- restyle(d$dg, d$part, label = \(x) paste0(x, length(x)))
    expect_equal(vapply(d$ids, \(id) text(all, id), "", USE.NAMES = FALSE), c("p3", "q3", "r3"))
    some <- restyle(d$dg, d$part, label = c("x", NA, "z"))
    expect_equal(vapply(d$ids, \(id) text(some, id), "", USE.NAMES = FALSE), c("x", "q", "z"))
    # the text of a label object can be changed, and its style stays
    own <- restyle(d$dg, d$ids[1], label = ob_label("z", color = "blue")) |>
      restyle(paste(d$ids[1], "label"), label = "w")
    expect_equal(text(own), "w")
    expect_equal(part_of(own, d$part, d$ids[1])@label@color, "blue")
    expect_error(restyle(d$dg, d$part, label = c("x", "y")), "length 1, or one for each")
  }
})

test_that("nothing is taken for a change by hand when there is none", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  model <- "F =~ .7*x1 + .8*x2\nG =~ .7*y1 + .8*y2\nG ~ .4*F\nx1 ~~ .2*x2"
  by_hand <- \(dg) unlist(lapply(dg@recipes, \(r) lapply(r$by_hand, names)))
  diagrams <- c(
    lapply(same_diagrams(), \(d) d$dg),
    lapply(c("variance", "error"), \(r) ob_path_diagram(model, residuals = r))
  )
  for (dg in diagrams) {
    id <- dg@layout$id[1]
    moved <- nudge(nudge(dg, 0.5, 0.5, id = id), 0.5, 0, id = id)
    expect_length(by_hand(moved), 0)
  }
})
