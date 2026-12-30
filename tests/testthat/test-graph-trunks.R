# arrows such as "a>b"
arrows <- function(..., label = NULL) {
  ends <- do.call(rbind, strsplit(c(...), ">"))
  d <- data.frame(from = ends[, 1], to = ends[, 2])
  d$label <- label
  d
}
trunk_graph <- function(edges, ..., direction = "down", trunk = TRUE) {
  ob_graph(
    edges,
    ...,
    direction = direction,
    route = "elbow",
    node = redefault(ob_rectangle, width = 2, height = 1),
    node_sep = 1,
    layer_sep = 2,
    trunk = trunk
  )
}
corners_of <- function(g, id) unname(g@edges[id]@p[[1]]@xy)
last_row <- function(m) m[nrow(m), ]
has_head <- function(g, id) {
  h <- unclass(g@edges[id]@arrow_head)
  while (is.list(h)) h <- unclass(h[[1]])
  any(h[, 1] != 0)
}

test_that("the arrows of a node share a line that branches", {
  skip_on_cran()
  g <- trunk_graph(arrows("a>b", "a>c", "a>d", "b>e", "b>f"))
  # with `a` at 0
  g <- nudge(g, x = -g@nodes["a"]@center@x, id = "nodes")
  # layers are 3 apart, so bars are halfway between edges 2 apart
  expect_equal(corners_of(g, "a -> b"), cbind(c(0, -3, -3), c(-1.5, -1.5, -2.5)))
  expect_equal(corners_of(g, "a -> c"), cbind(c(0, 0), c(-0.5, -2.5)))
  expect_equal(corners_of(g, "a -> d"), cbind(c(0, 3, 3), c(-1.5, -1.5, -2.5)))
  # each parent has a trunk of its own
  expect_equal(corners_of(g, "b -> f")[1, ], c(-3, -4.5))
  expect_equal(corners_of(g, "b -> e")[1:2, ], cbind(c(-3, -3), c(-3.5, -4.5)))
  # the same as connect() draws
  s <- connect(g@nodes["a"], g@nodes[c("b", "c", "d")], route = "vhv", trunk = TRUE)
  expect_equal(corners_of(g, "a -> d"), unname(s@p[[3]]@xy))
  # in every direction
  up <- trunk_graph(arrows("a>b", "a>c", "a>d"), direction = "up")
  expect_equal(corners_of(up, "a -> b"), cbind(c(0, -3, -3), c(1.5, 1.5, 2.5)))
  for (way in c("left", "right")) {
    side <- trunk_graph(arrows("a>b", "a>c", "a>d"), direction = way)
    s <- if (way == "left") -1 else 1
    # shapes 2 wide, 2 apart
    expect_equal(corners_of(side, "a -> b"), cbind(s * c(2, 2, 3), c(0, 2, 2)))
  }
})

test_that("arrows that are the only ones of their nodes merge", {
  skip_on_cran()
  g <- trunk_graph(arrows("a>b", "a>c", "a>d", "b>e", "c>e", "d>e"))
  ids <- c("b -> e", "c -> e", "d -> e")
  expect_equal(purrr::map_lgl(ids, \(i) has_head(g, i)), c(FALSE, TRUE, FALSE))
  expect_equal(last_row(corners_of(g, "b -> e")), c(0, -4.5))
  expect_equal(last_row(corners_of(g, "c -> e")), c(0, -5.5))
  # they can be drawn
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + g))
})

test_that("a node that several trunks reach has a head for each", {
  skip_on_cran()
  g <- trunk_graph(arrows("a>c", "a>d", "b>d", "b>e"))
  d <- g@nodes["d"]@center@x
  # the one from the left is on the left
  expect_equal(last_row(corners_of(g, "a -> d")), c(d - 0.5, -2.5))
  expect_equal(last_row(corners_of(g, "b -> d")), c(d + 0.5, -2.5))
  expect_true(has_head(g, "a -> d") && has_head(g, "b -> d"))
  # crossbars that do not meet are at the same place
  expect_equal(corners_of(g, "a -> d")[1, 2], corners_of(g, "b -> d")[1, 2])
  # those that would run into each other are not
  g <- trunk_graph(arrows("a>x", "a>y", "a>z", "b>x", "b>y", "b>z"))
  bars <- purrr::map_dbl(c("a -> x", "b -> x"), \(i) {
    m <- corners_of(g, i)
    m[nrow(m) - 1, 2]
  })
  expect_equal(sort(bars), -0.5 - c(4, 2) / 3)
})

test_that("graph_ports() keeps trunks in order", {
  expect_equal(graph_ports(c(3, -3), 2), c(0.5, -0.5))
  expect_equal(graph_ports(c(-9, 3, 5), 3), c(-1, 0, 1))
  # one from straight across keeps the middle
  expect_equal(graph_ports(c(0, 2), 3), c(0, 1))
  expect_equal(graph_ports(c(0, 2, 4, -1), 3), c(0, 0.5, 1, -0.5))
})

test_that("graph_bar_levels() puts no line along another", {
  net <- \(tops, bottoms) list(tops = tops, bottoms = bottoms, span = range(tops, bottoms))
  # one ends where the other starts: the second must turn first
  a <- net(0, c(-2, 3))
  b <- net(3, c(1, 5))
  expect_equal(graph_bar_levels(list(a, b), 0.2), c(2, 1))
  expect_equal(graph_bar_levels(list(b, a), 0.2), c(1, 2))
  # apart, both are first
  expect_equal(graph_bar_levels(list(net(0, c(-1, 1)), net(5, c(4, 6))), 0.2), c(1, 1))
})

test_that("arrows that skip a layer or run backward have their own lines", {
  skip_on_cran()
  g <- trunk_graph(arrows("a>b", "a>c", "b>d", "c>d", "a>d", "d>a"))
  boxes <- graph_boxes(g@nodes)
  for (id in c("a -> d", "d -> a")) {
    m <- corners_of(g, id)
    # they leave and reach the sides
    expect_equal(m[1, 2], m[2, 2])
    expect_equal(m[nrow(m) - 1, 2], m[nrow(m), 2])
    expect_true(has_head(g, id))
    expect_null(g@recipes[[id]]$route$trunk)
    expect_false(any(graph_inside(graph_legs(m), boxes, -0.01)))
  }
  # an arrow with an end of its own is in no trunk
  g <- restyle(trunk_graph(arrows("a>b", "a>c", "a>d")), "a -> c", from = "east")
  expect_null(g@recipes[["a -> c"]]$route$trunk)
  expect_equal(nrow(corners_of(g, "a -> b")), 4)
})

test_that("trunks follow nodes that are moved, removed, and restyled", {
  skip_on_cran()
  g <- trunk_graph(arrows("a>b", "a>c", "a>d"))
  moved <- nudge(g, x = 1, id = "a")
  expect_equal(corners_of(moved, "a -> b")[, 1], c(0, -3, -3))
  expect_equal(corners_of(moved, "a -> c")[1, ], c(1, -0.5))
  # without the arrow that had the stem, another has it
  less <- omit(g, "c")
  expect_equal(corners_of(less, "a -> b")[1, ], c(0, -0.5))
  # styles stay with their arrows
  red <- restyle(g, "a -> b", color = "red") |> nudge(y = 1, id = "a")
  expect_equal(red@edges["a -> b"]@color, "red")
  expect_equal(corners_of(red, "a -> b")[1, ], c(0, -1))
  expect_false(identical(red@edges["a -> c"]@color, "red"))
  # an arrow that would run through a node moved into its way goes around it
  way <- nudge(g, x = -6, y = 1.5, id = "d")
  boxes <- graph_boxes(way@nodes)
  m <- corners_of(way, "a -> b")
  expect_false(any(graph_inside(graph_legs(m), boxes[boxes$id == "d", ])))
})

test_that("labels are on the arrows' own legs, with room for them", {
  skip_on_cran()
  plain <- trunk_graph(arrows("a>b", "a>c", "b>d", "c>d"))
  g <- trunk_graph(arrows("a>b", "a>c", "b>d", "c>d", label = c("Yes", "No", NA, NA)))
  y <- \(g, v) g@nodes[v]@center@y
  expect_gt(y(g, "a") - y(g, "b"), y(plain, "a") - y(plain, "b"))
  expect_equal(y(g, "b") - y(g, "d"), y(plain, "b") - y(plain, "d"))
  at <- \(g, id) midpoint(g@edges[id], position = g@edges[id]@label@position)
  top <- y(g, "a") - 0.5
  end <- y(g, "b") + 0.5
  bar <- top + (end - top) / 3
  for (v in c("b", "c")) {
    p <- at(g, paste("a ->", v))
    expect_equal(p@x, g@nodes[v]@center@x)
    expect_equal(p@y, bar + 0.4 * (end - bar))
  }
  # a position is along the leg
  g <- restyle(g, "a -> b label", position = 0.2)
  expect_equal(at(g, "a -> b")@y, bar + 0.2 * (end - bar))
})

test_that("corners are round, and a number moves the crossbar", {
  skip_on_cran()
  g <- trunk_graph(
    edges = arrows("a>b", "a>c", "a>d"),
    edge = redefault(connect, vertex_radius = 0.3),
    trunk = 0.25
  )
  m <- corners_of(g, "a -> b")
  expect_equal(m[1, ], c(0, -1))
  expect_false(any(m[, 1] == -3 & m[, 2] == -1))
  expect_true(any(abs(m[, 1] + 3) < 1e-8 & abs(m[, 2] + 1.3) < 1e-8))
})

test_that("trunks are off by default, and need elbows", {
  skip_on_cran()
  e <- arrows("a>b", "a>c", "a>d", "b>d")
  g <- ob_graph(e, route = "elbow")
  expect_equal(
    g@recipes,
    ob_graph(e, route = "elbow", trunk = FALSE)@recipes
  )
  expect_true(all(purrr::map_lgl(g@recipes, \(r) is.null(r$route$trunk))))
  expect_error(ob_graph(e, trunk = TRUE), "needs `route = \"elbow\"`")
  expect_error(ob_graph(e, route = "elbow", trunk = 2), "between 0 and 1")
})

test_that("paths of which only some have a resect of their own can be drawn", {
  a <- ob_path(ob_point(c(0, 1), 0), arrow_head = arrowhead(), resect = 2)
  b <- ob_path(ob_point(c(0, 1), 1), arrow_head = arrowhead(), resect = 2, resect_fins = 0)
  d <- ggplot2::ggplot_build(ggdiagram() + bind(c(a, b)))
  expect_length(d@data, 2)
})
