# Layout ----

#' Which arrows to turn around so that no loops are left
#'
#' Found depth first, starting from the nodes no arrow points to.
#' @param ids names of the nodes
#' @param edges data frame with `from` and `to`
#' @returns a logical vector, one for each arrow
#' @keywords internal
#' @noRd
graph_loops <- function(ids, edges) {
  # 0 = not seen, 1 = on the way here, 2 = done
  state <- stats::setNames(rep(0L, length(ids)), ids)
  out <- split(seq_len(nrow(edges)), factor(edges$from, levels = ids))
  back <- rep(FALSE, nrow(edges))
  visit <- function(v) {
    state[[v]] <<- 1L
    for (e in out[[v]]) {
      w <- edges$to[e]
      if (state[[w]] == 1L) {
        back[e] <<- TRUE
      } else if (state[[w]] == 0L) {
        visit(w)
      }
    }
    state[[v]] <<- 2L
  }
  for (v in c(setdiff(ids, edges$to), ids)) {
    if (state[[v]] == 0L) {
      visit(v)
    }
  }
  back
}

#' Number of crossings between neighboring layers
#' @param pos place of each node in its layer, named
#' @param rank layer of each node, named
#' @param links data frame with `from` and `to`, each one layer long
#' @keywords internal
#' @noRd
graph_crossings <- function(pos, rank, links) {
  sum(vapply(split(links, rank[links$from]), \(l) {
    a <- pos[l$from]
    b <- pos[l$to]
    sum(outer(a, a, `<`) & outer(b, b, `>`))
  }, numeric(1)))
}

#' Order each layer so that few links cross
#'
#' Sweeps down and up, putting each node at the mean place of its neighbors
#' in the layer before, and then swaps neighbors where that removes
#' crossings. Starts from the order given and from its reverse, and keeps the
#' best order seen.
#' @returns a list with the names in each layer, in order
#' @keywords internal
#' @noRd
graph_order <- function(all, rank, links, sweeps = 12) {
  by_node <- stats::setNames(all, all)
  near <- list(
    before = lapply(by_node, \(v) links$from[links$to == v]),
    after = lapply(by_node, \(v) links$to[links$from == v])
  )
  place_of <- \(ly) stats::setNames(
    unlist(lapply(ly, seq_along), use.names = FALSE),
    unlist(ly, use.names = FALSE)
  )[all]
  layers <- unname(split(all, rank[all]))
  best <- layers
  fewest <- Inf
  for (ly in list(layers, lapply(layers, rev))) {
    for (s in seq(0, sweeps)) {
      if (s > 0) {
        down <- s %% 2 == 1
        side <- if (down) "before" else "after"
        steps <- if (down) seq_along(ly)[-1] else rev(seq_along(ly))[-1]
        for (r in steps) {
          pos <- place_of(ly)
          want <- vapply(ly[[r]], \(v) {
            n <- near[[side]][[v]]
            if (length(n) == 0) as.numeric(pos[[v]]) else mean(pos[n])
          }, numeric(1))
          ly[[r]] <- ly[[r]][order(want)]
        }
        pos <- place_of(ly)
        for (r in seq_along(ly)) {
          for (i in seq_len(length(ly[[r]]) - 1)) {
            a <- ly[[r]][i]
            b <- ly[[r]][i + 1]
            # only the links of these two nodes change
            now <- swapped <- 0
            for (side in names(near)) {
              pa <- pos[near[[side]][[a]]]
              pb <- pos[near[[side]][[b]]]
              now <- now + sum(outer(pa, pb, `>`))
              swapped <- swapped + sum(outer(pa, pb, `<`))
            }
            if (swapped < now) {
              ly[[r]][c(i, i + 1)] <- c(b, a)
              pos[c(a, b)] <- pos[c(b, a)]
            }
          }
        }
      }
      crossings <- graph_crossings(place_of(ly), rank, links)
      if (crossings < fewest) {
        fewest <- crossings
        best <- ly
      }
      if (fewest == 0) {
        return(best)
      }
    }
  }
  best
}

#' Positions of the nodes of a directed graph, in layers
#'
#' Arrows that make a loop are turned around, each node goes one layer past
#' the last node that points to it, each layer is ordered so that few arrows
#' cross, and the nodes of each layer are lined up with the nodes they are
#' joined to. An arrow that skips layers holds a place in each layer it
#' passes, so that there is room for it. Arrows that run backward go around
#' the outside (or bend), so they hold no places.
#'
#' Two-headed arrows have no direction, so they put no node before another.
#' A node with no other arrows goes in the layer of a node it is joined to.
#' Arrows from a node to itself are left out, except that a node between two
#' others in its layer has room for its loop.
#' @param edges data frame with `from`, `to`, and `heads`
#' @param sizes data frame with `id`, `width`, and `height`
#' @param loop_reach how far loops reach, in units of `graph_loop_depth()`
#' @param label_room do labels of arrows from a layer to the next need more
#'   room between the two?
#' @returns a data frame with `id`, `rank`, `order`, `x`, and `y`, with the
#'   attribute `back`: which arrows run backward
#' @keywords internal
#' @noRd
graph_layout <- function(edges, sizes, direction, node_sep, layer_sep, loop_reach = 1.25, label_room = FALSE) {
  ids <- sizes$id
  rows <- direction %in% c("down", "up")
  along <- stats::setNames(if (rows) sizes$width else sizes$height, ids)
  across <- stats::setNames(if (rows) sizes$height else sizes$width, ids)

  # arrows from a node to itself put no node before another, but need room
  own <- edges$from == edges$to
  looped <- unique(edges$from[own])
  loop_room <- stats::setNames(numeric(length(ids)), ids)
  depth <- graph_loop_depth(sizes$width, sizes$height)
  text <- graph_label_size(edges$label %||% rep(NA_character_, nrow(edges)))
  for (v in looped) {
    loop_room[[v]] <- loop_reach * depth[match(v, ids)] +
      max(text[own & edges$from == v, if (rows) 1 else 2])
  }
  all_back <- rep(FALSE, nrow(edges))
  edges <- edges[!own, ]
  both <- edges$heads == 2
  joined <- edges[both, ]
  back <- rep(FALSE, nrow(edges))
  edges <- edges[!both, ]
  back[!both] <- graph_loops(ids, edges)
  all_back[!own] <- back
  back <- back[!both]
  forward <- data.frame(
    from = ifelse(back, edges$to, edges$from),
    to = ifelse(back, edges$from, edges$to)
  )
  rank <- node_ranks(ids, forward)
  # a node nothing points to goes just before the first node it points to
  for (v in intersect(setdiff(ids, forward$to), forward$from)) {
    rank[[v]] <- min(rank[forward$to[forward$from == v]]) - 1L
  }
  for (v in setdiff(c(joined$from, joined$to), c(forward$from, forward$to))) {
    partners <- c(joined$to[joined$from == v], joined$from[joined$to == v])
    partners <- intersect(partners, c(forward$from, forward$to))
    if (length(partners) > 0) {
      rank[[v]] <- min(rank[partners])
    }
  }

  # a chain of links, one layer long each, for each arrow
  forward <- unique(forward[!back, ])
  held <- character(0)
  links <- data.frame(from = character(0), to = character(0))
  for (i in seq_len(nrow(forward))) {
    a <- forward$from[i]
    b <- forward$to[i]
    between <- seq_len(rank[[b]] - rank[[a]] - 1L)
    h <- if (length(between) > 0) paste0("<held ", i, " ", between, ">")
    rank[h] <- rank[[a]] + between
    held <- c(held, h)
    links <- rbind(links, data.frame(from = c(a, h), to = c(h, b)))
  }
  along[held] <- 0
  loop_room[held] <- 0
  all <- c(ids, held)
  layers <- graph_order(all, rank, links)

  # Along its layer, each node goes as near the mean of its neighbors as the
  # order and the sizes allow. `isoreg()` gives the least-squares positions
  # of a layer; weighting each node by its number of links (by repeating
  # it) makes every step lower the same sum of squares, so the steps settle.
  gaps <- lapply(layers, \(l) {
    half <- along[l] / 2
    by_held <- l[-1] %in% held | l[-length(l)] %in% held
    sep <- node_sep / (1 + by_held)
    # an arrow between neighbors needs as much room as one between layers
    pair <- paste(l[-1], l[-length(l)], sep = "\r") %in%
      paste(c(joined$from, joined$to), c(joined$to, joined$from), sep = "\r")
    sep[pair] <- max(node_sep, layer_sep)
    # the loops of the first and last nodes go on the outside
    inner <- seq_along(sep) > 1
    sep[inner] <- sep[inner] + loop_room[l[-length(l)]][inner]
    cumsum(c(0, half[-1] + half[-length(l)] + sep))
  })
  u <- stats::setNames(numeric(length(all)), all)
  for (r in seq_along(layers)) {
    u[layers[[r]]] <- gaps[[r]] - mean(range(gaps[[r]]))
  }
  near <- lapply(stats::setNames(all, all), \(v) {
    c(links$from[links$to == v], links$to[links$from == v])
  })
  for (s in seq_len(400)) {
    was <- u
    for (r in if (s %% 2 == 1) seq_along(layers) else rev(seq_along(layers))) {
      l <- layers[[r]]
      want <- vapply(l, \(v) {
        if (length(near[[v]]) == 0) u[[v]] else mean(u[near[[v]]])
      }, numeric(1))
      times <- pmax(lengths(near[l]), 1L)
      fit <- stats::isoreg(rep(want - gaps[[r]], times))$yf
      u[l] <- fit[cumsum(times)] + gaps[[r]]
    }
    if (max(abs(u - was)) < 1e-6) {
      break
    }
  }
  # whatever is left of the last steps would show as small jogs
  u <- round(u[ids] - mean(range(u[ids])), 3)

  depth <- vapply(split(across[ids], rank[ids]), max, numeric(1))
  sep <- rep(layer_sep, length(depth) - 1L)
  if (label_room && length(sep) > 0) {
    here <- match(rank[edges$from], as.integer(names(depth)))
    there <- match(rank[edges$to], as.integer(names(depth)))
    extent <- graph_label_size(edges$label %||% rep(NA_character_, nrow(edges)))[, if (rows) 2 else 1]
    for (e in which(there - here == 1L)) {
      sep[here[e]] <- max(sep[here[e]], layer_sep + 1.5 * extent[e])
    }
  }
  v <- cumsum(c(0, (depth[-1] + depth[-length(depth)]) / 2 + sep))
  rank <- match(rank[ids], as.integer(names(depth)))
  v <- unname(v)[rank]
  xy <- switch(
    direction,
    down = list(x = u, y = -v),
    up = list(x = u, y = v),
    right = list(x = v, y = -u),
    left = list(x = -v, y = -u)
  )
  order <- match(ids, unlist(lapply(layers, setdiff, y = held)))
  tibble::tibble(
    id = ids,
    rank = rank,
    order = as.integer(stats::ave(order, rank, FUN = base::rank)),
    x = unname(xy$x),
    y = unname(xy$y)
  ) |>
    structure(back = all_back)
}
