# After Chu et al. (2026, Fig. 1): one moderator of two paths, with signs.
# Question: for whom does a multicultural message help or hurt?
# The estimates are invented.
panel <- function(k) {
  y <- -(k - 1) * 6.4
  a <- node(ob_point(0, y), width = 3, height = 1.5, label = "Multicultural<br>message")
  m <- node(ob_point(6.6, y + c(1.5, -1.5)), width = 4, height = 1.3,
    label = c("Seen as a category,<br>not a person", "Group is<br>devalued"))
  z <- node(ob_point(13.2, y), width = 2.8, height = 1.5, label = "Interest in<br>the job")
  one <- c(.55, .20)[k]
  two <- c(-.10, -.45)[k]
  head <- text(c("**Weak** racial identification", "**Strong** racial identification")[k],
    center = ob_point(-1.5, y + 2.7), hjust = 0, size = 11)
  c(interval_path(a, m[1], one, one - .14, one + .14),
    interval_path(a, m[2], two, two - .14, two + .14),
    interval_path(m[1], z, -.30, -.42, -.18),
    interval_path(m[2], z, -.35, -.47, -.23),
    list(a, m, z, head))
}
figure <- Reduce(`+`, unlist(lapply(1:2, panel)), ggdiagram(font_size = 10))
size <- c(6.5, 5.2)
