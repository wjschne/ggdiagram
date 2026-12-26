# After Price et al. (2025, Fig. 1): a random-intercept cross-lagged panel
# model of three variables at three waves.
# Question: what predicts each variable at the next wave?
# The estimates are invented, and held equal over the two intervals.
from <- c("Mother's<br>dysregulation", "Mother's<br>avoidance", "Child's<br>negative affect")
to <- paste0("**Later**<br>", c("dysregulation", "avoidance", "negative affect"))
est <- rbind(c(.30, .06, .15), c(.10, .28, .04), c(-.05, .12, .40)) # rows: outcome
se <- .055
panel <- function(k) {
  x <- (k - 1) * 10.6
  y <- c(2.6, 0, -2.6)
  a <- node(ob_point(x, y), width = 3.3, height = 1.4, label = from)
  b <- node(ob_point(x + 6.2, 0), width = 3.3, height = 4.6, label = to[k])
  # one place for each path on the side of the outcome, by hand
  paths <- lapply(1:3, \(i) {
    interval_path(a[i]@east, ob_point(x + 4.55, c(1.5, 0, -1.5)[i]), est[k, i],
      est[k, i] - 1.96 * se, est[k, i] + 1.96 * se, scale = 22, size = 9)
  })
  c(unlist(paths), list(a, b))
}
figure <- Reduce(`+`, unlist(lapply(1:3, panel)), ggdiagram(font_size = 9))
size <- c(9, 2.4)
