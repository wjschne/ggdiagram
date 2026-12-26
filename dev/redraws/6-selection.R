# After Xi et al. (2026, Fig. 1): a study selection chart.
# Question: where were most records lost, and why?
# The counts are invented.
n <- c(1200, 800, 240, 110, 40)
step <- c("Records found", "Not duplicates", "On the topic", "Measured the outcome", "**Included**")
why <- c("duplicates", "other topics", "did not measure the outcome", "no usable statistics")
y <- -1.7 * seq_along(n)
k <- 11 / max(n)
bars <- ob_rectangle(ob_point(n * k / 2, y), width = n * k, height = .8, fill = cherry, color = NA)
wedges <- lapply(seq_along(why), \(i) {
  ob_polygon(ob_point(c(0, n[i], n[i + 1], 0) * k, c(y[i], y[i], y[i + 1], y[i + 1]) + c(-.4, -.4, .4, .4)),
    fill = cherry_pale, color = NA)
})
figure <- Reduce(`+`, wedges, ggdiagram(font_size = 11)) + bars +
  text(step, center = ob_point(-.2, y), hjust = 1) +
  text(format(n, big.mark = ",", trim = TRUE), center = ob_point(n * k + .15, y), hjust = 0) +
  text(paste0("\u2212", -diff(n), "  ", why), center = ob_point(n[-5] * k + .15, y[-1] + .85), hjust = 0,
    color = "gray30", size = 10)
size <- c(6.5, 3.2)
