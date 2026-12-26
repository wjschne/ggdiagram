# After Li et al. (2026, Fig. 3): customer mistreatment, two kinds of
# rumination, and job performance, with two moderators at another level.
# Question: does rumination turn mistreatment into worse or better work?
# The estimates are invented.
levels <- ob_rectangle(ob_point(7.6, c(5.05, 0)), width = 19.2, height = c(2.7, 6.8),
  fill = c(cream, sky), color = NA)
heads <- text(c("Differences between people", "Days within people"),
  center = levels@northwest, hjust = 0, vjust = 1, color = "gray30", size = 9)
focus <- node(ob_point(c(3, 6.3), 4.55), width = 2.9, height = 1.1, label = c("Past focus", "Future focus"))
start <- node(ob_point(0, 0), width = 3.1, height = 1.5, label = "Customer<br>mistreatment")
rumin <- node(ob_point(9.6, c(1.9, -1.9)), width = 3, height = 1.5,
  label = c("Dwelling on<br>feelings", "Planning<br>what to do"))
end <- node(ob_point(15.3, 0), width = 3, height = 1.5, label = "Performance<br>the next day")
stage1 <- list(ob_segment(ob_point(1.55, .4), rumin[1]@west), ob_segment(ob_point(1.55, -.4), rumin[2]@west))
# where the moderators meet the edge of the paths, by hand
height_at <- function(x, line) .3 + line@p1@y + (x - line@p1@x) / (line@p2@x - line@p1@x) * (line@p2@y - line@p1@y)
moderate <- function(x, k, est) {
  interval_path(ob_point(x, 4), ob_point(x, height_at(x, stage1[[k]])), est, est - .10, est + .10,
    size = 8, position = label_at(x, k))
}
# the labels at one height, whatever the length of the arrow
label_at <- function(x, k) (4 - 2.65) / (4 - height_at(x, stage1[[k]]))
paths <- c(
  moderate(2.4, 1, .12), moderate(3.6, 2, -.03),
  moderate(5.7, 1, .05), moderate(6.9, 2, .24),
  interval_path(stage1[[1]]@p1, stage1[[1]]@p2, .40, .25, .55, size = 9, position = .49),
  interval_path(stage1[[2]]@p1, stage1[[2]]@p2, .42, .25, .59, size = 9, position = .49),
  interval_path(rumin[1]@east, ob_point(13.8, .4), -.08, -.22, .06, size = 9),
  interval_path(rumin[2]@east, ob_point(13.8, -.4), .17, .06, .28, size = 9)
)
figure <- Reduce(`+`, c(list(levels, heads), paths, list(focus, start, rumin, end)),
  ggdiagram(font_size = 9))
size <- c(7, 3.8)
