# After Cole et al. (2023, Fig. 1): decoding and language comprehension as
# predictors of reading comprehension, in children with and without ADHD.
# Question: are the two skills as important in both groups?
# The data are simulated, so the estimates are not those of the article.
population <- "
D =~ c(.95, .90)*word + c(.80, .85)*nonword + c(.78, .86)*fluency
L =~ c(.79, .74)*listening + c(.75, .85)*similar + c(.80, .78)*vocab
R =~ c(.90, .82)*reading + c(.73, .74)*silent
R ~ c(.35, .55)*D + c(.65, .45)*L
D ~~ c(.45, .40)*L
D ~~ c(1, 1)*D
L ~~ c(1, 1)*L
R ~~ c(.35, .35)*R
word ~~ c(.10, .19)*word
nonword ~~ c(.36, .28)*nonword
fluency ~~ c(.39, .26)*fluency
listening ~~ c(.38, .45)*listening
similar ~~ c(.44, .28)*similar
vocab ~~ c(.36, .39)*vocab
reading ~~ c(.19, .33)*reading
silent ~~ c(.47, .45)*silent
"
set.seed(12)
d <- lavaan::simulateData(population, sample.nobs = c(500, 500))
d$group <- factor(d$group, 1:2, c("ADHD", "No ADHD"))
fit <- lavaan::sem("
D =~ word + nonword + fluency
L =~ listening + similar + vocab
R =~ reading + silent
R ~ D + L
", d, group = "group", std.lv = TRUE)
est <- lavaan::standardizedSolution(fit)
pick <- function(l, o, r, g) {
  as.list(est[est$lhs == l & est$op == o & est$rhs == r & est$group == g,
    c("est.std", "ci.lower", "ci.upper")])
}
latent <- redefault(ob_ellipse, fill = "white", color = "black")
inside <- c(word = "Words", nonword = "Nonwords", fluency = "Fluency", listening = "Listening",
  similar = "Similarities", vocab = "Vocabulary", reading = "Passages", silent = "Silent Reading")
panel <- function(g) {
  y0 <- -(g - 1) * 9.8
  factors <- latent(ob_point(c(6, 6, 13.4), y0 + c(2.2, -2.2, 0)), a = 2, b = 1.05,
    label = c("Decoding", "Language<br>Comprehension", "Reading<br>Comprehension"))
  left <- node(ob_point(0, y0 + c(3.3, 2.2, 1.1, -1.1, -2.2, -3.3)), width = 3.3, height = .85,
    label = inside[1:6])
  right <- node(ob_point(19.4, y0 + c(.65, -.65)), width = 3.3, height = .85, label = inside[7:8])
  # loadings: from a point on the factor to the middle of the side (PATH-11)
  loading <- function(f, x, l, r, side, at) {
    value <- vapply(r, \(i) pick(l, "=~", i, g)$est.std, 0)
    connect(f, x@point_at(side), resect = 1.2, linewidth = .4, label_sloped = FALSE,
      label = ob_label(sub("0", "", sprintf("%.2f", value)), size = 8, position = at,
        label.padding = ggplot2::margin(1, 1, 1, 1)))
  }
  effect <- function(l, i, from) {
    p <- pick("R", "~", l, g)
    interval_path(factors[i]@point_at(from), factors[3]@point_at(c(160, 200)[i]),
      p$est.std, p$ci.lower, p$ci.upper, size = 9)
  }
  correlation <- pick("D", "~~", "L", g)$est.std
  c(list(loading(factors[1], left[1:3], "D", names(inside)[1:3], 0, .5),
      loading(factors[2], left[4:6], "L", names(inside)[4:6], 0, .5),
      loading(factors[3], right, "R", names(inside)[7:8], 180, .5),
      ob_covariance(factors[2]@point_at(60), factors[1]@point_at(-60), linewidth = .4, resect = 1.2,
        label = ob_label(sub("0", "", sprintf("%.2f", correlation)), size = 8))),
    effect("D", 1, 0), effect("L", 2, 0),
    list(factors, left, right,
      text(c("**With** ADHD", "**Without** ADHD")[g], center = ob_point(-1.65, y0 + 4.5), hjust = 0, size = 11)))
}
figure <- Reduce(`+`, unlist(lapply(1:2, panel)), ggdiagram(font_size = 9))
size <- c(7, 6)
