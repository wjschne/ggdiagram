# The same model as 2-groups.R, drawn by ob_path_diagram().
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
dg <- ob_path_diagram(fit, residuals = "none", labels = c(
  D = "Decoding", L = "Language", R = "Reading<br>Compre-<br>hension",
  word = "Words", nonword = "Non-<br>words", fluency = "Fluency",
  listening = "Listen-<br>ing", similar = "Similar-<br>ities", vocab = "Vocab-<br>ulary",
  reading = "Pas-<br>sages", silent = "Silent<br>Reading"))
figure <- ggdiagram(font_size = 10) + dg
size <- c(6.5, 7)
