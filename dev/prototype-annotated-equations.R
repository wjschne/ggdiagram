# Prototype (2026-12-20): annotated equations with ob_latex(). See the
# "annotate equations" item in dev/priorities.md.
# LaTeX records the box of each marked term (zref-savepos); R reads the .aux
# file and turns each box into an ob_rectangle in diagram coordinates.
# Run from the package root. Writes its files and figures to a temporary
# folder (printed at the start).
devtools::load_all(".", quiet = TRUE)
library(ggplot2)
out_dir <- tempfile("eqmark")
dir.create(out_dir)
message("Writing to ", out_dir)
setwd(out_dir)
options(tinytex.clean = FALSE)

# \eqmark{name}{color}{term}: draws the term (in color) and records the
# lower-left corner of its box (at the baseline) and its width, height, and
# depth
eqmark_preamble <- r"(\usepackage{zref-savepos}
\makeatletter
\zref@newprop{eqwd}{0pt}
\zref@newprop{eqht}{0pt}
\zref@newprop{eqdp}{0pt}
\zref@addprops{savepos}{eqwd,eqht,eqdp}
\newcommand{\eqmark}[3]{%
  \setbox0=\hbox{$\color{#2}#3$}%
  \zref@setcurrent{eqwd}{\the\wd0}%
  \zref@setcurrent{eqht}{\the\ht0}%
  \zref@setcurrent{eqdp}{\the\dp0}%
  \hbox{\zsavepos{#1}\copy0}}
\makeatother)"

# Marks from the .aux file, in big points (1/72 in) from the page's
# lower-left corner
read_marks <- function(aux) {
  l <- readLines(aux, warn = FALSE)
  l <- grep("^\\\\zref@newlabel", l, value = TRUE)
  get <- function(x, prop) sub(paste0(".*\\\\", prop, "\\{([^}]*)\\}.*"), "\\1", x)
  pt <- function(s) as.numeric(sub("pt$", "", s)) * 72 / 72.27
  sp <- function(s) as.numeric(s) / 65536 * 72 / 72.27
  data.frame(
    name = sub("^\\\\zref@newlabel\\{([^}]*)\\}.*", "\\1", l),
    x = sp(get(l, "posx")),
    y = sp(get(l, "posy")),
    wd = pt(get(l, "eqwd")),
    ht = pt(get(l, "eqht")),
    dp = pt(get(l, "eqdp"))
  )
}

# ob_latex() with marks: returns the equation and a named ob_rectangle of
# its marked terms (angle 0 only, for the prototype)
ob_latex_marked <- function(tex, ..., filename) {
  eq <- ob_latex(
    tex,
    ...,
    preamble = eqmark_preamble,
    filename = filename,
    delete_files = FALSE
  )
  m <- read_marks(paste0(filename, ".aux"))
  page <- pdftools::pdf_pagesize(paste0(filename, ".pdf"))
  r <- eq@rectangle
  sx <- eq@width / page$width
  sy <- eq@height / page$height
  left <- r@west@x
  bottom <- r@south@y
  xmin <- left + m$x * sx
  xmax <- left + (m$x + m$wd) * sx
  ymin <- bottom + (m$y - m$dp) * sy
  ymax <- bottom + (m$y + m$ht) * sy
  boxes <- ob_rectangle(
    center = ob_point((xmin + xmax) / 2, (ymin + ymax) / 2),
    width = xmax - xmin,
    height = ymax - ymin,
    id = m$name
  )
  list(eq = eq, marks = boxes, raw = m, page = page)
}

tex <- r"(\eqmark{obs}{red}{X_i} = \eqmark{true}{blue}{T_i} + \eqmark{err}{teal}{E_i})"
res <- ob_latex_marked(tex, center = ob_point(0, 0), width = 6, filename = "cte")
print(res$raw)
print(res$page)
eq <- res$eq
mk <- res$marks
cat("equation rectangle:", eq@rectangle@west@x, eq@rectangle@east@x,
    eq@rectangle@south@y, eq@rectangle@north@y, "\n")

# annotations: a label above or below each term, connected to its box
lab <- ob_label(
  c("Observed score", "True score", "Error"),
  center = ob_point(mk@center@x, c(2, -2, 2)),
  color = c("red", "blue", "#008080"),
  size = 14
)
p <- ggdiagram(font_family = "Roboto Condensed") +
  eq +
  ob_rectangle(
    center = mk@center, width = mk@width, height = mk@height,
    color = "gray50", linewidth = 0.3, linetype = "dashed"
  ) +
  lab +
  connect(
    lab@center + ob_point(0, c(-0.3, 0.3, -0.3)),
    bind(c(mk[1]@north, mk[2]@south, mk[3]@north)),
    color = c("red", "blue", "#008080"),
    resect = 2
  )
p
ggsave("annotated.png", p, width = 7, height = 4.5, dpi = 120)

# the same equation turned and moved: does a box still follow its term?
res2 <- ob_latex_marked(tex, center = ob_point(3, 1), width = 3, hjust = 0, filename = "cte2")
p2 <- ggdiagram() + res2$eq +
  ob_rectangle(center = res2$marks@center, width = res2$marks@width,
    height = res2$marks@height, color = "red", linewidth = 0.3)
p2
ggsave("moved.png", p2, width = 7, height = 4.5, dpi = 120)
