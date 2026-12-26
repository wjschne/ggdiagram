# Rscript dev/redraws/render.R [1 2 ...]   draws all the figures, or some
suppressMessages(devtools::load_all(".", quiet = TRUE))
folder <- "dev/redraws"
source(file.path(folder, "helpers.R"))
files <- list.files(folder, "^[0-9].*\\.R$")
which <- commandArgs(TRUE)
if (length(which) > 0) files <- files[substr(files, 1, 1) %in% which]
for (f in files) {
  source(file.path(folder, f)) # makes `figure` and `size`
  problems <- as.data.frame(check_diagram(figure, width = size[1], height = size[2]))
  cat(f, ": ", nrow(problems), " problems\n", sep = "")
  if (nrow(problems) > 0) print(table(problems$problem))
  ggplot2::ggsave(file.path(folder, sub("R$", "png", f)), figure,
    width = size[1], height = size[2], dpi = 150, device = ragg::agg_png, bg = "white")
}
