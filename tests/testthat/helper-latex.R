# ob_latex() runs xelatex when an object is made, so a test that makes one
# needs it and the packages that read its output (TEST-2)
latex_available <- nzchar(Sys.which("xelatex")) &&
  requireNamespace("pdftools", quietly = TRUE) &&
  requireNamespace("magick", quietly = TRUE) &&
  requireNamespace("janitor", quietly = TRUE)
