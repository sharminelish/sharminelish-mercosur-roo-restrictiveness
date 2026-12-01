# =====================================================================
# 00_run_all.R  -  runs the whole MERCOSUR-Singapore rules-of-origin index
#
# Open mercosur-roo-restrictiveness.Rproj in RStudio, then run:
#   source("R/00_run_all.R")
#
# Before the first run, download the three source files into data_raw
# (see data_raw/README.md). The coding file is already in the repository.
# =====================================================================

# ---- Your project folder -------------------------------------------
# The project folder: the working directory when the .Rproj is open.
# To run from elsewhere, set it by hand, e.g.
#   base_dir <- "E:/RoO_Research/mercosur-roo-restrictiveness"
base_dir   <- Sys.getenv("ROO_DIR", unset = getwd())
script_dir <- file.path(base_dir, "R")

Sys.setenv(ROO_DIR = base_dir)       # the other scripts read the folder from here

# ---- Install any missing packages (first run only) -----------------
for (pkg in c("pdftools", "readr", "ggplot2")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

# ---- Make sure the output folders exist ----------------------------
for (d in c("data_clean", "output")) dir.create(file.path(base_dir, d), showWarnings = FALSE)

# ---- Run the five steps in order -----------------------------------
steps <- c("^01_extract.*\\.R$", "^01b_add_official_english.*\\.R$",
           "^02_score.*\\.R$",   "^03_radar_chart.*\\.R$", "^04_bar_chart.*\\.R$")
for (s in steps) {
  f <- list.files(script_dir, pattern = s, full.names = TRUE)
  if (length(f) != 1) stop("Expected one script matching ", s, " in ", script_dir,
                           ", found ", length(f), ": ", paste(basename(f), collapse = ", "))
  cat("\n==========", basename(f), "==========\n")
  source(f, encoding = "UTF-8", echo = FALSE)
}

cat("\nDone. Results are in", file.path(base_dir, "output"), "\n")
