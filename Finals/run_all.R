# run_all.R
# Author: Abishek Nippani | Created: 10 Dec 2026 | Last updated: 11 Dec 2026
# Master file: runs the whole pipeline (setup -> analysis -> tables -> figures) from the three analysis datasets
# in data/. Run from this folder: Rscript run_all.R   (about 10 seconds; R 4.5)

for (f in c("code/01_analysis.R", "code/02_tables.R", "code/03_figures.R")) {
  cat("Running", f, "\n")
  source(f, echo = FALSE)
}

# The paper (paper/) reads its own copies of the tables and figures, so it also compiles on Overleaf
file.copy(list.files("output/tables", full.names = TRUE), "paper/tables", overwrite = TRUE)
file.copy(list.files("output/figures", full.names = TRUE), "paper/figures", overwrite = TRUE)
