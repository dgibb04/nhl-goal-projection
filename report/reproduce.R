# Run from the project root with Rscript --vanilla report/reproduce.R.
# Use a working copy because the notebooks regenerate the model log and specifications.
packages <- c(
  "tidyverse", "car", "broom", "here", "knitr", "MASS",
  "gridExtra", "lmtest", "sandwich", "rmarkdown"
)
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install these R packages first: ", paste(missing_packages, collapse = ", "))
}
if (!rmarkdown::pandoc_available()) {
  stop("Pandoc is required. Use RStudio's bundled copy or add Pandoc to PATH.")
}
stopifnot(file.exists("nhl-goal-projection.Rproj", "data/raw/standings.csv"))

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/knits", recursive = TRUE, showWarnings = FALSE)

# Use the saved standings snapshot so a rerun starts from the original inputs.
for (script in c("02_build_dataset.R", "03_select_features.R", "04_pass2_features.R")) {
  message("Running ", script)
  source(file.path("R", script), encoding = "UTF-8")
}

# The later notebooks load models and feature files written by earlier notebooks.
notebooks <- c(
  "explore.Rmd", "02_modelling.Rmd", "03_pass2.Rmd",
  "04_pass3_interactions.Rmd", "05_pass4_diagnostics.Rmd", "06_holdout.Rmd"
)
knit_dir <- normalizePath("output/knits", winslash = "/")
for (notebook in notebooks) {
  message("Rendering ", notebook)
  rmarkdown::render(
    file.path("analysis", notebook), output_format = "html_document",
    output_dir = knit_dir, envir = globalenv(), quiet = TRUE
  )
}

source("report/build_section4_figure.R", encoding = "UTF-8")
writeLines(capture.output(sessionInfo()), "output/session-info.txt")
