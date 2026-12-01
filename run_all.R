# Reproduce the manuscript end-to-end from the raw (pseudonymised) data.
#
#   Rscript run_all.R
#
# Steps (all run from docs/dimensions.Rmd):
#   1. analysis/loadAndOrganiseData.R  raw JATOS exports -> experiments/Exp{1,2,3}/data/all_data.csv
#   2. statistics, null-model simulation (seeded) and figures (analysis/figures.R)
#   3. renders docs/dimensions.docx
#
# Requires pandoc. Outside RStudio, point RSTUDIO_PANDOC at a pandoc install if needed.

required <- c('papaja', 'tidyverse', 'ggrepel', 'LaplacesDemon', 'coda', 'knitr',
              'rmarkdown', 'patchwork', 'ggh4x')
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop('Please install missing packages: install.packages(c(',
       paste0('"', missing, '"', collapse = ', '), '))')
}

if (!rmarkdown::pandoc_available()) {
  rstudio_pandoc <- 'C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools'
  if (dir.exists(rstudio_pandoc)) Sys.setenv(RSTUDIO_PANDOC = rstudio_pandoc)
}

rmarkdown::render('docs/dimensions.Rmd', quiet = TRUE)

# Record the computational environment used for this build
writeLines(capture.output(sessionInfo()), 'session_info.txt')
message('Done: docs/dimensions.docx (environment recorded in session_info.txt)')
