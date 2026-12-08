# Export every figure in the manuscript as a high-resolution PNG.
#
#   Rscript analysis/export_figures.R         (run from the repository root; 600 dpi)
#   Rscript analysis/export_figures.R 1200    (any other resolution)
#
# Writes docs/figs/png/figure<N>_<chunk label>.png. Figures are drawn by running
# the code in docs/dimensions.Rmd, so their content, size and numbering always
# match the manuscript. docs/dimensions.docx is not touched.
# Fig. 1 is a static image, and is copied at its original resolution.

args <- commandArgs(trailingOnly = TRUE)
dpi <- if (length(args) > 0) suppressWarnings(as.numeric(args[1])) else 600
if (is.na(dpi) || dpi <= 0) stop('Resolution must be a positive number, e.g. 600')

if (!file.exists('docs/dimensions.Rmd')) stop('Please run from the repository root')

if (!rmarkdown::pandoc_available()) {
  rstudio_pandoc <- 'C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools'
  if (dir.exists(rstudio_pandoc)) Sys.setenv(RSTUDIO_PANDOC = rstudio_pandoc)
}

tmp <- normalizePath(tempfile('figures_'), winslash = '/', mustWork = FALSE)
dir.create(tmp)

# Runs for every chunk, after the chunk options set in the manuscript
knitr::opts_hooks$set(label = function(options) {
  options$dpi <- dpi
  options$dev <- 'png'
  options$fig.path <- paste0(tmp, '/')
  options
})

# A copy of the manuscript is rendered to a temporary folder, with docs/ as the
# working directory so that relative paths still work
file.copy(c('docs/dimensions.Rmd', 'docs/references.bib'), tmp)
dir.create(file.path(tmp, 'figs'))
file.copy('docs/figs/design.png', file.path(tmp, 'figs'))
rmarkdown::render(file.path(tmp, 'dimensions.Rmd'), knit_root_dir = normalizePath('docs'),
                  quiet = TRUE, envir = new.env())

# Figures are the chunks with a caption, numbered by order of appearance
headers <- grep('^```[{]r .*fig[.]cap', readLines('docs/dimensions.Rmd', encoding = 'UTF-8'),
                value = TRUE)
labels <- sub('[, }].*', '', sub('^```[{]r ', '', headers))

sources <- file.path(tmp, paste0(labels, '-1.png'))
sources[labels == 'design'] <- 'docs/figs/design.png'
if (!all(file.exists(sources))) {
  stop('No image produced for: ', paste(labels[!file.exists(sources)], collapse = ', '))
}

out_dir <- 'docs/figs/png'
dir.create(out_dir, showWarnings = FALSE)
targets <- file.path(out_dir, sprintf('figure%d_%s.png', seq_along(labels), labels))
copied <- file.copy(sources, targets, overwrite = TRUE)
if (!all(copied)) stop('Could not write: ', paste(targets[!copied], collapse = ', '))

message('Exported at ', dpi, ' dpi (Fig. 1 at its original resolution):\n',
        paste0('  ', targets, collapse = '\n'))
