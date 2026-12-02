# Export participants' explanations of their decisions in Exp. 4 to Word.
#
#   Rscript analysis/exp4_explanations.R      (run from the repository root)
#
# Writes docs/exp4_explanations.docx with one section per condition
# (consciousness, fire). Each entry gives the decision in bold, followed by
# the participant's explanation. Only participants included in the main
# analysis (passed the comprehension checks) are exported.

suppressPackageStartupMessages(library(dplyr))

data <- read.csv('experiments/Exp4/data/FullData.csv') %>%
  filter(!is.na(condition), comprehension_pass)

decision_labels <- c('Species X' = 'Perceptual discrimination',
                     'Species Y' = 'Mirror self-recognition')
section_titles <- c(consciousness = 'Which is more conscious?',
                    fire = 'Which would you save from a fire?')

# Treat explanations as plain text: escape characters that markdown would interpret
escape_md <- function(x) {
  x <- ifelse(is.na(x) | trimws(x) == '', '(no explanation given)', trimws(x))
  x <- gsub('([\\\\`*_{}\\[\\]()#+.!<>|~-])', '\\\\\\1', x, perl = TRUE)
  gsub('[\r\n]+', ' ', x)
}

lines <- c('---', 'title: "Exp. 4: participants\' explanations of their decisions"', '---', '')
for (cond in names(section_titles)) {
  d <- data %>%
    filter(condition == cond) %>%
    arrange(choice)
  lines <- c(lines,
             sprintf('# %s (N = %d)', section_titles[[cond]], nrow(d)), '',
             sprintf('**%s:** %s', decision_labels[d$choice], escape_md(d$explain)) %>%
               paste0('\n'))
}

md <- tempfile(fileext = '.md')
writeLines(lines, md, useBytes = TRUE)

if (!rmarkdown::pandoc_available()) {
  rstudio_pandoc <- 'C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools'
  if (dir.exists(rstudio_pandoc)) Sys.setenv(RSTUDIO_PANDOC = rstudio_pandoc)
}
out <- file.path(getwd(), 'docs', 'exp4_explanations.docx')
rmarkdown::pandoc_convert(md, to = 'docx', output = out, from = 'markdown')
message('Written: ', out)
