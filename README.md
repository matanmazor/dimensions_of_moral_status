# Behavioural Markers of Consciousness Shape Moral Status Judgments

Matan Mazor, Aijia He, Arianna Risoli, Anna Eberhardt & Stephen M. Fleming

Data, materials and fully reproducible analysis code for the manuscript (Open Mind, revision 4). Participants read about imaginary alien species that differ along a single dimension. They rate how conscious each species is, and decide which group to save from a fire. Between-subject staircasing (MCMC with People) gives a "conversion rate" of moral status for each dimension.

![](docs/figs/design.png)

## Reproducing the manuscript

```
Rscript run_all.R
```

This single command runs every step from the raw data to `docs/dimensions.docx`:

1. [analysis/loadAndOrganiseData.R](analysis/loadAndOrganiseData.R) parses the raw JATOS exports into `experiments/Exp{1,2,3}/data/all_data.csv`.
2. [docs/dimensions.Rmd](docs/dimensions.Rmd) computes all statistics inline. This includes a seeded simulation of the Exp. 1 null model.
3. [analysis/figures.R](analysis/figures.R) builds every data figure from the data. Fig. 1 is a static design schematic ([docs/figs/design.png](docs/figs/design.png); source: `design.ai`).

Requirements: R (≥ 4.3) with `papaja`, `tidyverse`, `ggrepel`, `LaplacesDemon`, `coda`, `knitr`, `rmarkdown`, `patchwork` and `ggh4x`, plus pandoc (bundled with RStudio). [session_info.txt](session_info.txt) records the exact package versions used for the committed build. You can also knit `docs/dimensions.Rmd` directly from RStudio.

## Repository layout

| Path | Contents |
|---|---|
| `docs/dimensions.Rmd` | The manuscript (papaja/R Markdown), including the Supplementary Materials |
| `docs/dimensions.docx` | Rendered manuscript |
| `docs/references.bib` | Bibliography |
| `docs/exp4_explanations.docx` | Exp. 4 participants' explanations of their decisions, by condition (made by `Rscript analysis/exp4_explanations.R`) |
| `analysis/` | Preprocessing and figure code |
| `experiments/Exp1`–`Exp3` | Raw data (`data/jatos_results_chain*.txt`), processed data (`data/all_data.csv`), JATOS study packages (`*.jzip`) and alien descriptions/stimuli |
| `experiments/Exp4` | Mirror self-recognition vs. perceptual discrimination (pre-registered): trial data (`FullData.csv`) and minimal demographics (`demographics.csv`: age, nationality) |
| `experiments/alienBlood` | Supplementary pre-registered experiment on the causal role of consciousness beliefs |

### Processed data (`all_data.csv`, Exp. 1–3)

One row per participant × alien pair.

| Column | Meaning |
|---|---|
| `chain_number`, `participant_number` | MCMC chain and position within the chain |
| `subj_id` | Pseudonymous participant ID |
| `dimension` | Manipulated dimension/feature |
| `mwj` | Moral decision: saved the feature-positive (`pos`) or feature-negative (`neg`) group |
| `numNeg` | Number of feature-negative aliens presented (the feature-positive group always had 10) |
| `conscPos`, `conscNeg` | Consciousness ratings (0–100) for the feature-positive and feature-negative species |
| `consc_diff` | `conscPos − conscNeg` |
| `description` | Participant's free-text description of the difference between the species |
| `first_session` | `FALSE` for repeat sessions by participants who took part more than once (Exp. 2: 1, Exp. 3: 5). These are kept in the chains but excluded from analyses of consciousness ratings |

## Privacy

Prolific participant IDs have been replaced with pseudonyms (`P0001`, `P0002`, …), and Prolific session/submission IDs have been removed. Demographics are limited to age and nationality (Exp. 4 only). The key linking pseudonyms to Prolific IDs is not part of this repository.

## Ethics

Ethics approval details for each experiment are reported in the manuscript.
