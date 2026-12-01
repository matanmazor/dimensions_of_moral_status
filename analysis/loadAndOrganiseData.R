# Preprocessing: raw JATOS exports -> one tidy CSV per experiment.
#
# Reads  experiments/Exp{1,2,3}/data/jatos_results_chain*.txt
# Writes experiments/Exp{1,2,3}/data/all_data.csv
#
# Paths are relative to a folder one level below the repository root (docs/ or
# analysis/), which is where this script is sourced from by docs/dimensions.Rmd.
# Participant IDs in the raw files are pseudonyms (P0001, P0002, ...).

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
})

data_dir <- function(exp_number) sprintf('../experiments/Exp%d/data', exp_number)

# Raw JATOS exports concatenate one CSV per participant, separated by two
# "Consent given." lines (written by the consent components).
read_jatos_chain <- function(path) {
  chunks <- read_file(path) %>%
    str_remove('^﻿') %>%
    str_replace_all('\r\n', '\n') %>%
    str_split('Consent given.\nConsent given.\n')
  chunks <- chunks[[1]][-1]
  bind_rows(lapply(chunks, function(chunk)
    read.csv(text = chunk, colClasses = 'character')))
}

trial_columns <- c('PROLIFIC_PID', 'participant_number', 'mwj', 'conscPos',
                   'conscNeg', 'dimension', 'numNeg', 'description')

tidy_trials <- function(df, chain_number) {
  df %>%
    filter(str_detect(trial_type, '^html-moral-worth')) %>%
    dplyr::select(all_of(trial_columns)) %>%
    rename(subj_id = PROLIFIC_PID) %>%
    mutate(chain_number = chain_number,
           participant_number = as.integer(participant_number),
           conscPos = as.numeric(conscPos),
           conscNeg = as.numeric(conscNeg),
           numNeg = as.integer(numNeg),
           description = str_squish(description)) %>%
    relocate(chain_number)
}

load_chain <- function(exp_number, chain_number) {
  read_jatos_chain(sprintf('%s/jatos_results_chain%d.txt',
                           data_dir(exp_number), chain_number)) %>%
    tidy_trials(chain_number)
}

# A few participants took part more than once (Exp. 2: 1, Exp. 3: 5). Their
# sessions are kept in the chains (later participants' N- depended on them), but
# consciousness ratings are analysed from the first session only. Chronologically,
# the first session is always the one in the lower-numbered chain, or at the
# earlier position within the same chain (verified against session timestamps).
finalise <- function(df, dimension_levels) {
  df %>%
    mutate(consc_diff = conscPos - conscNeg,
           dimension = factor(dimension, levels = dimension_levels)) %>%
    group_by(subj_id) %>%
    mutate(first_session = chain_number * 1000 + participant_number ==
             min(chain_number * 1000 + participant_number)) %>%
    ungroup()
}

# %% Experiment 1 %%

# Chain 1 was run before chain numbers were logged, and two participants were
# affected by a syncing problem in data collection and are excluded. For the
# remaining participants, the logged participant number is shifted by one
# (except for two participants whose numbers were logged correctly).
exp1_chain1_excluded <- c('P0011', 'P0009')
exp1_chain1_correct_numbers <- c('P0012', 'P0010')

exp1_chain1 <- load_chain(1, 1) %>%
  filter(!(subj_id %in% exp1_chain1_excluded)) %>%
  mutate(participant_number = ifelse(subj_id %in% exp1_chain1_correct_numbers,
                                     participant_number,
                                     participant_number - 1L),
         subj_id = as.character(participant_number))

exp1_df <- bind_rows(exp1_chain1, lapply(2:5, function(i) load_chain(1, i))) %>%
  finalise(c('size', 'appearance', 'biology', 'unity',
             'pRichness', 'eRichness', 'time', 'self'))

write.csv(exp1_df, file.path(data_dir(1), 'all_data.csv'))

# %% Experiment 2 %%

exp2_df <- bind_rows(lapply(1:2, function(i) load_chain(2, i))) %>%
  finalise(c('limbs', 'blood', 'eyes', 'DNA',
             'deception', 'trace', 'discrimination', 'mirror'))

write.csv(exp2_df, file.path(data_dir(2), 'all_data.csv'))

# %% Experiment 3 %%

exp3_df <- bind_rows(lapply(1:3, function(i) load_chain(3, i))) %>%
  finalise(c('eyes', 'limbs', 'DNA', 'blood',
             'discrimination', 'trace', 'mirror', 'deception'))

write.csv(exp3_df, file.path(data_dir(3), 'all_data.csv'))
