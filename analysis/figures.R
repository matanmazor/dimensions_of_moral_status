# Figure functions for docs/dimensions.Rmd.
# Each function takes data frames created in the manuscript and returns a
# ggplot/patchwork object. Fig. 1 (design schematic) is a static image.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(ggrepel)
  library(patchwork)
  library(ggh4x)
})

se <- function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))

stars <- function(p) {
  dplyr::case_when(p < .001 ~ '***', p < .01 ~ '**', p < .05 ~ '*', TRUE ~ '')
}

title_theme <- theme(plot.title = element_text(size = 13),
                     plot.title.position = 'plot')

# ---- dimension labels and colours ------------------------------------------

exp1_dims <- c('pRichness', 'eRichness', 'unity', 'time', 'self',
               'size', 'appearance', 'biology')
exp1_colors <- c('#DDCB77', '#CC6677', '#AA4599', '#882155',
                 '#F69679', '#12783D', '#44AA99', '#89CCED')
exp1_labels_long <- c('phenomenal richness', 'evaluative richness', 'unity',
                      'temporality', 'selfhood', 'size',
                      'physical resemblance', 'biological resemblance')
exp1_labels_short <- c('phenomenal', 'evaluative', 'unity', 'temporality',
                       'selfhood', 'size', 'physical', 'biological')

exp23_dims <- c('discrimination', 'trace', 'mirror', 'deception',
                'DNA', 'blood', 'eyes', 'limbs')
exp23_colors <- c('#DDCB77', '#DDCB77', '#F69679', '#F69679',
                  '#89CCED', '#89CCED', '#44AA99', '#44AA99')
exp23_labels_long <- c('discrimination learning', 'trace conditioning',
                       'mirror recognition', 'hiding', 'DNA', 'blood colour',
                       'eye configuration', 'number of limbs')
exp23_labels_short <- c('discrimination', 'trace', 'mirror', 'hiding',
                        'DNA', 'blood', 'eyes', 'limbs')

# ---- consciousness ratings (violins) ---------------------------------------

# long_df: one row per participant x dimension x species (Pos/Neg), column consc.
# main_diff: one row per participant, one column per dimension (Pos - Neg).
consc_violins <- function(long_df, main_diff, dims, labels, colors, alphas) {
  p_corr <- sapply(dims, function(d) min(1, t.test(main_diff[[d]])$p.value * length(dims)))
  star_df <- data.frame(dimension = factor(labels, levels = labels),
                        label = stars(p_corr))

  plot_df <- long_df %>%
    distinct(subj_id, dimension, species, .keep_all = TRUE) %>%
    mutate(dimension = factor(dimension, levels = dims, labels = labels),
           species = factor(species, levels = c('Pos', 'Neg'))) %>%
    group_by(dimension, species) %>%
    mutate(mean_consc = mean(consc), sem = se(consc)) %>%
    ungroup()

  summary_df <- plot_df %>% distinct(dimension, species, mean_consc, sem)

  ggplot(plot_df, aes(x = dimension, y = consc)) +
    geom_violin(aes(fill = dimension, alpha = species),
                position = position_dodge(0.9), color = 'black',
                linewidth = 0.3, scale = 'width') +
    geom_point(data = summary_df, aes(y = mean_consc, group = species),
               position = position_dodge(0.9), size = 2) +
    geom_errorbar(data = summary_df,
                  aes(y = mean_consc, ymin = mean_consc - sem,
                      ymax = mean_consc + sem, group = species),
                  width = .2, position = position_dodge(0.9)) +
    geom_text(data = summary_df,
              aes(y = 50, label = ifelse(species == 'Pos', '+', '-'), group = species),
              position = position_dodge(0.9), size = 3) +
    geom_text(data = star_df, aes(y = 104, label = label), size = 6) +
    scale_x_discrete(labels = function(x) gsub(' ', '\n', x)) +
    scale_fill_manual(values = colors) +
    scale_alpha_manual(values = alphas) +
    coord_cartesian(ylim = c(48, 107), expand = FALSE) +
    labs(x = NULL, y = 'Consciousness Rating') +
    theme_classic() +
    theme(legend.position = 'none') +
    title_theme
}

fig_consc1 <- function(exp1.long_df, exp1.main_diff) {
  consc_violins(exp1.long_df, exp1.main_diff, exp1_dims, exp1_labels_long,
                exp1_colors, c(0.5, 0.2)) +
    ggtitle('Exp. 1: consciousness ratings')
}

# ---- consciousness vs. moral status (scatter) ------------------------------

relation_scatter <- function(relation_df, dims, labels, colors, self_dims, xmax) {
  relation_df %>%
    mutate(isself = dimension %in% self_dims,
           dimension = factor(dimension, levels = dims, labels = labels)) %>%
    ggplot(aes(x = consc_diff, y = numNeg)) +
    geom_hline(yintercept = 10, linetype = 'dashed') +
    geom_point(aes(fill = dimension), size = 3, alpha = 0.5, shape = 21, color = 'white') +
    geom_text_repel(aes(label = dimension, color = isself), seed = 1) +
    labs(x = 'Difference in consciousness ratings (%)',
         y = 'Number of feature-negative aliens') +
    scale_color_manual(values = c('FALSE' = '#000000', 'TRUE' = '#E41A1C')) +
    scale_fill_manual(values = colors) +
    xlim(0, xmax) +
    theme_classic() +
    theme(legend.position = 'none') +
    title_theme +
    ggtitle('perceived consciousness versus moral status')
}

# ---- Exp. 1 results ---------------------------------------------------------

staircase_schematic <- function() {
  pts <- data.frame(x = 1:4, y = c(10, 11, 12, 11), s = paste0('s', 1:4),
                    choice = c('save the yuks', 'save the yuks',
                               'save the chubs', 'save the chubs'))
  ggplot(pts, aes(x, y)) +
    geom_hline(yintercept = c(9, 11, 12), color = 'grey80') +
    geom_hline(yintercept = 10) +
    geom_line(data = rbind(pts[, c('x', 'y')], data.frame(x = 5, y = 10)),
              color = 'grey75') +
    geom_point(size = 7, color = 'grey80') +
    geom_text(aes(label = s), nudge_y = -0.6) +
    geom_text(aes(label = choice), nudge_x = 0.35, nudge_y = 0.45) +
    annotate('segment', x = pts$x + 0.7, xend = pts$x + 0.7,
             y = pts$y + ifelse(pts$choice == 'save the yuks', 0.15, 0.55),
             yend = pts$y + ifelse(pts$choice == 'save the yuks', 0.6, 0.1),
             arrow = arrow(length = unit(0.12, 'cm'))) +
    annotate('text', x = 5.25, y = 10.1, label = '. . .', size = 8, fontface = 'bold') +
    annotate('text', x = 3.1, y = 13, size = 4.5, fontface = 'italic',
             label = 'Would you rather save 10 yuks or X chubs from the fire?') +
    scale_y_continuous(breaks = 9:12) +
    scale_x_continuous(limits = c(0.8, 5.5)) +
    coord_cartesian(ylim = c(8.8, 13.1)) +
    labs(x = NULL, y = 'number of chubs') +
    theme_classic() +
    theme(axis.line = element_blank(), axis.ticks = element_blank(),
          axis.text.x = element_blank()) +
    title_theme +
    ggtitle('fire decision-making: illustration')
}

exp1_chains <- function(exp1.mwj_df, exp1.end_of_chain, two_sided_null) {
  p_null <- sapply(exp1_dims, function(d)
    mean(two_sided_null >= abs(exp1.end_of_chain[[d]] - 10) - 1e-9))
  star_df <- data.frame(dimension = factor(exp1_labels_long, levels = exp1_labels_long),
                        label = stars(p_null))

  df <- exp1.mwj_df %>%
    mutate(dimension = factor(dimension, levels = exp1_dims, labels = exp1_labels_long))

  ggplot(df, aes(x = participant_number + 0.05 * chain_number, y = numNegPost,
                 group = chain_number)) +
    annotate('rect', xmin = 9.75, xmax = 10.5, ymin = -Inf, ymax = Inf,
             alpha = 0.2, fill = 'slateblue') +
    geom_hline(yintercept = 10) +
    geom_line() +
    geom_point(size = 2, alpha = 0.25, stroke = 0) +
    geom_text(data = star_df, aes(x = 10.1, y = Inf, label = label),
              inherit.aes = FALSE, vjust = 1.1, size = 4) +
    facet_wrap2(~dimension, ncol = 2,
                strip = strip_themed(background_x = elem_list_rect(
                  fill = scales::alpha(exp1_colors, 0.45)))) +
    scale_x_continuous(breaks = 1:10) +
    scale_y_continuous(breaks = seq(8, 18, 2)) +
    labs(x = 'Participant number', y = 'Number of feature-negative aliens') +
    theme_bw() +
    theme(panel.grid.minor = element_blank()) +
    title_theme +
    ggtitle('Exp. 1: fire decision-making chains')
}

fig_exp1 <- function(exp1.mwj_df, exp1.end_of_chain, exp1.relation_df, two_sided_null) {
  scatter <- relation_scatter(exp1.relation_df, exp1_dims, exp1_labels_short,
                              exp1_colors, 'self', 20)
  staircase_schematic() /
    (exp1_chains(exp1.mwj_df, exp1.end_of_chain, two_sided_null) |
       (plot_spacer() / scatter / plot_spacer() + plot_layout(heights = c(1, 4, 1)))) +
    plot_layout(heights = c(1, 3.2)) +
    plot_annotation(tag_levels = list(c('A', 'B', '', 'C', '')))
}

# ---- Exp. 2 and 3 results ---------------------------------------------------

chain_histograms <- function(mwj_df, burn_in, exp_label) {
  df <- mwj_df %>%
    filter(participant_number > burn_in) %>%
    mutate(chain_number = factor(chain_number),
           dimension = factor(dimension, levels = exp23_dims, labels = exp23_labels_long))
  ggplot(df, aes(x = numNegPost, fill = chain_number)) +
    geom_histogram(alpha = 0.45, position = 'identity', binwidth = 1) +
    geom_vline(xintercept = 10) +
    facet_grid2(dimension ~ ., switch = 'y',
                strip = strip_themed(background_y = elem_list_rect(
                  fill = scales::alpha(exp23_colors, 0.6), colour = NA, linewidth = 0))) +
    labs(y = 'Feature', x = 'Number of feature-negative aliens') +
    theme_classic() +
    theme(axis.ticks.y = element_blank(), axis.text.y = element_blank(),
          axis.line.y = element_blank(), legend.position = 'none',
          strip.text.y.left = element_text(angle = 0),
          strip.placement = 'outside') +
    title_theme +
    ggtitle(sprintf('%s: fire decision-making chains', exp_label))
}

fig_exp23 <- function(long_df, main_diff, mwj_df, relation_df, burn_in, exp_label, xmax) {
  violins <- consc_violins(long_df, main_diff, exp23_dims, exp23_labels_long,
                           exp23_colors, c(0.7, 0.3)) +
    ggtitle(sprintf('%s: consciousness ratings', exp_label))
  scatter <- relation_scatter(relation_df, exp23_dims, exp23_labels_short,
                              exp23_colors, c('mirror', 'deception'), xmax)
  violins /
    (chain_histograms(mwj_df, burn_in, exp_label) |
       (plot_spacer() / scatter / plot_spacer() + plot_layout(heights = c(1, 4, 1)))) +
    plot_layout(heights = c(1, 1.6)) +
    plot_annotation(tag_levels = list(c('A', 'B', '', 'C', '')))
}

# ---- Exp. 4 -------------------------------------------------------------------

fig_exp4 <- function(data_clean) {
  summary_data <- data_clean %>%
    count(condition, choice) %>%
    group_by(condition) %>%
    mutate(total = sum(n), proportion = n / total) %>%
    rowwise() %>%
    mutate(ci_lower = prop.test(n, total)$conf.int[1],
           ci_upper = prop.test(n, total)$conf.int[2]) %>%
    ungroup()

  species_labels <- c('Species X' = 'Perceptual Discrimination',
                      'Species Y' = 'Mirror Self-recognition')
  condition_labels <- c(consciousness = 'Which is more conscious?',
                        fire = 'Which would you save from a fire?')

  ggplot(summary_data, aes(x = choice, y = proportion, group = 1)) +
    geom_line() +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.1) +
    geom_point(size = 3) +
    facet_wrap(~condition, labeller = labeller(condition = as_labeller(condition_labels))) +
    scale_x_discrete(labels = function(x) stringr::str_wrap(unname(species_labels[x]), width = 20)) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(x = '', y = 'Proportion') +
    theme_minimal()
}

# ---- human-like biology -----------------------------------------------------

# df: trials for a single dimension, with columns mwj (pos/neg), conscPos,
# conscNeg, consc_diff. stats_df: the rows used for the statistical tests.
biology_bars <- function(df, stats_df, species_labels, saved_labels, ylab = TRUE) {
  p_pos <- t.test(stats_df$consc_diff[stats_df$mwj == 'pos'])$p.value
  p_neg <- t.test(stats_df$consc_diff[stats_df$mwj == 'neg'])$p.value
  p_int <- t.test(consc_diff ~ mwj, stats_df)$p.value
  ns <- function(p) ifelse(stars(p) == '', 'n.s.', stars(p))

  bars <- df %>%
    pivot_longer(c(conscPos, conscNeg), names_to = 'species', values_to = 'consc') %>%
    group_by(mwj, species) %>%
    summarise(m = mean(consc), sem = se(consc), .groups = 'drop') %>%
    mutate(mwj = factor(mwj, levels = c('pos', 'neg'), labels = saved_labels),
           species = factor(species, levels = c('conscPos', 'conscNeg'),
                            labels = species_labels))

  grp_top <- bars %>% group_by(mwj) %>% summarise(top = max(m + sem)) %>% pull(top)
  bracket_y <- max(grp_top) + 4

  ggplot(bars, aes(x = mwj, y = m, fill = species)) +
    geom_col(color = 'black', position = position_dodge(0.9), width = 0.9) +
    geom_errorbar(aes(ymin = m - sem, ymax = m + sem), width = .2,
                  position = position_dodge(.9)) +
    geom_text(aes(y = 51, label = species), position = position_dodge(0.9),
              angle = 90, hjust = 0, size = 3) +
    annotate('text', x = 1:2, y = grp_top + 1.5,
             label = c(ns(p_pos), ns(p_neg)), size = 5) +
    annotate('segment', x = c(1, 1, 2), xend = c(1, 2, 2),
             y = c(bracket_y - 1, bracket_y, bracket_y),
             yend = c(bracket_y, bracket_y, bracket_y - 1)) +
    annotate('text', x = 1.5, y = bracket_y + 1.2, label = ns(p_int), size = 5) +
    scale_fill_manual(values = c('#999999', '#FFFFFF')) +
    coord_cartesian(ylim = c(50, bracket_y + 2.5)) +
    labs(x = NULL, y = if (ylab) 'Consciousness rating' else NULL) +
    theme_classic() +
    theme(legend.position = 'none', axis.text.x = element_text(size = 9))
}

fig_biology <- function(exp1_df, exp1.mwj_df, exp2_df, exp2.mwj_df, exp3_df, exp3.mwj_df) {
  hl <- c('human-like', 'non-human-like')
  blood <- c('red blood', 'yellow blood')
  dna_saved <- c('saved\nhuman-like\nDNA', 'saved\nnon-human-like\nDNA')
  blood_saved <- c('saved\nred blood', 'saved\nyellow blood')
  pick <- function(df, d) df %>% filter(dimension == d)

  e1 <- biology_bars(pick(exp1_df, 'biology'), pick(exp1.mwj_df, 'biology'),
                     hl, c('saved\nhuman-like', 'saved\nnon-human-like')) +
    ggtitle('Exp. 1: human-like biology')
  e2_dna <- biology_bars(pick(exp2_df, 'DNA'), pick(exp2.mwj_df, 'DNA'), hl, dna_saved) +
    ggtitle('Exp. 2')
  e3_dna <- biology_bars(pick(exp3_df, 'DNA'), pick(exp3.mwj_df, 'DNA'), hl, dna_saved, FALSE) +
    ggtitle('Exp. 3 (pre-registered)')
  e2_blood <- biology_bars(pick(exp2_df, 'blood'), pick(exp2.mwj_df, 'blood'), blood, blood_saved) +
    ggtitle(' ')
  e3_blood <- biology_bars(pick(exp3_df, 'blood'), pick(exp3.mwj_df, 'blood'), blood, blood_saved, FALSE) +
    ggtitle(' ')

  (plot_spacer() / e1 / plot_spacer() + plot_layout(heights = c(1, 2, 1))) |
    biology_brace() |
    ((e2_dna | e3_dna) / (e2_blood | e3_blood)) +
    plot_layout(widths = c(1.1, 0.45, 2))
}

# Curly brace linking the Exp. 1 panel (tip, left) to the DNA (top) and
# blood-colour (bottom) rows of Exp. 2 and 3 (arms, right).
# rx/ry are the horizontal/vertical radii of the brace's curves (in panel units;
# the panel is tall and narrow, so ry < rx gives round-looking curves).
biology_brace <- function(y_top = 0.74, y_tip = 0.5, x_mid = 0.5, rx = 0.3, ry = 0.07) {
  y_bottom <- 2 * y_tip - y_top
  arc <- function(cx, cy, from, to) {
    a <- seq(from, to, length.out = 50)
    data.frame(x = cx + rx * cos(a), y = cy + ry * sin(a))
  }
  upper <- rbind(data.frame(x = 1, y = y_top),
                 arc(x_mid + rx, y_top - ry, pi / 2, pi),
                 arc(x_mid - rx, y_tip + ry, 0, -pi / 2),
                 data.frame(x = 0, y = y_tip))
  lower <- upper %>% mutate(y = 2 * y_tip - y)   # mirror image of the upper half
  ggplot() +
    geom_path(data = upper, aes(x, y), linewidth = 0.8, lineend = 'round') +
    geom_path(data = lower, aes(x, y), linewidth = 0.8, lineend = 'round') +
    annotate('text', x = 0.72, y = y_top + 0.035, label = 'DNA bases', size = 6) +
    annotate('text', x = 0.72, y = y_bottom - 0.035, label = 'blood colour', size = 6) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = 'off') +
    theme_void()
}
