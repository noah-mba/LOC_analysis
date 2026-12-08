# Noah Mba, noah.mba@fu-berlin.de
# 2026-12-07
#
# Main behavioral analyses (confirmatory, pre-registered: https://osf.io/h3qkx)
#
# Input : BIDS-formatted merged behavioral files (sub-XX/beh/*_label-merged_beh.csv)
#         produced by the data-curation scripts, plus subject_exclusions.json.
# Output: d' / accuracy per subject x condition, rm-ANOVA tables, descriptives,
#         Figure 2 (thesis style).
#
# Hypotheses (pre-registration, Part 1)
#   H1 (schema):     memory is better for schema-incongruent (SI) than
#                    schema-congruent (SC) trials.
#   H2 (perceptual): memory is better for perceptually incongruent (PI) than
#                    perceptually congruent (PC) trials.
#   Each is tested on two memory measures:
#     (a) cue recognition    -> hit rate on old trials
#     (b) ending recognition -> 4-AFC accuracy (chance = .25)
#   Overall cue-recognition d' per participant is tested against 0 as a
#   manipulation check.
#
# DEVIATION from the pre-registration: the pre-registration specifies d' for
# cue recognition. New (foil) sequences were never encoded and thus carry no
# schema/perceptual condition, so condition-specific false-alarm rates cannot
# be computed. Following Ortiz-Tudela et al. (2024) and the parent-project
# analysis, condition effects are tested on hit rates, and d' is computed
# once per participant (overall) and tested against zero.

#### 1. Configuration ----------------------------------------------------------
# Libraries
library(tidyverse)  
library(jsonlite)   # exclusion file
library(afex)       # repeated-measures ANOVA
library(emmeans)    # marginal means / directional follow-ups
? afex_options

# Setting paths
root_dir        <- "C:/Users/noahm/projects/loc_analysis"
bids_dir        <- file.path(root_dir, "data/bids")
exclusions_file <- file.path(root_dir, "data/derivatives/subject_exclusions.json")
out_dir         <- file.path(root_dir, "results/behavior")
fig_dir         <- file.path(root_dir, "results/behavior/figures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# Analysis settings
ALPHA       <- 0.05            
# Hautus (1995) log-linear correction: (k + 0.5) / (n + 1)
#   "extreme_only": only rates of exactly 0 or 1 are corrected (literal reading
#                   of the pre-registration: "when Hits and FA reach floor or ceiling")
DPRIME_CORRECTION <- "extreme_only"

# Load files
excluded <- fromJSON(exclusions_file)$behavioral_exclusions
excluded <- c(excluded, "15")  # sub-15: missing trials

files <- list.files(bids_dir, pattern = "_label-merged_beh\\.csv$",
                    recursive = TRUE, full.names = TRUE)
files <- files[str_detect(files, "[/\\\\]beh[/\\\\]")]

read_sub <- function(f) {
  d <- read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character()))
  d$subject <- str_match(basename(f), "^sub-(\\d+)_")[, 2]
  d
}

raw <- files %>%
  set_names() %>%
  map(read_sub) %>%
  bind_rows() %>%                    # bad_trial is missing in some files -> NA
  filter(!subject %in% excluded)

message("Loaded ", n_distinct(raw$subject), " subjects: ",
        paste(sort(unique(raw$subject)), collapse = ", "))
message("Excluded (json): ", paste(excluded, collapse = ", "))

#### 2. Clean and aggregate into a single dataframe ---------------------------
num_cols <- c("enc_low_prediction", "enc_high_prediction", "cue_recog_acc",
              "afc_acc", "afc_story_acc", "afc_sat_acc", "outcome_memory_acc")

data <- raw %>%
  # 1) drop rows flagged by 2_clean_data.R (duplicate cues, sub-09 to 12 only)
  mutate(bad_trial = coalesce(toupper(bad_trial) == "TRUE", FALSE)) |>
  filter(!bad_trial) %>%
  # 2) numeric conversion (missing values are empty cells -> NA)
  mutate(across(all_of(num_cols), as.numeric),
         said_old = cue_recog_response == "old")

message("Dropped ", sum(toupper(raw$bad_trial) == "TRUE", na.rm = TRUE),
        " flagged bad_trial rows")
# 6 FOILS that were falsely showed twice are dropped for each of the four participants

# Old trials carry the encoding condition; new trials are only used for FA
old <- data %>%
  filter(ret_trial_type == "old") %>%
  mutate(schema     = factor(if_else(enc_high_prediction == 1, "SI", "SC"), levels = c("SC", "SI")),
         perceptual = factor(if_else(enc_low_prediction  == 1, "PI", "PC"), levels = c("PC", "PI")))
new <- data %>% filter(ret_trial_type == "new")

# Sanity checks
cell_n <- old %>% count(subject, schema, perceptual) %>%
  pivot_wider(names_from = c(schema, perceptual), values_from = n)
print(cell_n, n = Inf)                        # should be 16 per cell (G2)
print(count(new, subject), n = Inf)          # should be 20 (G2)
stopifnot(!anyNA(old$schema), !anyNA(old$perceptual))

#### 2b. Calculate d prime (overall, per participant) -------------------------
# Identical to the parent project [https://doi.org/10.17605/OSF.IO/47JV2]:
# Hits = 'yes' (old) responses to old sequences.
# False alarms = 'yes' (old) responses to new sequences.
# Correction for floor/ceiling rates following Hautus (1995).
#
# d' is computed once per participant across all old and new trials (see
# deviation note in the header); condition effects use hit rates (below).

correct_rate <- function(k, n, method = DPRIME_CORRECTION) {
  raw_rate <- k / n
  loglin   <- (k + 0.5) / (n + 1)
  if (method == "all") loglin else if_else(raw_rate %in% c(0, 1), loglin, raw_rate)
}

fa <- new |>
  group_by(subject) |>
  summarise(n_new = n(), n_fa = sum(said_old), .groups = "drop") |>
  mutate(fa_rate = n_fa / n_new, fa_corr = correct_rate(n_fa, n_new))

dprime_overall <- old |>
  group_by(subject) |>
  summarise(n_old = n(), n_hit = sum(said_old), .groups = "drop") |>
  left_join(fa, by = "subject") |>
  mutate(hit_rate = n_hit / n_old,
         hit_corr = correct_rate(n_hit, n_old),
         dprime   = qnorm(hit_corr) - qnorm(fa_corr))

# Manipulation check: overall d' > 0 (one-sided one-sample t-test)
dprime_test <- t.test(dprime_overall$dprime, mu = 0, alternative = "greater")
dprime_d    <- mean(dprime_overall$dprime) / sd(dprime_overall$dprime)
print(dprime_test)
message(sprintf("Overall d': M = %.2f, SD = %.2f, Cohen's d = %.2f",
                mean(dprime_overall$dprime), sd(dprime_overall$dprime), dprime_d))
write_csv(dprime_overall, file.path(out_dir, "behavior_dprime_overall_R.csv"))

# Cue recognition: hit rate per subject x cell
hits <- old |>
  group_by(subject, schema, perceptual) |>
  summarise(n_old = n(), hit_rate = mean(said_old), .groups = "drop")

# Ending recognition: 4-AFC accuracy per subject x cell
afc <- old |>
  group_by(subject, schema, perceptual) |>
  summarise(afc_acc = mean(afc_acc, na.rm = TRUE),
            afc_story_acc = mean(afc_story_acc, na.rm = TRUE),
            afc_sat_acc = mean(afc_sat_acc, na.rm = TRUE),
            .groups = "drop")

cond <- hits |>
  left_join(afc, by = c("subject", "schema", "perceptual"))

write_csv(cond, file.path(out_dir, "behavior_condition_means_R.csv"))

#### 3. Repeated-measures ANOVA -----------------------------------------------
# 2x2 rmANOVA with action schema and perceptual manipulation as
# within-participant factors; once for cue recognition (hit rate), once for
# ending recognition (4-AFC accuracy).

run_anova <- function(dv) {
  d <- cond |> filter(!is.na(.data[[dv]]))
  complete <- d |> count(subject) |> filter(n == 4) |> pull(subject)
  d <- d |> filter(subject %in% complete)
  aov_ez(id = "subject", dv = dv, data = d, within = c("schema", "perceptual"))
}

measures <- c(hit_rate = "Cue recognition (hit rate)", afc_acc = "Ending recognition (4-AFC)")

anovas <- map(names(measures), run_anova) |> set_names(names(measures))

anova_table <- imap_dfr(anovas, \(m, dv) {
  nice(m, es = "pes", correction = "none") |>
    as_tibble() |>
    mutate(measure = measures[[dv]], n = length(unique(m$data$long$subject)), .before = 1)
})
print(anova_table)
write_csv(anova_table, file.path(out_dir, "behavior_rm_anova_R.csv"))

# Directional check for H1/H2: the F test is two-sided, so report the
# direction of each main effect (incongruent - congruent) with its CI.
directional <- imap_dfr(anovas, \(m, dv) {
  bind_rows(
    emmeans(m, ~ schema)     |> contrast(list("SI - SC" = c(-1, 1))) |> summary(infer = TRUE) |> as_tibble(),
    emmeans(m, ~ perceptual) |> contrast(list("PI - PC" = c(-1, 1))) |> summary(infer = TRUE) |> as_tibble()
  ) |> mutate(measure = measures[[dv]], .before = 1)
})
print(directional)

#### 4. Descriptive statistics and plots --------------------------------------
# Overall recognition (all old vs new trials)
dprime_overall |>
  summarise(across(c(hit_rate, fa_rate, dprime), list(mean = mean, sd = sd)))

# Marginal means +- SD per factor level (subject means first)
marginal <- function(factor) {
  cond |>
    group_by(subject, level = .data[[factor]]) |>
    summarise(across(c(hit_rate, afc_acc), mean), .groups = "drop") |>
    group_by(level) |>
    summarise(across(c(hit_rate, afc_acc), list(mean = mean, sd = sd)))
}
print(marginal("schema"))
print(marginal("perceptual"))

# --- Thesis style (mirrors thesis_style.py) ---------------------------------
# blue = schema factor, orange = perceptual factor; light = congruent,
# dark = incongruent. Light shades have < 3:1 contrast on white, so
# conditions are always labelled on the axis, never by colour alone.
COLORS  <- c(SC = "#5A9BE0", SI = "#1B4F9C", PC = "#EE8F3B", PI = "#A9480C")
NEUTRAL <- "#666666"
GRID    <- "#E0E0E0"

theme_thesis <- function() {
  theme_classic(base_size = 9, base_family = "Arial") +
    theme(plot.title   = element_text(size = 10),
          strip.text   = element_text(size = 10),
          strip.background = element_blank(),
          axis.title   = element_text(size = 9),
          axis.text    = element_text(size = 8, colour = "#333333"),
          axis.line    = element_line(colour = "#333333", linewidth = 0.4),
          axis.ticks   = element_line(colour = "#333333", linewidth = 0.4),
          legend.text  = element_text(size = 8),
          legend.key   = element_blank(),
          legend.background = element_blank(),
          panel.grid   = element_blank())
}

# --- Figure 2 ----------------------------------------------------------------
# Per measure: SC vs SI (schema main effect) and PC vs PI (perceptual main
# effect), each averaged over the other factor. Grey lines = participants,
# black = group mean +- SEM.
x_pos <- c(SC = 0, SI = 1, PC = 2.4, PI = 3.4)

set.seed(1)
jit <- tibble(subject = unique(cond$subject),
              jitter  = runif(length(unique(cond$subject)), -0.06, 0.06))

plot_df <- map_dfr(c("schema", "perceptual"), \(f) {
  cond |>
    group_by(subject, level = as.character(.data[[f]])) |>
    summarise(across(names(measures), mean), .groups = "drop") |>
    mutate(factor = f)
}) |>
  pivot_longer(names(measures), names_to = "measure", values_to = "value") |>
  mutate(measure = factor(measures[measure], levels = measures),
         x = x_pos[level]) |>
  left_join(jit, by = "subject")

summ_df <- plot_df |>
  group_by(measure, factor, level, x) |>
  summarise(mean = mean(value), sem = sd(value) / sqrt(n()), .groups = "drop")

# Chance line only where defined (4-AFC); a hit rate has no chance level
# without the false-alarm rate.
chance_df <- tibble(measure = factor(measures[2], levels = measures),
                    y = 0.25, label = "chance")

fig2 <- ggplot(plot_df, aes(x + jitter, value)) +
  geom_hline(data = chance_df, aes(yintercept = y),
             colour = NEUTRAL, linetype = "dashed", linewidth = 0.4) +
  geom_text(data = chance_df, aes(x = 3.9, y = y, label = label),
            inherit.aes = FALSE, hjust = 1, vjust = -0.4, size = 7 / .pt, colour = NEUTRAL) +
  geom_line(aes(group = interaction(subject, factor)),
            colour = NEUTRAL, alpha = 0.25, linewidth = 0.35) +
  geom_point(aes(fill = level), shape = 21, colour = "white", stroke = 0.3, size = 1.6) +
  geom_line(data = summ_df, aes(x, mean, group = factor), inherit.aes = FALSE,
            colour = "black", linewidth = 0.75) +
  geom_errorbar(data = summ_df, aes(x, ymin = mean - sem, ymax = mean + sem),
                inherit.aes = FALSE, width = 0.12, linewidth = 0.6) +
  geom_point(data = summ_df, aes(x, mean), inherit.aes = FALSE, size = 1.8) +
  scale_fill_manual(values = COLORS, guide = "none") +
  scale_x_continuous(breaks = x_pos, labels = names(x_pos), limits = c(-0.5, 3.9)) +
  scale_y_continuous(limits = c(0, 1.02), breaks = seq(0, 1, 0.25)) +
  facet_wrap(~ measure) +
  labs(x = NULL, y = "Proportion correct") +
  theme_thesis()

fig2
ggsave(file.path(fig_dir, "fig2_behavior.pdf"), fig2, width = 6.3, height = 2.8,
       units = "in", device = cairo_pdf)
ggsave(file.path(fig_dir, "fig2_behavior.png"), fig2, width = 6.3, height = 2.8,
       units = "in", dpi = 300)

#### 5. Reproducibility ---------------------------------------------------------
writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo_4_main_analyses.txt"))