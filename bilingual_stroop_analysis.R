# =============================================================================
# PSY310 Solo Project: Bilingual (English-Hindi) Stroop task
# Analysis script
#
# Design: 2 (Language: English, Hindi) x 2 (Congruency: congruent, incongruent)
#         within-subjects; block order counterbalanced (group A = English first,
#         group B = Hindi first). 144 trials per participant (72 per language:
#         24 congruent + 48 incongruent).
#
# What the script does
#   1. Reads every PsychoPy CSV in the experiment's data folder and keeps only
#      complete runs (144 trials). Incomplete files from crashed runs are skipped.
#   2. Applies the exclusion rules from the ethics application:
#        - reaction times (RTs) are analysed on correct trials only
#        - RTs below 200 ms are removed
#        - RTs more than 2.5 SD from the participant's own mean are removed
#   3. Computes cell means (RT and accuracy) per participant.
#   4. Runs a 2 x 2 repeated-measures ANOVA on RT and on accuracy, one-sample
#      t tests for the Stroop effect in each language, and a paired t test
#      comparing the Stroop effect between languages (with 95% CIs and dz).
#   5. Checks block order descriptively.
#   6. Saves tables (CSV) and figures (PNG) to the output folder.
#
# How to run
#   Open this file in RStudio and click "Source", or from a terminal run
#       Rscript bilingual_stroop_analysis.R
#   from inside the Report/Analysis folder. Packages needed: ggplot2
#   (install.packages("ggplot2")). ragg is used for figures if installed.
# =============================================================================

suppressPackageStartupMessages(library(ggplot2))

# ---- Paths ------------------------------------------------------------------
# The script lives in <project>/Report/Analysis; the PsychoPy data are in
# <project>/data. Work out the script's folder so the paths work from RStudio
# and from Rscript.
get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grep("^--file=", args)])
  if (length(f) == 1) return(dirname(normalizePath(f)))
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    p <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(p)) return(dirname(normalizePath(p)))
  }
  getwd()
}
script_dir <- get_script_dir()
data_dir   <- normalizePath(file.path(script_dir, "..", "..", "data"),
                            mustWork = FALSE)
out_dir    <- file.path(script_dir, "output")
dir.create(out_dir, showWarnings = FALSE)
if (!dir.exists(data_dir)) stop("Data folder not found: ", data_dir)

N_TRIALS   <- 144    # trials in a complete run
RT_MIN     <- 0.200  # s
SD_CUTOFF  <- 2.5

# Font that can show Devanagari (only used in the trial-sequence figure)
hindi_font <- if (.Platform$OS.type == "windows") "Nirmala UI" else "FreeSans"

save_png <- function(plot, file, width, height) {
  path <- file.path(out_dir, file)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(path, plot, width = width, height = height, dpi = 300,
           device = ragg::agg_png, bg = "white")
  } else {
    ggsave(path, plot, width = width, height = height, dpi = 300, bg = "white")
  }
}

# ---- 1. Read data -------------------------------------------------------------
files <- list.files(data_dir, pattern = "\\.csv$", full.names = TRUE)

read_one <- function(f) {
  d <- read.csv(f, check.names = FALSE, fileEncoding = "UTF-8-BOM",
                stringsAsFactors = FALSE)
  if (!"trials.thisN" %in% names(d)) return(NULL)
  t <- d[!is.na(d[["trials.thisN"]]) & d$language %in% c("english", "hindi"), ]
  if (nrow(t) != N_TRIALS) {
    message("Skipping incomplete file (", nrow(t), " trials): ", basename(f))
    return(NULL)
  }
  t$block_pos <- ifelse(t$language == t$language[1], 1L, 2L)
  data.frame(
    participant = sprintf("P%s", t$participant),
    group       = t$group,
    order       = ifelse(t$group == "A", "English first", "Hindi first"),
    block_pos   = t$block_pos,
    trial       = seq_len(nrow(t)),
    language    = factor(ifelse(t$language == "english", "English", "Hindi"),
                         levels = c("English", "Hindi")),
    congruency  = factor(ifelse(t$Congruent == 1, "Congruent", "Incongruent"),
                         levels = c("Congruent", "Incongruent")),
    word        = t$word,
    ink         = t$wordColor,
    key         = t[["resp.keys"]],
    correct     = as.integer(t[["resp.corr"]]),
    rt          = as.numeric(t[["resp.rt"]]),
    stringsAsFactors = FALSE
  )
}

trials <- do.call(rbind, lapply(files, read_one))
if (is.null(trials)) stop("No complete data files found in ", data_dir)
trials$participant <- factor(trials$participant)
n_pp <- nlevels(trials$participant)
cat("Complete participants:", n_pp, "\n")
print(table(trials$participant, trials$group))
write.csv(trials, file.path(out_dir, "stroop_trials_all.csv"), row.names = FALSE)

# ---- 2. Exclusions ----------------------------------------------------------
trials$too_fast <- trials$rt < RT_MIN
# 2.5 SD rule: participant's mean and SD over correct trials that are >= 200 ms
ok <- trials$correct == 1 & !trials$too_fast
pp_mean <- tapply(trials$rt[ok], trials$participant[ok], mean)
pp_sd   <- tapply(trials$rt[ok], trials$participant[ok], sd)
trials$outlier <- abs(trials$rt - pp_mean[as.character(trials$participant)]) >
                  SD_CUTOFF * pp_sd[as.character(trials$participant)]
trials$rt_keep <- trials$correct == 1 & !trials$too_fast & !trials$outlier

excl <- do.call(rbind, lapply(split(trials, trials$participant), function(d) {
  data.frame(participant = d$participant[1], group = d$group[1],
             trials = nrow(d),
             errors = sum(d$correct == 0),
             correct_too_fast = sum(d$correct == 1 & d$too_fast),
             correct_outliers = sum(d$correct == 1 & !d$too_fast & d$outlier),
             rt_trials_kept = sum(d$rt_keep),
             pct_rt_kept = round(100 * mean(d$rt_keep), 1),
             upper_cutoff_s = round(pp_mean[as.character(d$participant[1])] +
                              SD_CUTOFF * pp_sd[as.character(d$participant[1])], 2))
}))
cat("\nExclusions per participant:\n"); print(excl, row.names = FALSE)
write.csv(excl, file.path(out_dir, "table_exclusions.csv"), row.names = FALSE)

# ---- 3. Cell means per participant ------------------------------------------
rt_dat <- trials[trials$rt_keep, ]
cell_rt  <- aggregate(rt ~ participant + group + language + congruency,
                      data = rt_dat, FUN = mean)
cell_rt$rt_ms <- cell_rt$rt * 1000
cell_med <- aggregate(rt ~ participant + language + congruency,
                      data = rt_dat, FUN = median)
cell_acc <- aggregate(correct ~ participant + group + language + congruency,
                      data = trials, FUN = mean)
cell_acc$acc_pct <- 100 * cell_acc$correct

cells <- merge(cell_rt[, c("participant", "group", "language", "congruency", "rt_ms")],
               cell_acc[, c("participant", "language", "congruency", "acc_pct")])
cells <- merge(cells, setNames(cell_med, c("participant", "language", "congruency",
                                          "median_rt")))
cells$median_rt_ms <- cells$median_rt * 1000; cells$median_rt <- NULL
cells <- cells[order(cells$participant, cells$language, cells$congruency), ]
write.csv(cells, file.path(out_dir, "participant_cell_means.csv"), row.names = FALSE)

# ---- Descriptive table (Table 1) --------------------------------------------
ci95 <- function(x) qt(.975, length(x) - 1) * sd(x) / sqrt(length(x))
desc <- do.call(rbind, lapply(split(cells, list(cells$language, cells$congruency)),
  function(d) data.frame(
    language = d$language[1], congruency = d$congruency[1], n = nrow(d),
    rt_mean_ms = mean(d$rt_ms), rt_sd_ms = sd(d$rt_ms),
    rt_ci95_ms = ci95(d$rt_ms),
    median_rt_ms = mean(d$median_rt_ms),
    acc_mean_pct = mean(d$acc_pct), acc_sd_pct = sd(d$acc_pct))))
desc <- desc[order(desc$language, desc$congruency), ]
cat("\nTable 1. Descriptives (participant means):\n")
print(format(desc, digits = 3), row.names = FALSE)
write.csv(within(desc, {
  rt_mean_ms <- round(rt_mean_ms); rt_sd_ms <- round(rt_sd_ms)
  rt_ci95_ms <- round(rt_ci95_ms); median_rt_ms <- round(median_rt_ms)
  acc_mean_pct <- round(acc_mean_pct, 1); acc_sd_pct <- round(acc_sd_pct, 1)
}), file.path(out_dir, "table1_descriptives.csv"), row.names = FALSE)

# ---- 4. Repeated-measures ANOVAs --------------------------------------------
rm_anova <- function(dv, data) {
  f <- as.formula(paste(dv, "~ language * congruency +",
                        "Error(participant / (language * congruency))"))
  s <- summary(aov(f, data = data))
  rows <- list(c("Error: participant:language", "language"),
               c("Error: participant:congruency", "congruency"),
               c("Error: participant:language:congruency", "language:congruency"))
  do.call(rbind, lapply(rows, function(r) {
    tab <- s[[r[1]]][[1]]
    rn  <- trimws(rownames(tab))
    eff <- tab[rn == r[2], ]; err <- tab[rn == "Residuals", ]
    data.frame(dv = dv,
               effect = c(language = "Language", congruency = "Congruency",
                          `language:congruency` = "Language x Congruency")[r[2]],
               df1 = eff$Df, df2 = err$Df,
               F = eff$`F value`, p = eff$`Pr(>F)`,
               partial_eta_sq = eff$`Sum Sq` / (eff$`Sum Sq` + err$`Sum Sq`))
  }))
}
anova_rt  <- rm_anova("rt_ms", cells)
anova_acc <- rm_anova("acc_pct", cells)
anova_tab <- rbind(anova_rt, anova_acc)
cat("\nTable 2. Repeated-measures ANOVAs:\n")
print(format(anova_tab, digits = 3), row.names = FALSE)
write.csv(transform(anova_tab, F = round(F, 2), p = round(p, 3),
                    partial_eta_sq = round(partial_eta_sq, 2)),
          file.path(out_dir, "table2_anova.csv"), row.names = FALSE)

# ---- Stroop effects (incongruent - congruent) --------------------------------
stroop <- do.call(rbind, lapply(split(cells, cells$participant), function(d) {
  g <- function(lang, cong, v) d[d$language == lang & d$congruency == cong, v]
  data.frame(participant = d$participant[1], group = d$group[1],
             order = ifelse(d$group[1] == "A", "English first", "Hindi first"),
             eng_con_ms = g("English", "Congruent", "rt_ms"),
             eng_inc_ms = g("English", "Incongruent", "rt_ms"),
             hin_con_ms = g("Hindi", "Congruent", "rt_ms"),
             hin_inc_ms = g("Hindi", "Incongruent", "rt_ms"),
             stroop_eng_ms = g("English", "Incongruent", "rt_ms") -
                             g("English", "Congruent", "rt_ms"),
             stroop_hin_ms = g("Hindi", "Incongruent", "rt_ms") -
                             g("Hindi", "Congruent", "rt_ms"),
             stroop_eng_acc = g("English", "Incongruent", "acc_pct") -
                              g("English", "Congruent", "acc_pct"),
             stroop_hin_acc = g("Hindi", "Incongruent", "acc_pct") -
                              g("Hindi", "Congruent", "acc_pct"),
             mean_rt_eng_ms = mean(d$rt_ms[d$language == "English"]),
             mean_rt_hin_ms = mean(d$rt_ms[d$language == "Hindi"]))
}))
stroop$stroop_diff_ms <- stroop$stroop_eng_ms - stroop$stroop_hin_ms
cat("\nTable 3. Stroop effect per participant (ms):\n")
print(format(stroop, digits = 3), row.names = FALSE)
write.csv(cbind(stroop[, 1:3], round(stroop[, -(1:3)], 1)),
          file.path(out_dir, "table3_stroop_by_participant.csv"), row.names = FALSE)

# t tests with 95% CI and Cohen's dz
t_row <- function(label, x, y = NULL) {
  tt <- if (is.null(y)) t.test(x) else t.test(x, y, paired = TRUE)
  diff <- if (is.null(y)) x else x - y
  data.frame(test = label, mean_diff = mean(diff), sd_diff = sd(diff),
             ci_low = tt$conf.int[1], ci_high = tt$conf.int[2],
             t = unname(tt$statistic), df = unname(tt$parameter),
             p = tt$p.value, dz = mean(diff) / sd(diff))
}
ttests <- rbind(
  t_row("Stroop effect, English (RT, ms) vs 0", stroop$stroop_eng_ms),
  t_row("Stroop effect, Hindi (RT, ms) vs 0", stroop$stroop_hin_ms),
  t_row("Stroop effect English vs Hindi (RT, ms)", stroop$stroop_eng_ms,
        stroop$stroop_hin_ms),
  t_row("Overall RT English vs Hindi (ms)", stroop$mean_rt_eng_ms,
        stroop$mean_rt_hin_ms),
  t_row("Accuracy Stroop effect, English (%) vs 0", stroop$stroop_eng_acc),
  t_row("Accuracy Stroop effect, Hindi (%) vs 0", stroop$stroop_hin_acc)
)
cat("\nTable 4. t tests:\n"); print(format(ttests, digits = 3), row.names = FALSE)
write.csv(cbind(test = ttests$test, round(ttests[, -1], 3)),
          file.path(out_dir, "table4_ttests.csv"), row.names = FALSE)

# ---- Robustness: same ANOVA on median RTs ------------------------------------
cells_med <- cells; cells_med$rt_ms <- cells_med$median_rt_ms
anova_med <- rm_anova("rt_ms", cells_med); anova_med$dv <- "median_rt_ms"
cat("\nRobustness: ANOVA on median RTs:\n")
print(format(anova_med, digits = 3), row.names = FALSE)
write.csv(transform(anova_med, F = round(F, 2), p = round(p, 3),
                    partial_eta_sq = round(partial_eta_sq, 2)),
          file.path(out_dir, "anova_median_rt.csv"), row.names = FALSE)

# ---- Sensitivity analysis (not in the ethics plan) ----------------------------
# Some RTs were very long (up to ~29 s), so the 2.5 SD rule removed few of them.
# As a check, repeat the RT analysis with a fixed window of 200-3000 ms, a
# common trimming rule for Stroop tasks.
RT_MAX_FIXED <- 3.0
sens_dat <- trials[trials$correct == 1 & trials$rt >= RT_MIN &
                   trials$rt <= RT_MAX_FIXED, ]
cat("\nSensitivity: correct trials kept with 200-3000 ms window:",
    nrow(sens_dat), "of", sum(trials$correct == 1), "\n")
sens_cells <- aggregate(rt ~ participant + language + congruency,
                        data = sens_dat, FUN = mean)
sens_cells$rt_ms <- sens_cells$rt * 1000
anova_sens <- rm_anova("rt_ms", sens_cells); anova_sens$dv <- "rt_ms_200_3000"
sg <- function(lang, cong) {
  x <- sens_cells[sens_cells$language == lang & sens_cells$congruency == cong, ]
  x$rt_ms[order(x$participant)]
}
sens_eng <- sg("English", "Incongruent") - sg("English", "Congruent")
sens_hin <- sg("Hindi", "Incongruent") - sg("Hindi", "Congruent")
sens_t <- rbind(t_row("Stroop effect, English (200-3000 ms) vs 0", sens_eng),
                t_row("Stroop effect, Hindi (200-3000 ms) vs 0", sens_hin),
                t_row("Stroop effect English vs Hindi (200-3000 ms)",
                      sens_eng, sens_hin))
sens_desc <- aggregate(rt_ms ~ language + congruency, data = sens_cells,
                       FUN = function(x) c(mean = mean(x), sd = sd(x)))
sens_desc <- do.call(data.frame, sens_desc)
cat("Sensitivity descriptives:\n"); print(format(sens_desc, digits = 4))
cat("Sensitivity ANOVA:\n"); print(format(anova_sens, digits = 3), row.names = FALSE)
cat("Sensitivity t tests:\n"); print(format(sens_t, digits = 3), row.names = FALSE)
write.csv(data.frame(participant = levels(trials$participant),
                     stroop_eng_ms = round(sens_eng), stroop_hin_ms = round(sens_hin)),
          file.path(out_dir, "sensitivity_stroop_by_participant.csv"), row.names = FALSE)
write.csv(rbind(
  data.frame(analysis = "ANOVA", term = anova_sens$effect,
             stat = round(anova_sens$F, 2), df = paste(anova_sens$df1, anova_sens$df2, sep = ","),
             p = round(anova_sens$p, 3), effect_size = round(anova_sens$partial_eta_sq, 2),
             mean_diff = NA, ci_low = NA, ci_high = NA),
  data.frame(analysis = "t test", term = sens_t$test, stat = round(sens_t$t, 2),
             df = sens_t$df, p = round(sens_t$p, 3), effect_size = round(sens_t$dz, 2),
             mean_diff = round(sens_t$mean_diff), ci_low = round(sens_t$ci_low),
             ci_high = round(sens_t$ci_high))),
  file.path(out_dir, "table6_sensitivity_200_3000ms.csv"), row.names = FALSE)
write.csv(transform(sens_desc, rt_ms.mean = round(rt_ms.mean), rt_ms.sd = round(rt_ms.sd)),
          file.path(out_dir, "sensitivity_descriptives.csv"), row.names = FALSE)

# ---- 5. Block order (descriptive) --------------------------------------------
order_tab <- do.call(rbind, lapply(
  split(trials, list(trials$order, trials$language, trials$block_pos), drop = TRUE),
  function(d) data.frame(order = d$order[1], language = d$language[1],
                         block = d$block_pos[1],
                         n_participants = length(unique(d$participant)),
                         mean_rt_ms = 1000 * mean(d$rt[d$rt_keep]),
                         accuracy_pct = 100 * mean(d$correct))))
order_tab <- order_tab[order(order_tab$order, order_tab$block), ]
cat("\nBlock order (descriptive):\n"); print(format(order_tab, digits = 3), row.names = FALSE)
write.csv(transform(order_tab, mean_rt_ms = round(mean_rt_ms),
                    accuracy_pct = round(accuracy_pct, 1)),
          file.path(out_dir, "table5_block_order.csv"), row.names = FALSE)

pos_tab <- aggregate(cbind(rt_ms = rt * 1000) ~ participant + block_pos,
                     data = rt_dat, FUN = mean)
pos_w <- reshape(pos_tab, idvar = "participant", timevar = "block_pos",
                 direction = "wide")
pos_t <- t_row("First vs second block RT (ms)", pos_w$rt_ms.1, pos_w$rt_ms.2)
cat("\nPractice effect (first - second block):\n"); print(format(pos_t, digits = 3))
write.csv(cbind(test = pos_t$test, round(pos_t[, -1], 3)),
          file.path(out_dir, "block_position_ttest.csv"), row.names = FALSE)

# ---- 6. Figures ---------------------------------------------------------------
theme_apa <- theme_classic(base_size = 12, base_family = "") +
  theme(legend.position = "top", strip.background = element_blank(),
        strip.text = element_text(face = "bold", size = 12),
        axis.text = element_text(colour = "black"))
cong_cols <- c(Congruent = "#4C72B0", Incongruent = "#DD8452")
pd <- position_dodge(width = 0.25)

# Figure 2: mean correct RT
fig_rt <- ggplot(cells, aes(congruency, rt_ms)) +
  geom_line(aes(group = participant), colour = "grey70", linewidth = 0.5) +
  geom_point(colour = "grey60", size = 1.6) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", linewidth = 1) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.12,
               linewidth = 0.7) +
  stat_summary(aes(fill = congruency), fun = mean, geom = "point", size = 3.5,
               shape = 21, colour = "black") +
  facet_wrap(~ language) +
  scale_fill_manual(values = cong_cols, guide = "none") +
  labs(x = "Congruency", y = "Mean RT on correct trials (ms)") +
  theme_apa
save_png(fig_rt, "fig2_rt_by_condition.png", 6.5, 4)

# Figure 3: accuracy
fig_acc <- ggplot(cells, aes(congruency, acc_pct)) +
  geom_line(aes(group = participant), colour = "grey70", linewidth = 0.5) +
  geom_point(colour = "grey60", size = 1.6) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", linewidth = 1) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.12,
               linewidth = 0.7) +
  stat_summary(aes(fill = congruency), fun = mean, geom = "point", size = 3.5,
               shape = 21, colour = "black") +
  facet_wrap(~ language) +
  scale_fill_manual(values = cong_cols, guide = "none") +
  coord_cartesian(ylim = c(50, 100)) +
  labs(x = "Congruency", y = "Accuracy (% correct)") +
  theme_apa
save_png(fig_acc, "fig3_accuracy_by_condition.png", 6.5, 4)

# Figure 4: Stroop effect per participant, English vs Hindi, under the planned
# trimming rule (2.5 SD) and the 200-3000 ms sensitivity window
method_lab <- c("Planned trimming (2.5 SD)", "Sensitivity window (200-3000 ms)")
se_long <- rbind(
  data.frame(participant = stroop$participant, order = stroop$order,
             method = method_lab[1], language = "English", effect = stroop$stroop_eng_ms),
  data.frame(participant = stroop$participant, order = stroop$order,
             method = method_lab[1], language = "Hindi", effect = stroop$stroop_hin_ms),
  data.frame(participant = stroop$participant, order = stroop$order,
             method = method_lab[2], language = "English", effect = sens_eng),
  data.frame(participant = stroop$participant, order = stroop$order,
             method = method_lab[2], language = "Hindi", effect = sens_hin))
se_long$method <- factor(se_long$method, levels = method_lab)
fig_se <- ggplot(se_long, aes(language, effect)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_line(aes(group = participant, colour = order), linewidth = 0.6) +
  geom_point(aes(colour = order, shape = order), size = 2.5) +
  geom_text(data = se_long[se_long$language == "English", ],
            aes(label = participant, colour = order), nudge_x = -0.14,
            size = 3, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.3, linewidth = 0.4) +
  facet_wrap(~ method, scales = "free_y") +
  scale_colour_manual(values = c(`English first` = "#4C72B0",
                                 `Hindi first` = "#C44E52"), name = "Block order") +
  scale_shape_manual(values = c(`English first` = 16, `Hindi first` = 17),
                     name = "Block order") +
  labs(x = "Language", y = "Stroop effect (incongruent - congruent RT, ms)") +
  theme_apa + theme(strip.text = element_text(face = "bold", size = 10))
save_png(fig_se, "fig4_stroop_effect_by_participant.png", 7, 4.5)

# Figure 1: trial sequence (schematic)
screens <- data.frame(
  id = 1:3, x = c(0, 3.2, 6.4), y = c(0, -1.2, -2.4),
  label = c("Key reminder\n0.5 s", "Colour word\nuntil key press",
            "Feedback\n1 s"))
key_txt <- "red = LEFT, green = DOWN, blue = RIGHT"
fig_trial <- ggplot() +
  geom_rect(data = screens, aes(xmin = x, xmax = x + 4, ymin = y, ymax = y + 2.6),
            fill = "grey55", colour = "black") +
  geom_text(data = screens, aes(x = x + 2, y = y + 2.3), label = key_txt,
            colour = "white", size = 2.1) +
  annotate("text", x = 3.2 + 2, y = -1.2 + 1.2, label = "लाल",
           colour = "#1f4fff", size = 9, family = hindi_font) +
  annotate("text", x = 6.4 + 2, y = -2.4 + 1.2, label = "Correct!",
           colour = "white", size = 5) +
  geom_text(data = screens, aes(x = x + 2, y = y - 0.45, label = label),
            size = 3.3, lineheight = 0.9) +
  annotate("segment", x = 0, xend = 10.8, y = -4.1, yend = -4.1,
           arrow = arrow(length = unit(0.25, "cm")), colour = "grey30") +
  annotate("text", x = 10.9, y = -4.1, label = "time", hjust = 0, size = 3.3,
           colour = "grey30") +
  coord_equal(xlim = c(-0.3, 11.6), ylim = c(-4.3, 2.8)) +
  theme_void()
save_png(fig_trial, "fig1_trial_sequence.png", 6.5, 3.6)

cat("\nAll outputs saved in:", out_dir, "\n")
