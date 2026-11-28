# PSY310 | 4. Sequence Learning (motor serial reaction time)
# Guide: mean RT difference between sequential and random conditions (5
# participants), plus a plot of how RT changes across trials.
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE    <- "Motor Sequence Excel.xlsx"
OUT_DIR      <- "R_output"
SHEETS       <- "^p[0-9]+$"     # one sheet per participant (p1 ... p5)
CORRECT_ONLY <- TRUE            # use correct trials only (this matches your Excel sheet)

# ---- Shared setup (same in every script) ---------------------------------
# Install readxl the first time if it's missing.
if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
library(readxl)
rx <- function(...) suppressMessages(read_excel(...))

# Finds the data file: first next to where you are working, then in Downloads.
find_data <- function(f) {
  cands <- c(f,
             file.path(Sys.getenv("USERPROFILE"), "Downloads", f),
             file.path(path.expand("~"), "Downloads", f),
             file.path(dirname(path.expand("~")), "Downloads", f))
  hit <- cands[file.exists(cands)]
  if (!length(hit)) stop("Can't find '", f, "'. Put it in the same folder as this script, ",
                         "or set DATA_FILE at the top to the file's full path.")
  hit[1]
}
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
dir.create(OUT_DIR, showWarnings = FALSE)
save_csv <- function(df, name) {
  p <- file.path(OUT_DIR, name); write.csv(df, p, row.names = FALSE); cat("Saved", p, "\n")
}
read_sheets <- function(path, pattern) {
  sh <- excel_sheets(path); sh <- sh[grepl(pattern, sh)]
  if (!length(sh)) stop("No sheets matching '", pattern, "' in ", basename(path))
  setNames(lapply(sh, function(s) as.data.frame(rx(path, sheet = s, col_types = "text"))), sh)
}
# --------------------------------------------------------------------------

sheets <- read_sheets(find_data(DATA_FILE), SHEETS)
all <- do.call(rbind, lapply(names(sheets), function(s) {
  x <- sheets[[s]]
  seq_rows <- !is.na(num(x[["trials.thisN"]]))     # first loop = sequential
  ran_rows <- !is.na(num(x[["trials_2.thisN"]]))   # second loop = random
  rep_n <- ifelse(seq_rows, num(x[["trials.thisRepN"]]), num(x[["trials_2.thisRepN"]]))
  out <- data.frame(participant = s,
                    condition = ifelse(seq_rows, "sequential", ifelse(ran_rows, "random", NA)),
                    cycle = rep_n + 1,               # each cycle = one pass through the 4 positions
                    rt_ms = 1000 * num(x[["key_resp.rt"]]),
                    correct = num(x[["key_resp.corr"]]))
  out[!is.na(out$condition) & !is.na(out$rt_ms), ]
}))
acc <- aggregate(correct ~ participant + condition, all, function(v) round(100 * mean(v), 1))
if (CORRECT_ONLY) all <- all[all$correct == 1, ]

pm <- aggregate(rt_ms ~ participant + condition, all, mean)
wide <- reshape(pm, idvar = "participant", timevar = "condition", direction = "wide")
names(wide) <- sub("rt_ms.", "mean_RT_ms_", names(wide))
wide$difference_random_minus_seq <- wide$mean_RT_ms_random - wide$mean_RT_ms_sequential
acc_w <- reshape(acc, idvar = "participant", timevar = "condition", direction = "wide")
names(acc_w) <- sub("correct.", "accuracy_pct_", names(acc_w))
wide <- merge(wide, acc_w, by = "participant")
wide[, 2:4] <- round(wide[, 2:4], 1)
print(wide, row.names = FALSE)

gs <- mean(wide$mean_RT_ms_sequential); gr <- mean(wide$mean_RT_ms_random)
cat(sprintf("\nGrand mean RT: sequential = %.1f ms, random = %.1f ms\n", gs, gr))
cat(sprintf("MEAN DIFFERENCE (random - sequential) = %.1f ms\n", gr - gs))
tt <- t.test(wide$mean_RT_ms_random, wide$mean_RT_ms_sequential, paired = TRUE)
cat(sprintf("Paired t-test (n = %d): t(%d) = %.2f, p = %.4f\n", nrow(wide), tt$parameter, tt$statistic, tt$p.value))

save_csv(wide, "sequence_participants.csv")
save_csv(data.frame(grand_mean_sequential = round(gs, 1), grand_mean_random = round(gr, 1),
                    mean_difference = round(gr - gs, 1), t = round(tt$statistic, 3), df = tt$parameter,
                    p = round(tt$p.value, 4), correct_only = CORRECT_ONLY),
         "sequence_summary.csv")

# RT across trials: mean of all participants for each cycle of 4 trials.
cyc <- aggregate(rt_ms ~ condition + cycle, all, mean)
save_csv(cyc, "sequence_rt_by_cycle.csv")
png(file.path(OUT_DIR, "sequence_rt_across_trials.png"), width = 1000, height = 600, res = 120)
s <- cyc[cyc$condition == "sequential", ]; r <- cyc[cyc$condition == "random", ]
plot(s$cycle, s$rt_ms, type = "o", pch = 16, col = "steelblue", ylim = range(cyc$rt_ms),
     xlab = "Cycle (each cycle = 4 trials)", ylab = "Mean RT (ms)", main = "Change in RT across trials")
lines(r$cycle, r$rt_ms, type = "o", pch = 17, col = "darkorange")
legend("topright", c("Sequential", "Random"), col = c("steelblue", "darkorange"), pch = c(16, 17), lty = 1, bty = "n")
invisible(dev.off()); cat("Saved", file.path(OUT_DIR, "sequence_rt_across_trials.png"), "\n")
