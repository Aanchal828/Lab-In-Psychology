# PSY310 | 1. Adaptive Staircase: difference threshold (JND)
# Guide: average of the last five 1-to-0 reversals, from one participant's data.
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE <- "Adaptive Staircase Analysis File.xlsx"
OUT_DIR   <- "R_output"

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

raw <- as.data.frame(rx(find_data(DATA_FILE), sheet = 1, col_types = "text"))
d <- data.frame(intensity = num(raw[["stair.intensity"]]),
                correct   = num(raw[["stair.response"]]),
                tilt      = num(raw[["tilt"]]),
                rt        = num(raw[["key_resp.rt"]]))
d <- d[!is.na(d$intensity) & !is.na(d$correct), ]   # drops the analysis notes under the data
d$trial <- seq_len(nrow(d))
cat("Trials:", nrow(d), "  Accuracy:", round(100 * mean(d$correct), 1), "%\n")

# A 1-to-0 reversal = a correct response (1) followed by an error (0).
# The reversal value is the tilt on that error trial (this is how PsychoPy's
# staircase records reversal intensities).
d$rev_1_to_0 <- c(FALSE, head(d$correct, -1) == 1 & d$correct[-1] == 0)
rev   <- d[d$rev_1_to_0, c("trial", "intensity", "correct")]
last5 <- tail(rev, 5)
jnd   <- mean(last5$intensity)

# Your Excel sheet averaged different values (2.5, 1.5, 1.5, 2, 1.5 = 1.8): the
# tilt the staircase stepped UP to after each error, i.e. the next correct trial.
# Shown for comparison so you can check which one your instructor wants.
peak_vals <- tail(sapply(rev$trial, function(t) {
  nxt <- which(d$trial > t & d$correct == 1)[1]; d$intensity[nxt] }), 5)

cat("\nAll 1-to-0 reversals:\n"); print(rev, row.names = FALSE)
cat("\nLast five 1-to-0 reversal tilts:", last5$intensity, "\n")
cat("DIFFERENCE THRESHOLD (JND) =", round(jnd, 3), "degrees\n")
cat("(For comparison, the tilt stepped up to after each of those errors averages", round(mean(peak_vals), 3),
    "deg. That is how your Excel sheet got 1.8.)\n")

save_csv(data.frame(trials = nrow(d), accuracy_pct = round(100 * mean(d$correct), 1),
                    n_reversals_1_to_0 = nrow(rev),
                    last5_reversal_tilts = paste(last5$intensity, collapse = ", "),
                    JND_deg = round(jnd, 3),
                    stepped_up_tilt_mean_deg = round(mean(peak_vals), 3)),
         "staircase_results.csv")
save_csv(rev, "staircase_reversals.csv")

png(file.path(OUT_DIR, "staircase_track.png"), width = 1000, height = 500, res = 120)
plot(d$trial, d$intensity, type = "o", pch = 16, cex = .5, xlab = "Trial", ylab = "Tilt (degrees)",
     main = "Adaptive staircase track")
points(last5$trial, last5$intensity, col = "red", pch = 15, cex = 1.2)
abline(h = jnd, lty = 2, col = "grey40")
legend("topright", c("tilt on each trial", "last five 1-to-0 reversals", sprintf("JND = %.2f deg", jnd)),
       col = c("black", "red", "grey40"), pch = c(16, 15, NA), lty = c(1, NA, 2), bty = "n")
invisible(dev.off()); cat("Saved", file.path(OUT_DIR, "staircase_track.png"), "\n")
