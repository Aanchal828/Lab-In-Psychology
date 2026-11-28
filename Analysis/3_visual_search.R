# PSY310 | 3. Visual Search: RT by set size and search slope
# Fixes the Excel sheet: each participant's mean is now computed separately for
# set size 5 and set size 10 (the sheet's formulas averaged both together).
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE <- "Visual Search Experiment.xlsx"
OUT_DIR   <- "R_output"
SHEETS    <- "^parti_"          # one sheet per participant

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
  ss_col <- intersect(c("num_distractor", "num_distr"), names(x))[1]
  data.frame(participant = s, set_size = num(x[[ss_col]]), rt_ms = 1000 * num(x[["mouse.time"]]))
}))
all <- all[all$set_size %in% c(5, 10) & !is.na(all$rt_ms), ]
# Rows with no data (blank in the sheet) are left out and counted below.
ps <- sort(unique(all$participant))
m <- function(p, k) mean(all$rt_ms[all$participant == p & all$set_size == k])
n <- function(p, k) sum(all$participant == p & all$set_size == k)
wide <- data.frame(participant = ps,
                   mean_RT_ms_5  = sapply(ps, m, k = 5),  n_trials_5  = sapply(ps, n, k = 5),
                   mean_RT_ms_10 = sapply(ps, m, k = 10), n_trials_10 = sapply(ps, n, k = 10))
wide$blank_rows <- 200 - wide$n_trials_5 - wide$n_trials_10
wide$slope_ms_per_item <- (wide$mean_RT_ms_10 - wide$mean_RT_ms_5) / 5
wide[, c(2, 4, 7)] <- round(wide[, c(2, 4, 7)], 1)
print(wide, row.names = FALSE)

g5 <- mean(wide$mean_RT_ms_5); g10 <- mean(wide$mean_RT_ms_10)
slope <- (g10 - g5) / (10 - 5)
cat(sprintf("\nGrand mean RT: set size 5 = %.1f ms, set size 10 = %.1f ms\n", g5, g10))
cat(sprintf("Search slope = %.1f ms per item\n", slope))
tt <- t.test(wide$mean_RT_ms_10, wide$mean_RT_ms_5, paired = TRUE)
cat(sprintf("Paired t-test (10 vs 5, n = %d): t(%d) = %.2f, p = %.4f\n",
            nrow(wide), tt$parameter, tt$statistic, tt$p.value))

save_csv(wide, "visual_search_participants.csv")
save_csv(data.frame(grand_mean_5 = round(g5, 1), grand_mean_10 = round(g10, 1), slope_ms_per_item = round(slope, 1),
                    t = round(tt$statistic, 3), df = tt$parameter, p = round(tt$p.value, 4)),
         "visual_search_summary.csv")

png(file.path(OUT_DIR, "visual_search_rt.png"), width = 900, height = 650, res = 120)
yl <- range(c(wide$mean_RT_ms_5, wide$mean_RT_ms_10))
plot(NA, xlim = c(4, 11), ylim = yl, xaxt = "n", xlab = "Set size (number of distractors)",
     ylab = "Mean RT (ms)", main = "Mean RT vs. set size")
axis(1, at = c(5, 10))
for (i in seq_len(nrow(wide))) lines(c(5, 10), c(wide$mean_RT_ms_5[i], wide$mean_RT_ms_10[i]), col = "grey70", type = "o", pch = 16, cex = .7)
lines(c(5, 10), c(g5, g10), type = "o", lwd = 3, pch = 16)
legend("topleft", c("each participant", sprintf("grand mean (slope %.1f ms/item)", slope)),
       col = c("grey70", "black"), lwd = c(1, 3), bty = "n")
invisible(dev.off()); cat("Saved", file.path(OUT_DIR, "visual_search_rt.png"), "\n")
