# PSY310 | 7. Intentional Binding: interval estimates, expected vs unexpected
# Guide: report the difference in interval estimates across the two levels of
# expectation for one participant (400 trials). No graph.
#
# There's no data file for this experiment in Downloads yet. When you have one,
# set DATA_FILE below (a PsychoPy .csv or an .xlsx) and check the column names.
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE    <- "intentional_binding_data.csv"   # change to your file's name
OUT_DIR      <- "R_output"
# Column names. NA = work it out from the usual PsychoPy names.
ESTIMATE_COL <- NA   # participant's typed estimate in ms (e.g. "estimate_ms", "textbox.text")
DELAY_COL    <- NA   # actual delay (e.g. "delay_ms", or "delay" in seconds)
COND_COL     <- NA   # expectation level (e.g. "expectation", "condition")
EXPECTED_LABELS   <- c("exp", "expected")
UNEXPECTED_LABELS <- c("unexp", "unexpected")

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

path <- find_data(DATA_FILE)
x <- if (grepl("\\.csv$", path, ignore.case = TRUE)) read.csv(path, colClasses = "character") else
  as.data.frame(rx(path, sheet = 1, col_types = "text"))
pick <- function(set, options, what) {
  if (!is.na(set)) return(set)
  hit <- intersect(options, names(x))
  if (!length(hit)) stop("Couldn't find the ", what, " column. Set it at the top of the script. Columns are: ",
                         paste(names(x), collapse = ", "))
  hit[1]
}
est_col   <- pick(ESTIMATE_COL, c("estimate_ms", "textbox.text", "estimate_box.text", "estimate", "slider.response"), "estimate")
delay_col <- pick(DELAY_COL, c("delay_ms", "delay"), "delay")
cond_col  <- pick(COND_COL, c("expectation", "condition"), "expectation")
cat("Using columns: estimate =", est_col, "| delay =", delay_col, "| expectation =", cond_col, "\n")

d <- data.frame(estimate = num(gsub("[^0-9.]", "", x[[est_col]])), delay = num(x[[delay_col]]),
                cond = tolower(trimws(x[[cond_col]])))
if (max(d$delay, na.rm = TRUE) < 10) d$delay <- d$delay * 1000      # seconds -> ms
d$cond <- ifelse(d$cond %in% EXPECTED_LABELS, "expected", ifelse(d$cond %in% UNEXPECTED_LABELS, "unexpected", NA))
d <- d[!is.na(d$estimate) & !is.na(d$delay) & !is.na(d$cond), ]
d$error <- d$estimate - d$delay           # negative = interval felt shorter (binding)
cat("Trials used:", nrow(d), "\n\n")

cells <- do.call(rbind, lapply(split(d, list(d$delay, d$cond), drop = TRUE), function(g)
  data.frame(delay_ms = g$delay[1], expectation = g$cond[1], n = nrow(g),
             mean_estimate_ms = round(mean(g$estimate), 1), sd = round(sd(g$estimate), 1),
             mean_error_ms = round(mean(g$error), 1))))
cells <- cells[order(cells$delay_ms, cells$expectation), ]
cat("Interval estimates by delay and expectation:\n"); print(cells, row.names = FALSE)

e <- d[d$cond == "expected", ]; u <- d[d$cond == "unexpected", ]
diff_est <- mean(u$estimate) - mean(e$estimate)
diff_err <- mean(u$error) - mean(e$error)
tt <- t.test(u$error, e$error)   # Welch t-test
cat(sprintf("\nMean estimate: expected = %.1f ms, unexpected = %.1f ms\n", mean(e$estimate), mean(u$estimate)))
cat(sprintf("DIFFERENCE (unexpected - expected) = %.1f ms\n", diff_est))
cat(sprintf("Using estimation error (estimate - actual delay), which adjusts for any difference in delays: %.1f ms\n", diff_err))
cat(sprintf("Welch t-test on errors: t(%.1f) = %.2f, p = %.4f\n", tt$parameter, tt$statistic, tt$p.value))
cat("A positive difference means expected outcomes were bound more tightly (felt sooner) to the action.\n")

save_csv(cells, "intentional_binding_cells.csv")
save_csv(data.frame(mean_expected_ms = round(mean(e$estimate), 1), mean_unexpected_ms = round(mean(u$estimate), 1),
                    difference_ms = round(diff_est, 1), difference_in_error_ms = round(diff_err, 1),
                    welch_t = round(tt$statistic, 3), df = round(tt$parameter, 1), p = round(tt$p.value, 4),
                    trials = nrow(d)), "intentional_binding_summary.csv")
