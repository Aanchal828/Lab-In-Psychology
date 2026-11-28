# PSY310 | 2. Signal Detection: d' and criterion (c)
# Guide: report d' and c from one participant's data (100 trials).
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE <- "SD-Analysis File.xlsx"
OUT_DIR   <- "R_output"
YES_KEY   <- "up"                               # key that means "signal present"
is_signal <- function(tilt) tilt == 0           # which trials contain the signal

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
d <- data.frame(key = raw[["key_resp.keys"]], corr = num(raw[["key_resp.corr"]]), tilt = num(raw[["tilt"]]))
d <- d[!is.na(d$key) & !is.na(d$tilt), ]
d$signal <- is_signal(d$tilt)
d$yes    <- d$key == YES_KEY

# Check the coding against PsychoPy's own "correct" column.
agree <- mean((d$yes == d$signal) == (d$corr == 1))
cat("Trials:", nrow(d), "  Coding agrees with key_resp.corr on", round(100 * agree), "% of trials\n")
if (agree < .95) warning("YES_KEY / is_signal may be set the wrong way round. Check the settings at the top.")

hit  <- sum(d$signal & d$yes);  miss <- sum(d$signal & !d$yes)
fa   <- sum(!d$signal & d$yes); cr   <- sum(!d$signal & !d$yes)
H <- hit / (hit + miss); F <- fa / (fa + cr)

# If a rate is exactly 0 or 1, z is infinite, so use the log-linear correction
# (add 0.5 to every cell; Hautus, 1995). Not needed when no rate is 0 or 1.
corrected <- H %in% c(0, 1) || F %in% c(0, 1)
if (corrected) {
  H <- (hit + .5) / (hit + miss + 1); F <- (fa + .5) / (fa + cr + 1)
}
dprime <- qnorm(H) - qnorm(F)
crit   <- -(qnorm(H) + qnorm(F)) / 2

tab <- matrix(c(hit, miss, fa, cr), 2, byrow = TRUE,
              dimnames = list(c("Signal present", "Signal absent"), c("Respond YES", "Respond NO")))
print(tab)
cat(sprintf("\nHit rate = %.3f   False-alarm rate = %.3f%s\n", H, F, if (corrected) " (log-linear corrected)" else ""))
cat(sprintf("z(H) = %.3f   z(F) = %.3f\n", qnorm(H), qnorm(F)))
cat(sprintf("d' = %.3f\nc  = %.3f  (negative = liberal, more 'yes'; positive = conservative)\n", dprime, crit))

save_csv(data.frame(hits = hit, misses = miss, false_alarms = fa, correct_rejections = cr,
                    hit_rate = round(H, 4), fa_rate = round(F, 4), zH = round(qnorm(H), 4), zF = round(qnorm(F), 4),
                    d_prime = round(dprime, 3), criterion_c = round(crit, 3), loglinear_correction = corrected),
         "sdt_results.csv")
