# PSY310 | 6. Delay Discounting: discounting value (k) for each participant
# Guide: report k for each of 4 participants (100 choices each). The geometric
# mean values must be in the analysis file along with k. No graphs.
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE <- "Delay Discounting Analysis sheet.xlsx"
OUT_DIR   <- "R_output"
SHEETS    <- "^parti_"          # one sheet per participant
LATER_KEY <- "l"                # key for the larger, later reward ("t" = today)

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

geomean <- function(v) exp(mean(log(v)))

sheets <- read_sheets(find_data(DATA_FILE), SHEETS)
trials_all <- list(); switches_all <- list(); res <- list()
for (s in names(sheets)) {
  x <- sheets[[s]]
  key_col <- grep("keys", names(x), value = TRUE)[1]
  d <- data.frame(today = num(x[["reward_today"]]), later = num(x[["future_reward"]]),
                  delay = num(x[["delay"]]), key = x[[key_col]])
  d <- d[!is.na(d$today) & !is.na(d$later) & !is.na(d$delay) & d$key %in% c("t", "l"), ]
  d$chose_later <- d$key == LATER_KEY
  # Indifference k for each choice: the k at which both options are worth the same
  # (hyperbolic model V = A / (1 + kD), so k = (later/today - 1) / delay).
  d$k <- (d$later / d$today - 1) / d$delay
  d <- d[order(d$k), ]; d$rank <- seq_len(nrow(d))

  # Switch points: neighbouring choices (sorted by k) where the choice changes.
  # Each switch point's value = geometric mean of the two k values on either side
  # (these are the geometric-mean values the guide wants in the analysis file).
  sw <- which(diff(d$chose_later) != 0)
  sw_tab <- data.frame(participant = s, k_before = d$k[sw], k_after = d$k[sw + 1],
                       choice_before = d$key[sw], choice_after = d$key[sw + 1],
                       geomean_k = mapply(function(a, b) geomean(c(a, b)), d$k[sw], d$k[sw + 1]))
  k_switch <- geomean(sw_tab$geomean_k)

  # Participant's k (Kirby, Petry & Bickel, 1999): the k that makes the most choices
  # consistent with the model (choose later whenever the item's k is above the
  # person's k). Each candidate is the geometric mean of two neighbouring item k
  # values; if several candidates tie, k is their geometric mean.
  cand <- c(d$k[1] / 2, sqrt(head(d$k, -1) * d$k[-1]), tail(d$k, 1) * 2)
  consist <- sapply(cand, function(kc) mean((d$k > kc) == d$chose_later))
  k_consist <- geomean(cand[consist == max(consist)])

  res[[s]] <- data.frame(participant = s, choices = nrow(d), pct_later = round(100 * mean(d$chose_later), 1),
                         k = signif(k_consist, 4), ln_k = round(log(k_consist), 3),
                         pct_consistent = round(100 * max(consist), 1),
                         n_switch_points = nrow(sw_tab), geomean_of_switch_points = signif(k_switch, 4))
  trials_all[[s]] <- cbind(participant = s, d); switches_all[[s]] <- sw_tab
}
res <- do.call(rbind, res)
cat("k = the k most consistent with the participant's choices (Kirby et al., 1999).\n")
cat("pct_consistent = % of choices that k explains. Below about 75% the choices were noisy.\n")
cat("geomean_of_switch_points = geometric mean of every switch-point geometric mean,\n")
cat("the approach in your Excel sheet (but using every switch point, not a hand-picked set).\n\n")
print(res, row.names = FALSE)
cat("\nLarger k = steeper discounting (more impulsive).\n")

save_csv(res, "delay_discounting_k.csv")
save_csv(do.call(rbind, switches_all), "delay_discounting_switch_points.csv")
save_csv(do.call(rbind, trials_all), "delay_discounting_trials_sorted.csv")
