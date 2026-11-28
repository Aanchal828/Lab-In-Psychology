# PSY310 | 5. Word Priming (word-fragment completion)
# Guide: for each of 4 participants, the proportion of fragments completed with
# the target word for primed (old) and non-primed (new) words, and the priming
# score (old - new). No graphs.
#
# HOW TO RUN: open in RStudio, Session > Set Working Directory > To Source File
# Location, then click Source. Results go into the R_output folder.

# ---- Settings ----
DATA_FILE <- "Word priming analysis.xlsx"
OUT_DIR   <- "R_output"
SHEETS    <- "^part_"           # one sheet per participant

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

# "t-shirt", "T Shirt" and "tshirt" all count as the same answer.
clean <- function(x) gsub("[^a-z]", "", tolower(ifelse(is.na(x), "", x)))

sheets <- read_sheets(find_data(DATA_FILE), SHEETS)
words <- do.call(rbind, lapply(names(sheets), function(s) {
  x <- sheets[[s]]
  x <- x[!is.na(x[["Reference"]]) & x[["old_new"]] %in% c("old", "new"), ]
  data.frame(participant = s, fragment = x[["test_word"]], target = x[["Reference"]],
             type = x[["old_new"]], answer = x[["textbox.text"]],
             completed = clean(x[["textbox.text"]]) == clean(x[["Reference"]]))
}))

res <- do.call(rbind, lapply(split(words, words$participant), function(w) {
  o <- w[w$type == "old", ]; n <- w[w$type == "new", ]
  data.frame(participant = w$participant[1],
             old_completed = sum(o$completed), old_total = nrow(o), prop_primed = round(mean(o$completed), 3),
             new_completed = sum(n$completed), new_total = nrow(n), prop_nonprimed = round(mean(n$completed), 3),
             priming_score = round(mean(o$completed) - mean(n$completed), 3))
}))
print(res, row.names = FALSE)
cat("\nPriming score = proportion completed (primed) - proportion completed (non-primed).",
    "\nPositive = studied words were completed more often, i.e. evidence of priming.\n")
cat("\nAnswers that did not match the target word:\n")
print(words[!words$completed, c("participant", "fragment", "target", "type", "answer")], row.names = FALSE)

save_csv(res, "word_priming_results.csv")
save_csv(words, "word_priming_word_level.csv")
