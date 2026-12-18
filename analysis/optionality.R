# Written by an AI assistant using Copilot SDK in VS Code (by gpt-6.1-terra).

# Run from the repository root: LANG=en_US.UTF-8 Rscript analysis/optionality.R
# The outcome is whether a sentence contains a bracketed optional phrase.
# The model predicts it from the three categorical columns, with each verb held
# out in turn. Triple-specific rates are shrunk toward the training-set rate
# using five prior observations; the baseline uses that rate alone.
args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[1] else "docs/examples.csv"
if (!l10n_info()[["UTF-8"]]) {
  stop("A UTF-8 locale is required; for example, run with LANG=en_US.UTF-8.")
}
data <- read.csv(path, fileEncoding = "UTF-8", stringsAsFactors = FALSE)

has_preposition <- function(sentence, prep) {
  sentence <- gsub("[()]", "", sentence)
  contraction_map <- c(
    von = "vom", "in" = "im|ins", an = "am|ans", auf = "aufs",
    "über" = "übers", zu = "zum|zur", vor = "vorm"
  )
  if (prep == "ø") return(FALSE)
  contractions <- unname(contraction_map[prep])
  if (is.na(contractions)) contractions <- ""
  pattern <- paste0("(^|[[:space:]])", prep, "[[:space:]]+[^[:space:]]+")
  if (nzchar(contractions)) {
    pattern <- paste0(pattern, "|(^|[[:space:]])(", contractions, ")([[:space:][:punct:]]|$)")
  }
  grepl(pattern, sentence, perl = TRUE)
}

model <- function(d, y) {
  if (!length(y) || length(unique(y)) < 2) stop("Insufficient outcome variation")
  key <- interaction(d$PREP1, d$PREFIX, d$PREP2, drop = TRUE)
  d$key <- as.character(key)
  groups <- split(seq_len(nrow(d)), d$VERB)
  prediction <- baseline <- numeric(nrow(d))
  for (test in groups) {
    train <- setdiff(seq_len(nrow(d)), test)
    prior <- mean(y[train])
    baseline[test] <- prior
    for (i in test) {
      same <- train[d$key[train] == d$key[i]]
      prediction[i] <- (sum(y[same]) + 5 * prior) / (length(same) + 5)
    }
  }
  scores <- function(p) {
    predicted <- p >= 0.5
    c(accuracy = mean(predicted == y),
      sensitivity = mean(predicted[y]),
      specificity = mean(!predicted[!y]),
      brier = mean((p - y)^2))
  }
  print(round(rbind(baseline = scores(baseline), triple = scores(prediction)), 3))
}

evaluate <- function(d, example, prep_column) {
  marked <- grepl("[()]", d[[example]])
  present <- mapply(has_preposition, d[[example]], d[[prep_column]])
  cat("\n", example, ": all rows: ", nrow(d),
      "; marked: ", sum(marked),
      "; metadata preposition visibly present: ", sum(present),
      "; marked among those: ", sum(marked & present),
      "; marked outside those: ", sum(marked & !present), "\n", sep = "")
  cat("Leave-one-verb-out scores, all rows:\n")
  model(d, marked)

  # This conditional analysis excludes sentences with no visible counterpart
  # to the relevant metadata preposition; it is not a full syntactic parser.
  d <- d[present, , drop = FALSE]
  y <- marked[present]
  cat("Leave-one-verb-out scores, conditional on visible metadata preposition:\n")
  model(d, y)
  combinations <- aggregate(
    list(n = rep(1L, length(y)), optional = as.integer(y)),
    by = d[c("PREP1", "PREFIX", "PREP2")],
    FUN = sum
  )
  combinations$rate <- combinations$optional / combinations$n
  combinations <- combinations[combinations$n >= 5, ]
  combinations <- combinations[order(combinations$rate, -combinations$n), ]
  cat("Combinations with at least five observations (low and high rates):\n")
  print(unique(rbind(head(combinations, 8), tail(combinations, 8))), row.names = FALSE)
}

evaluate(data, "EXAMPLE1", "PREP1")
evaluate(data, "EXAMPLE2", "PREP2")
