# Substantive checks for Table 1 — Acemoglu, Johnson, Robinson (AER 2001)
#
# Published means/SDs/Ns for whole-world and base-sample columns (p.1377).
# Quartile columns omitted: MIT Stata notes mortality quartile cutpoints cannot
# be exactly recovered from the archived data. Truth: truth/tab_1.csv.

extract_tab_1_claim <- function(object, sample, variable, statistic) {
  block <- if (identical(sample, "whole_world")) {
    object$whole_world
  } else if (identical(sample, "base_sample")) {
    object$base_sample
  } else {
    stop("Unknown Table 1 sample locator: ", sample, call. = FALSE)
  }
  row <- block[block$Variable == variable, , drop = FALSE]
  if (!nrow(row)) {
    stop("Variable ", shQuote(variable), " not found in ", sample, ".", call. = FALSE)
  }
  if (!statistic %in% names(row)) {
    stop("Statistic ", shQuote(statistic), " not in Table 1 block.", call. = FALSE)
  }
  as.numeric(row[[statistic]][[1L]])
}

#' @param object List from `make_tab_1()` with whole_world / base_sample blocks.
substantive_check_tab_1 <- function(object) {
  claims <- load_step_truth()
  if (is.null(claims) || !nrow(claims)) {
    stop("Missing truth table for tab_1 (expected truth/tab_1.csv).", call. = FALSE)
  }
  got <- vapply(seq_len(nrow(claims)), function(i) {
    extract_tab_1_claim(
      object,
      sample = claims$sample[[i]],
      variable = claims$variable[[i]],
      statistic = claims$statistic[[i]]
    )
  }, numeric(1))
  compare_truth_claims(claims, got, label = "Table 1 published")
}
