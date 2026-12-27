# Substantive checks for Table 2 — Acemoglu, Johnson, Robinson (AER 2001)
#
# Headline OLS coefficients/SEs/Ns for Average protection against expropriation
# (Table 2, p.1379). Partial coverage; col (4) continent-dummy spec omitted
# (archived coef diverges ~0.04 from print). Truth: truth/tab_2.csv.

#' @param object Named list of `lm` fits from `make_tab_2()`.
substantive_check_tab_2 <- function(object) {
  claims <- load_step_truth()
  if (is.null(claims) || !nrow(claims)) {
    stop("Missing truth table for tab_2 (expected truth/tab_2.csv).", call. = FALSE)
  }
  got <- vapply(seq_len(nrow(claims)), function(i) {
    column <- claims$column[[i]]
    if (!column %in% names(object)) {
      stop("Model column ", shQuote(column), " not in make_tab_2() object.", call. = FALSE)
    }
    model_term_stat(
      object[[column]],
      term = claims$term[[i]],
      statistic = claims$statistic[[i]]
    )
  }, numeric(1))
  compare_truth_claims(claims, got, label = "Table 2 published")
}
