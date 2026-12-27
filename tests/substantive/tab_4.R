# Substantive checks for Table 4 — Acemoglu, Johnson, Robinson (AER 2001)
#
# 2SLS (Panel A) and OLS (Panel C) coefficients for Average protection against
# expropriation risk, plus key Ns (p.1385). First-stage Panel B omitted from this
# pilot (ivreg objects expose second-stage only). Truth: truth/tab_4.csv.

#' @param object Named list of `ivreg` / `lm` fits from `make_tab_4()`.
substantive_check_tab_4 <- function(object) {
  claims <- load_step_truth()
  if (is.null(claims) || !nrow(claims)) {
    stop("Missing truth table for tab_4 (expected truth/tab_4.csv).", call. = FALSE)
  }
  got <- vapply(seq_len(nrow(claims)), function(i) {
    model <- claims$model[[i]]
    if (!model %in% names(object)) {
      stop("Model ", shQuote(model), " not in make_tab_4() object.", call. = FALSE)
    }
    model_term_stat(
      object[[model]],
      term = claims$term[[i]],
      statistic = claims$statistic[[i]]
    )
  }, numeric(1))
  compare_truth_claims(claims, got, label = "Table 4 published")
}
