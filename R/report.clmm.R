#' @include report.lm.R
#' @export
report.clmm <- report.lm

#' @export
report_effectsize.clmm <- report_effectsize.lm

#' @export
report_table.clmm <- report_table.lm

#' @export
report_performance.clmm <- report_performance.lm

#' @export
report_statistics.clmm <- report_statistics.lm

#' @export
report_parameters.clmm <- report_parameters.lm

#' @export
report_intercept.clmm <- report_intercept.lm

#' @export
report_random.clmm <- function(x, ...) {
  random_text <- .text_random(x)
  if (!is.null(random_text)) {
    text_full <- paste0(random_text, " (", format_formula(x, "random"), ")")
  }

  as.report_random(text_full, summary = random_text, ...)
}


#' @export
report_model.clmm <- report_model.lm

#' @export
report_info.clmm <- report_info.lm

#' @export
report_text.clmm <- report_text.lm
