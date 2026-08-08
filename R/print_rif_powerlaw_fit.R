#' Print RIF power-law fit
#'
#' Prints a compact summary of a RIF power-law fit.
#'
#' @param x Object of class `rif_powerlaw_fit`.
#' @param ... Additional arguments.
#'
#' @return `x`, invisibly.
#'
#' @export
print.rif_powerlaw_fit <- function(x, ...) {

  cat("RIF power-law fit\n")
  cat("-----------------\n")
  cat("Number of factors:", nrow(x$data), "\n")
  if (nrow(x$df_KS) == 1) {
    cat("Alpha MLE-KS:     ", x$df_KS$alfa, "\n")
    cat("Xmin MLE-KS:      ", x$df_KS$Xmin, "\n")
    cat("KS statistic:     ", x$df_KS$Stat, "\n")
    cat("Bootstrap p-value:", x$df_boot$P_value, "\n\n")
  } else {
    cat("Types:            ", nrow(x$df_KS), "\n\n")
  }

  print(x$df_KS_boot)

  invisible(x)
}
