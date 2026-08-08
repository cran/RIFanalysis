#' Print RIF analysis
#'
#' Prints a compact summary of a RIF analysis object.
#'
#' @param x Object of class `rif_analysis`.
#' @param ... Additional arguments.
#'
#' @return `x`, invisibly.
#'
#' @export
print.rif_analysis <- function(x, ...) {

  cat("RIF basic analysis\n")
  cat("------------------\n")
  cat("Rows:       ", nrow(x$data), "\n")
  cat("Groups:     ", length(unique(x$data$group)), "\n")
  cat("Types:      ", length(unique(x$data$type)), "\n")
  if (nrow(x$fit$df_KS) == 1) {
    cat("Alpha KS:   ", x$fit$df_KS$alfa, "\n")
    cat("Xmin KS:    ", x$fit$df_KS$Xmin, "\n")
    cat("KS stat:    ", x$fit$df_KS$Stat, "\n\n")
  } else {
    cat("\n")
  }

  print(x$fit$df_KS_boot)

  invisible(x)
}
