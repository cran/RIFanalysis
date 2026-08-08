#' Print RIF data object
#'
#' Prints a compact summary of prepared RIF data.
#'
#' @param x An object of class `rif_tbl`.
#' @param ... Additional arguments.
#'
#' @return `x`, invisibly.
#'
#' @export
print.rif_tbl <- function(x, ...) {

  cat("RIF data object\n")
  cat("----------------\n")
  cat("Rows:   ", nrow(x), "\n")
  cat("Groups: ", length(unique(x$group)), "\n")
  cat("Types:  ", length(unique(x$type)), "\n\n")

  NextMethod()
}
