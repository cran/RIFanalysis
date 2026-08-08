#' Print RIF Zipf table
#'
#' Prints a compact summary of a RIF Zipf table.
#'
#' @param x An object of class `rif_zipf_tbl`.
#' @param ... Additional arguments.
#'
#' @return `x`, invisibly.
#'
#' @export
print.rif_zipf_tbl <- function(x, ...) {

  cat("RIF Zipf table\n")
  cat("--------------\n")
  cat("Rows:   ", nrow(x), "\n")
  cat("Groups: ", length(unique(x$group)), "\n")
  cat("Types:  ", length(unique(x$type)), "\n\n")

  NextMethod()
}
