#' Print RIF results
#'
#' Prints a compact summary of RIF result tables.
#'
#' @param x Object of class `rif_results`.
#' @param ... Additional arguments.
#'
#' @return `x`, invisibly.
#'
#' @export
print.rif_results <- function(x, ...) {

  cat("RIF computation results\n")
  cat("-----------------------\n")
  cat("KS rows:   ", nrow(x$ks), "\n")
  cat("BOOT rows: ", nrow(x$bootstrap), "\n")
  cat("ALL rows:  ", nrow(x$all_results), "\n\n")

  print(utils::head(x$all_results, 10))

  invisible(x)
}
