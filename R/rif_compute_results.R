#' Compute RIF results for all methods
#'
#' Computes RIF tables for MLE-KS and Bootstrapping.
#'
#' @param x An object of class `rif_analysis`.
#' @param digits Number of decimal places.
#'
#' @return An object of class `rif_results`.
#'
#' @export
rif_compute_results <- function(
    x,
    digits = 3
) {
    rif_ks <- rif_compute(
        x = x,
        method = "MLE-KS",
        digits = digits
    )

    rif_boot <- rif_compute(
        x = x,
        method = "Bootstrapping",
        digits = digits
    )

    df_all <- dplyr::bind_rows(
        rif_ks,
        rif_boot
    )

    result <- list(
        ks = rif_ks,
        bootstrap = rif_boot,
        all_results = df_all
    )

    class(result) <- "rif_results"

    result
}
