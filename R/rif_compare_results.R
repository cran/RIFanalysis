#' Create comparative RIF results
#'
#' Creates comparative RIF tables from two `rif_compute_results()`
#' objects for subsequent export, visualization, and analysis.
#'
#' @param rif_results1 An object of class `rif_results`.
#' @param rif_results2 An object of class `rif_results`.
#'
#' @return An object of class `rif_compare_results`.
#'
#' @export
rif_compare_results <- function(rif_results1, rif_results2) {
    if (!inherits(rif_results1, "rif_results")) {
        stop("`rif_results1` must be an object of class `rif_results`.", call. = FALSE)
    }

    if (!inherits(rif_results2, "rif_results")) {
        stop("`rif_results2` must be an object of class `rif_results`.", call. = FALSE)
    }

    validate_group_column <- function(df) {
        if (!"Group" %in% names(df)) {
            stop("The input tables must contain a `Group` column.", call. = FALSE)
        }

        df
    }

    group1_ks <- validate_group_column(rif_results1$ks)
    group1_bootstrap <- validate_group_column(rif_results1$bootstrap)

    group2_ks <- validate_group_column(rif_results2$ks)
    group2_bootstrap <- validate_group_column(rif_results2$bootstrap)

    all1 <- validate_group_column(rif_results1$all_results)
    all2 <- validate_group_column(rif_results2$all_results)

    df_all <- dplyr::bind_rows(
        all1,
        all2
    )

    out <- list(
        group1_ks = group1_ks,
        group1_bootstrap = group1_bootstrap,
        group2_ks = group2_ks,
        group2_bootstrap = group2_bootstrap,
        all_results = df_all
    )

    class(out) <- "rif_compare_results"

    out
}
