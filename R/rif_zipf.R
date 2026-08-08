#' Build Zipf table for RIF data
#'
#' Computes theoretical Zipf counts and related errors for prepared RIF data.
#'
#' @param data An object of class `rif_tbl`.
#' @param alpha_zipf Theoretical Zipf alpha value. Default is 1.
#'
#' @return An object of class `rif_zipf_tbl`.
#'
#' @export
rif_zipf <- function(
    data,
    alpha_zipf = 1
) {
    .data <- rlang::.data
    
    if (!inherits(data, "rif_tbl")) {
        stop("`data` must be an object of class `rif_tbl`.", call. = FALSE)
    }

    df_zipf <- data |>
        dplyr::group_by(.data$group, .data$type) |>
        dplyr::arrange(.data$rank, .by_group = TRUE) |>
        dplyr::mutate(
            relation = round(dplyr::first(.data$count) / .data$count, 3),
            zipfs = dplyr::if_else(
                .data$rank == 1,
                .data$count,
                round(dplyr::first(.data$count) / (.data$rank^alpha_zipf), 3)
            ),
            error = round(abs(.data$zipfs - .data$count) / .data$zipfs, 3)
        ) |>
        dplyr::ungroup()

    class(df_zipf) <- c("rif_zipf_tbl", class(df_zipf))

    df_zipf
}
