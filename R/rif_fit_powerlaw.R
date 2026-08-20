#' Fit power-law model for RIF data
#'
#' Fits MLE-KS and bootstrap power-law summaries for RIF count data.
#'
#' @param data A `rif_tbl` object or a data frame with a count column.
#' @param count_col Count column name.
#' @param group_col Optional group column name.
#' @param group Optional group value.
#' @param type_col Optional type column name.
#' @param type Optional type value.
#' @param no_of_sims Number of bootstrap simulations.
#' @param threads Number of threads.
#' @param seed Random seed.
#' @param bootstrap_engine Bootstrap engine. `"manual"` is the recommended
#' default. `"poweRlaw"` is deprecated and will be removed in version 1.0.0.
#'
#' @return An object of class `rif_powerlaw_fit`.
#'
#' @export
rif_fit_powerlaw <- function(
    data,
    count_col = "count",
    group_col = "group",
    group = NULL,
    type_col = "type",
    type = NULL,
    no_of_sims = 1000,
    threads = 1,
    seed = 123,
    bootstrap_engine = c("manual", "poweRlaw")
) {
    df <- data
    .data <- rlang::.data
    .env <- rlang::.env

    bootstrap_engine <- match.arg(bootstrap_engine)

    if (!is.null(group) && group_col %in% names(df)) {
        df <- dplyr::filter(df, .data[[group_col]] == .env$group)
    }

    if (!is.null(type) && !type_col %in% names(df)) {
        stop("The type column does not exist in `data`.", call. = FALSE)
    }

    if (!is.null(type)) {
        df <- dplyr::filter(df, .data[[type_col]] == .env$type)
    }

    if (!count_col %in% names(df)) {
        stop("The count column does not exist in `data`.", call. = FALSE)
    }

    if (nrow(df) == 0) {
        stop("No rows are available for the selected group/type.", call. = FALSE)
    }

    counts <- df[[count_col]]

    mle_ks <- rif_fit_mle_ks(counts)

    boot <- rif_fit_bootstrap(
        counts = counts,
        model = mle_ks$model,
        no_of_sims = no_of_sims,
        threads = threads,
        seed = seed,
        engine = bootstrap_engine
    )

    fit_table <- dplyr::bind_rows(
        mle_ks$table,
        boot$table
    )

    if (!is.null(group)) {
        fit_table <- dplyr::mutate(
            fit_table,
            Group = group,
            .before = "Method"
        )
    }

    if (!is.null(type)) {
        fit_table <- dplyr::mutate(
            fit_table,
            Type = type,
            .before = "Method"
        )

        mle_ks$table <- dplyr::mutate(
            mle_ks$table,
            Type = type,
            .before = "Method"
        )

        boot$table <- dplyr::mutate(
            boot$table,
            Type = type,
            .before = "Method"
        )
    }

    result <- list(
        data = df,
        estimate = mle_ks$estimate,
        bootstrap = boot$bootstraps,
        df_KS = mle_ks$table,
        df_boot = boot$table,
        df_KS_boot = fit_table
    )

    class(result) <- c("rif_powerlaw_fit", class(result))

    result
}
