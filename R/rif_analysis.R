#' Run basic RIF analysis
#'
#' Fits the power-law model and bootstrap summaries for prepared RIF data. If
#' the data contains multiple types, each type is fitted independently.
#'
#' @param data An object of class `rif_tbl`.
#' @param no_of_sims Number of bootstrap simulations.
#' @param threads Number of threads for the bootstrap routine.
#' @param seed Random seed.
#' @param bootstrap_engine Bootstrap engine. `"manual"` is the recommended
#' default. `"poweRlaw"` is deprecated and will be removed in version 1.0.0.
#'
#' @return An object of class `rif_analysis`.
#'
#' @export
rif_analysis <- function(
    data,
    no_of_sims = 1000,
    threads = 1,
    seed = 123,
    bootstrap_engine = c("manual", "poweRlaw")
) {
    bootstrap_engine <- match.arg(bootstrap_engine)

    if (!inherits(data, "rif_tbl")) {
        stop("`data` must be an object of class `rif_tbl`.", call. = FALSE)
    }

    if (!"type" %in% names(data)) {
        stop("`data` must contain a `type` column.", call. = FALSE)
    }

    types <- unique(as.character(data$type))
    types <- types[!is.na(types)]

    if (length(types) == 0) {
        stop("`data$type` does not contain any valid type values.", call. = FALSE)
    }

    fits <- stats::setNames(
        lapply(
            types,
            function(type) {
                rif_fit_powerlaw(
                    data = data,
                    count_col = "count",
                    type_col = "type",
                    type = type,
                    no_of_sims = no_of_sims,
                    threads = threads,
                    seed = seed,
                    bootstrap_engine = bootstrap_engine
                )
            }
        ),
        types
    )

    fit <- combine_rif_type_fits(fits, data)

    result <- list(
        data = data,
        fit = fit,
        tables = list(
            ks = fit$df_KS,
            bootstrap = fit$df_boot,
            ks_boot = fit$df_KS_boot
        )
    )

    class(result) <- "rif_analysis"

    result
}

combine_rif_type_fits <- function(fits, data) {
    one_type <- length(fits) == 1

    result <- list(
        data = data,
        fits = fits,
        estimate = if (one_type) {
            fits[[1]]$estimate
        } else {
            lapply(fits, `[[`, "estimate")
        },
        bootstrap = if (one_type) {
            fits[[1]]$bootstrap
        } else {
            lapply(fits, `[[`, "bootstrap")
        },
        df_KS = dplyr::bind_rows(lapply(fits, `[[`, "df_KS")),
        df_boot = dplyr::bind_rows(lapply(fits, `[[`, "df_boot")),
        df_KS_boot = dplyr::bind_rows(lapply(fits, `[[`, "df_KS_boot"))
    )

    class(result) <- c("rif_powerlaw_fit", class(result))

    result
}
