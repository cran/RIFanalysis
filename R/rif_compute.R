#' Compute RIF values
#'
#' Computes the Relative Importance Factor (RIF) table from a basic RIF analysis
#' object, using the fitted alpha and xmin values for each type.
#'
#' @param x An object of class `rif_analysis`.
#' @param method Estimation method. Options are `"MLE-KS"` or `"Bootstrapping"`.
#' @param digits Number of decimal places.
#'
#' @return An object of class `rif_result_tbl`.
#'
#' @examples
#' df <- data.frame(
#'     Factor = c("A", "B", "C", "D", "E", "F"),
#'     Count = c(100, 60, 35, 20, 12, 8)
#' )
#'
#' rif_data <- rif_prepare(
#'     data = df,
#'     factor_col = "Factor",
#'     count_col = "Count",
#'     prefix = "T"
#' )
#'
#' res <- rif_analysis(
#'     data = rif_data,
#'     no_of_sims = 50,
#'     bootstrap_engine = "manual"
#' )
#'
#' rif_compute(res, method = "MLE-KS")
#'
#' @export
rif_compute <- function(
    x,
    method = c("MLE-KS", "Bootstrapping"),
    digits = 3
) {
    method <- match.arg(method)

    if (!inherits(x, "rif_analysis")) {
        stop("`x` must be an object of class `rif_analysis`.", call. = FALSE)
    }

    df_rif <- dplyr::bind_rows(
        lapply(
            unique(as.character(x$data$type)),
            compute_rif_for_type,
            x = x,
            method = method,
            digits = digits
        )
    )

    if (nrow(df_rif) == 0) {
        warning("No data with count >= xmin.")
        return(data.frame())
    }

    class(df_rif) <- c("rif_result_tbl", class(df_rif))

    df_rif
}

compute_rif_for_type <- function(type, x, method, digits) {
    data <- x$data
    df_ks_boot <- x$fit$df_KS_boot

    type_fit <- df_ks_boot[
        df_ks_boot$Method == method &
            as.character(df_ks_boot$Type) == type,
        ,
        drop = FALSE
    ]

    alfa <- unname(as.numeric(type_fit$alfa))
    xmin <- unname(as.numeric(type_fit$Xmin))

    if (length(alfa) != 1 || is.na(alfa)) {
        stop("Could not extract a valid alpha value for type `", type, "`.", call. = FALSE)
    }

    if (length(xmin) != 1 || is.na(xmin)) {
        stop("Could not extract a valid xmin value for type `", type, "`.", call. = FALSE)
    }

    filtered_data <- data[
        as.character(data$type) == type & data$count >= xmin,
        ,
        drop = FALSE
    ]

    if (nrow(filtered_data) == 0) {
        return(data.frame())
    }

    filtered_count <- unname(as.numeric(filtered_data$count))
    rank_xmin <- seq_along(filtered_count)

    dt <- data.frame(
        Rank = rank_xmin,
        Count = filtered_count
    )

    dt$log_Rank <- log(dt$Rank)
    dt$log_Count <- log(dt$Count)

    model <- stats::lm(log_Count ~ log_Rank, data = dt)
    s <- summary(model)

    intercept <- stats::coef(model)[1]
    beta <- stats::coef(model)[2]

    delta <- exp(intercept)
    theta <- -alfa * beta

    fraccion_rank <- rank_xmin^(-theta)
    a_rank <- 1 / sum(fraccion_rank)
    probabilities_rank <- a_rank * fraccion_rank
    rif <- probabilities_rank[1] / probabilities_rank

    fraccion_x <- 1 / filtered_count^alfa
    c_rank <- 1 / sum(fraccion_x)
    b_rank <- (a_rank * c_rank) / (delta^alfa)

    df_rif <- data.frame(
        Group = filtered_data$group,
        Method = method,
        Type = filtered_data$type,
        Rank = rank_xmin,
        Factor_label = filtered_data$factor_label,
        Factor_label_small = filtered_data$factor_label_small,
        Factor = filtered_data$factor,
        Factor_small = filtered_data$factor_small,
        Count = filtered_count,
        Proportion = filtered_data$probability,
        Probability = round(probabilities_rank, digits),
        RIF = round(rif, digits),
        alfa = round(alfa, digits),
        xmin = xmin,
        delta = round(delta, digits),
        beta = round(beta, digits),
        r.squared = round(s$r.squared, digits),
        theta = round(theta, digits),
        A = round(a_rank, digits),
        B = round(b_rank, digits),
        C = round(c_rank, digits),
        row.names = NULL
    )

    df_rif[-1, 13:ncol(df_rif)] <- ""

    df_rif
}
