#' Prepare data for RIF analysis
#'
#' Converts a user data frame into a standardized RIF object.
#'
#' @param data A data frame.
#' @param factor_col Name of the factor/concept column.
#' @param count_col Name of the frequency/count column.
#' @param factor_small_col Optional name of the short factor label column.
#' @param group_col Optional name of the group column.
#' @param type_col Optional name of the type column.
#' @param group_value Group value used when `group_col = NULL`.
#' @param type_value Type value used when `type_col = NULL`.
#' @param prefix Prefix used to create factor labels.
#' @param factor_small_label_style Style for the combined short label.
#' Options are `"inline"`, `"newline"`, and `"colon"`.
#'
#' @return An object of class `rif_tbl`.
#'
#' @export
rif_prepare <- function(
    data,
    factor_col,
    count_col,
    factor_small_col = NULL,
    group_col = NULL,
    type_col = NULL,
    group_value = "G",
    type_value = "corpus_type",
    prefix = "F",
    factor_small_label_style = "inline"
) {
    checkmate::assert_data_frame(data)
    .data <- rlang::.data

    required_cols <- c(factor_col, count_col)

    if (!is.null(factor_small_col)) {
        required_cols <- c(required_cols, factor_small_col)
    }

    if (!is.null(group_col)) {
        required_cols <- c(required_cols, group_col)
    }

    if (!is.null(type_col)) {
        required_cols <- c(required_cols, type_col)
    }

    missing_cols <- setdiff(required_cols, names(data))

    if (length(missing_cols) > 0) {
        stop(
            "These columns are missing in `data`: ",
            paste(missing_cols, collapse = ", "),
            call. = FALSE
        )
    }

    df <- data |>
        dplyr::transmute(
            factor = as.character(.data[[factor_col]]),
            factor_small = if (!is.null(factor_small_col)) {
                as.character(.data[[factor_small_col]])
            } else {
                NA_character_
            },
            count = as.numeric(.data[[count_col]]),
            group = if (!is.null(group_col)) {
                as.character(.data[[group_col]])
            } else {
                as.character(group_value)
            },
            type = if (!is.null(type_col)) {
                as.character(.data[[type_col]])
            } else {
                as.character(type_value)
            }
        ) |>
        dplyr::filter(
            !is.na(.data$factor),
            !is.na(.data$count),
            .data$count > 0
        ) |>
        dplyr::group_by(.data$group, .data$type) |>
        dplyr::arrange(dplyr::desc(.data$count), .by_group = TRUE) |>
        dplyr::mutate(
            rank = dplyr::row_number(),
            probability = .data$count / sum(.data$count),
            factor_label = paste0(prefix, .data$rank),
            factor_label_small = dplyr::case_when(
                is.na(.data$factor_small) | .data$factor_small == "" ~ .data$factor_label,
                factor_small_label_style == "inline" ~ paste0(.data$factor_label, " (", .data$factor_small, ")"),
                factor_small_label_style == "newline" ~ paste0(.data$factor_label, "\n(", .data$factor_small, ")"), # nolint: line_length_linter.
                factor_small_label_style == "colon" ~ paste0(.data$factor_label, ": ", .data$factor_small),
                TRUE ~ paste0(.data$factor_label, " (", .data$factor_small, ")")
            )
        ) |>
        dplyr::ungroup() |>
        dplyr::relocate(
            "group",
            "type",
            "rank",
            "factor_label",
            "factor_label_small",
            "factor",
            "factor_small",
            "count",
            "probability"
        )

    class(df) <- c("rif_tbl", class(df))

    df
}
