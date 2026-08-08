#' Add a matrix layer to a RIF plot
#'
#' Stores a RIF matrix layer specification in a `rif_plot` or `rif_panel`
#' object. Use `rif_render()` to build the final plot.
#'
#' @param x A `rif_plot` or `rif_panel` object.
#' @inheritParams plot_matrix
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @details
#' When `x` is a `rif_panel`, matrix text sizes use panel-oriented defaults.
#' Values supplied directly to `rif_layer_matrix()` or later through
#' `rif_matrix_layout()` override those defaults.
#'
#' @export
rif_layer_matrix <- function(
    x,
    label_col = "Factor_label",
    factor_s_label_col = NULL,
    factor_r_label_col = NULL,
    factor_s_col = "factor_s",
    factor_r_col = "factor_r",
    rif_col = "RIF",
    title = NULL,
    subtitle = NULL,
    caption = NULL,
    x_title = "s: Concept at rank s",
    y_title = "r: Concept at rank r",
    legend_position = NULL,
    label_size = NULL,
    axis_text_size = NULL,
    axis_title_size = NULL,
    title_size = NULL,
    subtitle_size = NULL,
    caption_size = NULL,
    matrix_margin_top = NULL,
    matrix_margin_right = NULL,
    matrix_margin_bottom = NULL,
    matrix_margin_left = NULL,
    title_margin_bottom = 10,
    x_title_margin_top = 12,
    y_title_margin_right = 12,
    show_matrix_factor_names = FALSE,
    factor_s_name_col = "factor_s_name",
    factor_r_name_col = "factor_r_name",
    matrix_factor_name_wrap_width = 14
) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    defaults <- rif_matrix_layer_defaults(is_rif_panel(x))

    x$layers$plot_type <- "matrix"
    x$layers$matrix <- list(
        label_col = label_col,
        factor_s_label_col = factor_s_label_col,
        factor_r_label_col = factor_r_label_col,
        factor_s_col = factor_s_col,
        factor_r_col = factor_r_col,
        rif_col = rif_col,
        title = title,
        subtitle = subtitle,
        caption = caption,
        x_title = x_title,
        y_title = y_title,
        legend_position = legend_position,
        label_size = rif_layer_value(label_size, defaults$label_size),
        axis_text_size = rif_layer_value(axis_text_size, defaults$axis_text_size),
        axis_title_size = rif_layer_value(axis_title_size, defaults$axis_title_size),
        title_size = title_size,
        subtitle_size = subtitle_size,
        caption_size = caption_size,
        matrix_margin_top = rif_layer_value(matrix_margin_top, defaults$matrix_margin_top),
        matrix_margin_right = rif_layer_value(matrix_margin_right, defaults$matrix_margin_right),
        matrix_margin_bottom = rif_layer_value(matrix_margin_bottom, defaults$matrix_margin_bottom),
        matrix_margin_left = rif_layer_value(matrix_margin_left, defaults$matrix_margin_left),
        title_margin_bottom = title_margin_bottom,
        x_title_margin_top = x_title_margin_top,
        y_title_margin_right = y_title_margin_right,
        show_matrix_factor_names = show_matrix_factor_names,
        factor_s_name_col = factor_s_name_col,
        factor_r_name_col = factor_r_name_col,
        matrix_factor_name_wrap_width = matrix_factor_name_wrap_width
    )

    x
}

rif_matrix_layer_defaults <- function(is_panel) {
    if (isTRUE(is_panel)) {
        return(list(
            label_size = 5,
            axis_text_size = 13,
            axis_title_size = 14,
            matrix_margin_top = 10,
            matrix_margin_right = 5,
            matrix_margin_bottom = 10,
            matrix_margin_left = 15
        ))
    }

    list(
        label_size = 3.8,
        axis_text_size = 10,
        axis_title_size = 12,
        matrix_margin_top = 10,
        matrix_margin_right = 5,
        matrix_margin_bottom = 10,
        matrix_margin_left = 15
    )
}

rif_layer_value <- function(value, default) {
    if (!is.null(value)) {
        return(value)
    }

    default
}
