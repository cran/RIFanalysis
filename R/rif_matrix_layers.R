rif_require_matrix_layer <- function(x) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    if (!identical(x$layers$plot_type, "matrix")) {
        stop("Add `rif_layer_matrix()` before configuring matrix layers.", call. = FALSE)
    }

    x
}

#' Configure matrix labels
#'
#' Updates axis and factor-name label settings for a stored matrix layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a matrix layer.
#' @param x_title Title for the x-axis.
#' @param y_title Title for the y-axis.
#' @param factor_name_wrap_width Wrap width for longer factor names and compact
#' axis tick labels.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_matrix_labels <- function(
    x,
    x_title = NULL,
    y_title = NULL,
    factor_name_wrap_width = NULL
) {
    x <- rif_require_matrix_layer(x)

    if (!is.null(x_title)) {
        x$layers$matrix$x_title <- x_title
    }

    if (!is.null(y_title)) {
        x$layers$matrix$y_title <- y_title
    }

    if (!is.null(factor_name_wrap_width)) {
        x$layers$matrix$matrix_factor_name_wrap_width <- factor_name_wrap_width
    }

    x
}

#' Configure matrix layout
#'
#' Updates text-size and spacing settings for a stored matrix layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a matrix layer.
#' @param label_size Size of RIF labels inside cells.
#' @param axis_text_size Size of axis text.
#' @param axis_title_size Size of axis titles.
#' @param margin Numeric vector of length four for top, right, bottom, and left
#' plot margins.
#' @param title_margin_bottom Bottom margin for the title.
#' @param x_title_margin_top Top margin for the x-axis title.
#' @param y_title_margin_right Right margin for the y-axis title.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_matrix_layout <- function(
    x,
    label_size = NULL,
    axis_text_size = NULL,
    axis_title_size = NULL,
    margin = NULL,
    title_margin_bottom = NULL,
    x_title_margin_top = NULL,
    y_title_margin_right = NULL
) {
    x <- rif_require_matrix_layer(x)

    if (!is.null(label_size)) {
        x$layers$matrix$label_size <- label_size
    }

    if (!is.null(axis_text_size)) {
        x$layers$matrix$axis_text_size <- axis_text_size
    }

    if (!is.null(axis_title_size)) {
        x$layers$matrix$axis_title_size <- axis_title_size
    }

    if (!is.null(margin)) {
        if (!is.numeric(margin) || length(margin) != 4) {
            stop("`margin` must be a numeric vector of length four.", call. = FALSE)
        }

        x$layers$matrix$matrix_margin_top <- margin[[1]]
        x$layers$matrix$matrix_margin_right <- margin[[2]]
        x$layers$matrix$matrix_margin_bottom <- margin[[3]]
        x$layers$matrix$matrix_margin_left <- margin[[4]]
    }

    if (!is.null(title_margin_bottom)) {
        x$layers$matrix$title_margin_bottom <- title_margin_bottom
    }

    if (!is.null(x_title_margin_top)) {
        x$layers$matrix$x_title_margin_top <- x_title_margin_top
    }

    if (!is.null(y_title_margin_right)) {
        x$layers$matrix$y_title_margin_right <- y_title_margin_right
    }

    x
}
