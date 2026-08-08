#' Configure legends for a RIF plot object
#'
#' Stores shared legend settings that can be used by later RIF plot layers.
#'
#' @param x A `rif_plot` or `rif_panel` object.
#' @param show Logical. Should the layer show its legend?
#' @param position Legend position for layers that use ggplot legends, such as
#' matrix plots. Common values are `"none"`, `"right"`, `"left"`, `"top"`, and
#' `"bottom"`.
#' @param size Relative size reserved for panel legends or network manual legends.
#' @param spacing Relative spacing between panel plots and panel legends. For
#' individual matrix plots, this is interpreted as lines of spacing around the
#' ggplot legend box.
#' @param title_size Size of the legend title.
#' @param label_size Size of the legend labels.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_legend <- function(
    x,
    show = NULL,
    position = NULL,
    size = NULL,
    spacing = NULL,
    title_size = NULL,
    label_size = NULL
) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    x$legend$show <- show
    x$legend$position <- position
    x$legend$size <- size
    x$legend$spacing <- spacing
    x$legend$title_size <- title_size
    x$legend$label_size <- label_size

    x
}

resolve_legend_size <- function(legend, default) {
    if (!is.null(legend$size)) {
        return(legend$size)
    }

    default
}

resolve_legend_spacing <- function(legend, default = 0) {
    if (!is.null(legend$spacing)) {
        return(legend$spacing)
    }

    default
}

resolve_legend_title_size <- function(legend, default = NULL) {
    if (!is.null(legend$title_size)) {
        return(legend$title_size)
    }

    default
}

resolve_legend_label_size <- function(legend, default) {
    if (!is.null(legend$label_size)) {
        return(legend$label_size)
    }

    default
}

resolve_matrix_legend_position <- function(legend_position, legend) {
    if (!is.null(legend_position)) {
        return(legend_position)
    }

    if (!is.null(legend$position)) {
        return(legend$position)
    }

    if (!is.null(legend$show)) {
        if (isTRUE(legend$show)) {
            return("right")
        }

        return("none")
    }

    "none"
}

resolve_network_manual_legend <- function(show_manual_legend, legend) {
    if (!is.null(show_manual_legend)) {
        return(show_manual_legend)
    }

    if (!is.null(legend$show)) {
        return(isTRUE(legend$show))
    }

    FALSE
}
