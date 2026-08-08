#' Add labels to a RIF plot object
#'
#' Stores shared plot labels that can be used by later RIF plot layers.
#'
#' @param x A `rif_plot` object created with `rif_plot()`.
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#'
#' @return A `rif_plot` object.
#'
#' @export
rif_labels <- function(
    x,
    title = NULL,
    subtitle = NULL,
    caption = NULL
) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    x$labels$title <- title
    x$labels$subtitle <- subtitle
    x$labels$caption <- caption

    x
}

rif_label_value <- function(value, fallback) {
    if (!is.null(value)) {
        return(value)
    }

    fallback
}
