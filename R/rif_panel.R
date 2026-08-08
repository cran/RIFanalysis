#' Create a RIF panel object
#'
#' Creates a lightweight panel specification from multiple `rif_plot` objects.
#' Later RIF layers can use this object to build one plot per specification and
#' combine them into a panel.
#'
#' @param ... Named `rif_plot` objects. Names are used as panel labels.
#' @param nrow Optional number of panel rows.
#' @param ncol Optional number of panel columns.
#'
#' @return An object of class `rif_panel`.
#'
#' @export
rif_panel <- function(
    ...,
    nrow = 1,
    ncol = NULL
) {
    plots <- list(...)

    if (length(plots) == 0) {
        stop("At least one `rif_plot` object must be supplied.", call. = FALSE)
    }

    is_plot <- vapply(plots, is_rif_plot, logical(1))
    if (!all(is_plot)) {
        stop("All inputs to `rif_panel()` must be `rif_plot` objects.", call. = FALSE)
    }

    plot_names <- names(plots)
    if (is.null(plot_names) || any(plot_names == "")) {
        names(plots) <- paste0("Panel ", seq_along(plots))
    }

    out <- list(
        plots = plots,
        labels = list(),
        legend = list(),
        layout = list(
            nrow = nrow,
            ncol = ncol
        ),
        layers = list(),
        theme = list()
    )

    class(out) <- "rif_panel"

    out
}

is_rif_panel <- function(x) {
    inherits(x, "rif_panel")
}
