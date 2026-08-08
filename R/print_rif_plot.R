#' @export
print.rif_plot <- function(x, ...) {
    cat("<RIF plot>\n")
    cat("Method: ", x$method, "\n", sep = "")
    cat("Group: ", rif_plot_print_value(x$group), "\n", sep = "")
    cat("Type: ", rif_plot_print_value(x$type), "\n", sep = "")

    if (length(x$layers) == 0) {
        cat("Layers: none\n")
    } else {
        cat("Layers: ", length(x$layers), "\n", sep = "")
    }

    invisible(x)
}

rif_plot_print_value <- function(x) {
    if (is.null(x)) {
        return("<unspecified>")
    }

    as.character(x)
}
