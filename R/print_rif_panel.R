#' @export
print.rif_panel <- function(x, ...) {
    cat("<RIF panel>\n")
    cat("Panels: ", length(x$plots), "\n", sep = "")

    panel_names <- names(x$plots)
    if (length(panel_names) > 0) {
        cat("Panel names: ", paste(panel_names, collapse = ", "), "\n", sep = "")
    }

    if (length(x$layers) == 0) {
        cat("Layers: none\n")
    } else {
        cat("Layers: ", length(x$layers), "\n", sep = "")
    }

    invisible(x)
}
