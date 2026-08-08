#' Export RIF plots
#'
#' Saves one or more RIF plots as PNG and/or PDF files.
#'
#' @param plots A `ggplot` object or a named list of `ggplot` objects.
#' @param output_dir Output directory.
#' @param file_prefix Prefix used for output filenames.
#' @param formats Output format or formats. Options are `"png"` and `"pdf"`.
#' @param width Plot width.
#' @param height Plot height.
#' @param units Units for `width` and `height`.
#' @param dpi Resolution used for PNG output.
#' @param overwrite Logical. Should existing files be overwritten?
#'
#' @return A character vector with the output file paths, invisibly.
#'
#' @export
export_rif_plots <- function(
    plots,
    output_dir,
    file_prefix = "rif",
    formats = "png",
    width = 8,
    height = 6,
    units = "in",
    dpi = 300,
    overwrite = TRUE
) {

    valid_formats <- c("png", "pdf")

    if (!all(formats %in% valid_formats)) {
        stop(
            "`formats` must contain only: ",
            paste(valid_formats, collapse = ", "),
            ".",
            call. = FALSE
        )
    }

    formats <- unique(formats)

    if (inherits(plots, "ggplot")) {
        plots <- list(plot = plots)
    }

    if (!is.list(plots) || length(plots) == 0) {
        stop("`plots` must be a ggplot object or a non-empty list.", call. = FALSE)
    }

    is_ggplot <- vapply(plots, inherits, logical(1), what = "ggplot")

    if (!all(is_ggplot)) {
        stop("All elements in `plots` must be ggplot objects.", call. = FALSE)
    }

    if (is.null(names(plots)) || any(names(plots) == "")) {
        names(plots) <- paste0("plot_", seq_along(plots))
    }

    if (!dir.exists(output_dir)) {
        dir.create(output_dir, recursive = TRUE)
    }

    clean_names <- gsub("[^A-Za-z0-9_-]+", "_", names(plots))

    file_prefix <- if (nzchar(file_prefix)) paste0(file_prefix, "_") else ""

    files <- unlist(lapply(formats, function(fmt) {
        file.path(
            output_dir,
            paste0(file_prefix, clean_names, ".", fmt)
        )
    }), use.names = FALSE)

    if (!overwrite && any(file.exists(files))) {
        stop("One or more output files already exist.", call. = FALSE)
    }

    for (fmt in formats) {
        for (i in seq_along(plots)) {

            file <- file.path(
                output_dir,
                paste0(file_prefix, clean_names[[i]], ".", fmt)
            )

            save_args <- list(
                filename = file,
                plot = plots[[i]],
                width = width,
                height = height,
                units = units,
                bg = "white"
            )

            if (fmt == "png") {
                save_args$dpi <- dpi
            }

            do.call(ggplot2::ggsave, save_args)
        }
    }

    invisible(files)
}
