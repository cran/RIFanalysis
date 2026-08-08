#' Configure shared RIF plot theme settings
#'
#' Stores shared theme settings that can be used by later RIF plot layers when
#' rendering.
#'
#' @param x A `rif_plot` or `rif_panel` object.
#' @param title_size Size of plot titles.
#' @param subtitle_size Size of plot subtitles.
#' @param caption_size Size of plot captions.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_theme <- function(
    x,
    title_size = NULL,
    subtitle_size = NULL,
    caption_size = NULL
) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    x$theme$title_size <- title_size
    x$theme$subtitle_size <- subtitle_size
    x$theme$caption_size <- caption_size

    x
}

rif_theme_value <- function(value, theme_value, default) {
    if (!is.null(value)) {
        return(value)
    }

    if (!is.null(theme_value)) {
        return(theme_value)
    }

    default
}

merge_rif_theme <- function(base, override) {
    base <- rif_label_value(base, list())
    override <- rif_label_value(override, list())
    out <- base

    for (nm in names(override)) {
        if (!is.null(override[[nm]])) {
            out[[nm]] <- override[[nm]]
        }
    }

    out
}
