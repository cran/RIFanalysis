draw_rif_panel <- function(
    plots,
    labels,
    nrow,
    ncol,
    legend = NULL,
    legend_position = "right",
    legend_size = 0.14,
    legend_spacing = 0,
    theme = list()
) {
    body <- cowplot::plot_grid(
        plotlist = plots,
        nrow = nrow,
        ncol = ncol
    )

    if (!is.null(legend)) {
        body <- add_rif_panel_legend(
            body = body,
            legend = legend,
            position = legend_position,
            size = legend_size,
            spacing = legend_spacing
        )
    }

    if (is.null(labels$title) && is.null(labels$subtitle) && is.null(labels$caption)) {
        return(body)
    }

    title_plot <- draw_rif_panel_labels(labels, theme)

    cowplot::plot_grid(
        title_plot,
        body,
        ncol = 1,
        rel_heights = c(0.10, 1)
    )
}

add_rif_panel_legend <- function(body, legend, position, size, spacing) {
    if (identical(position, "left")) {
        return(cowplot::plot_grid(
            legend,
            rif_plot_spacer(),
            body,
            ncol = 3,
            rel_widths = c(size, spacing, 1)
        ))
    }

    if (identical(position, "top")) {
        return(cowplot::plot_grid(
            legend,
            rif_plot_spacer(),
            body,
            ncol = 1,
            rel_heights = c(size, spacing, 1)
        ))
    }

    if (identical(position, "bottom")) {
        return(cowplot::plot_grid(
            body,
            rif_plot_spacer(),
            legend,
            ncol = 1,
            rel_heights = c(1, spacing, size)
        ))
    }

    cowplot::plot_grid(
        body,
        rif_plot_spacer(),
        legend,
        ncol = 3,
        rel_widths = c(1, spacing, size)
    )
}

rif_plot_spacer <- function() {
    ggplot2::ggplot() +
        ggplot2::theme_void() +
        ggplot2::theme(
            plot.background = ggplot2::element_rect(fill = "white", color = NA)
        )
}

draw_rif_panel_labels <- function(labels, theme = list()) {
    title <- rif_label_value(labels$title, "")
    subtitle <- rif_label_value(labels$subtitle, "")
    caption <- rif_label_value(labels$caption, "")
    title_size <- rif_theme_value(NULL, theme$title_size, 16)
    subtitle_size <- rif_theme_value(NULL, theme$subtitle_size, 11)
    caption_size <- rif_theme_value(NULL, theme$caption_size, 9)

    entries <- list(
        list(text = title, size = title_size, fontface = "bold"),
        list(text = subtitle, size = subtitle_size, fontface = "plain"),
        list(text = caption, size = caption_size, fontface = "plain")
    )
    entries <- entries[vapply(entries, function(entry) nzchar(entry$text), logical(1))]

    y_positions <- switch(
        as.character(length(entries)),
        "1" = 0.50,
        "2" = c(0.64, 0.36),
        c(0.75, 0.50, 0.25)
    )

    out <- cowplot::ggdraw()
    for (i in seq_along(entries)) {
        out <- out +
            cowplot::draw_label(
                entries[[i]]$text,
                fontface = entries[[i]]$fontface,
                size = entries[[i]]$size,
                hjust = 0.5,
                y = y_positions[[i]]
            )
    }

    out +
        ggplot2::theme(
            plot.background = ggplot2::element_rect(fill = "white", color = NA),
            plot.margin = ggplot2::margin(4, 0, 4, 0)
        )
}
