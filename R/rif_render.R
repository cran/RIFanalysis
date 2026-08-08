#' Render a RIF plot object
#'
#' Builds the final plot from a `rif_plot` or `rif_panel` object with a stored
#' layer specification.
#'
#' @param x A `rif_plot` or `rif_panel` object.
#'
#' @return A `ggplot` object or a combined `cowplot` object.
#'
#' @export
rif_render <- function(x) {
    if (is_rif_panel(x)) {
        return(render_rif_panel(x))
    }

    if (is_rif_plot(x)) {
        return(render_rif_plot(x))
    }

    stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
}

render_rif_plot <- function(x, layer = NULL, legend = NULL, theme = NULL) {
    layer <- rif_label_value(layer, x$layers)
    legend <- rif_label_value(legend, x$legend)
    theme <- merge_rif_theme(x$theme, theme)
    theme <- rif_plot_default_theme(theme)

    if (is.null(layer$plot_type)) {
        stop("No RIF layer has been added. Add a layer before rendering.", call. = FALSE)
    }

    if (identical(layer$plot_type, "matrix")) {
        return(render_rif_matrix_plot(x, layer$matrix, legend, theme))
    }

    if (identical(layer$plot_type, "network")) {
        return(render_rif_network_plot(x, layer$network, legend, theme))
    }

    stop("Unsupported RIF layer type: ", layer$plot_type, call. = FALSE)
}

render_rif_panel <- function(x) {
    if (is.null(x$layers$plot_type)) {
        stop("No RIF layer has been added. Add a layer before rendering.", call. = FALSE)
    }

    x$theme <- rif_panel_default_theme(x$theme)
    panel_legend <- build_rif_panel_legend(x)
    subplot_legend <- list(show = FALSE, position = "none")
    subplot_theme <- rif_panel_subplot_theme(x$theme)

    plots <- lapply(x$plots, function(plot_spec) {
        render_rif_plot(
            x = plot_spec,
            layer = x$layers,
            legend = subplot_legend,
            theme = subplot_theme
        )
    })

    draw_rif_panel(
        plots = plots,
        labels = x$labels,
        nrow = x$layout$nrow,
        ncol = x$layout$ncol,
        legend = panel_legend$plot,
        legend_position = panel_legend$position,
        legend_size = panel_legend$size,
        legend_spacing = panel_legend$spacing,
        theme = x$theme
    )
}

rif_plot_default_theme <- function(theme) {
    theme <- rif_label_value(theme, list())
    theme$title_size <- rif_layer_value(theme$title_size, 16)
    theme$subtitle_size <- rif_layer_value(theme$subtitle_size, 12)
    theme$caption_size <- rif_layer_value(theme$caption_size, 9)
    theme
}

rif_panel_default_theme <- function(theme) {
    theme <- rif_label_value(theme, list())
    theme$title_size <- rif_layer_value(theme$title_size, 18)
    theme$subtitle_size <- rif_layer_value(theme$subtitle_size, 16)
    theme$caption_size <- rif_layer_value(theme$caption_size, 9)
    theme
}

rif_panel_subplot_theme <- function(theme) {
    out <- rif_label_value(theme, list())

    if (!is.null(out$subtitle_size)) {
        out$title_size <- out$subtitle_size
    }

    out
}

build_rif_panel_legend <- function(x) {
    if (identical(x$layers$plot_type, "matrix")) {
        return(build_rif_panel_matrix_legend(x))
    }

    if (identical(x$layers$plot_type, "network")) {
        return(build_rif_panel_network_legend(x))
    }

    list(plot = NULL, position = "right")
}

build_rif_panel_matrix_legend <- function(x) {
    legend_position <- resolve_matrix_legend_position(
        x$layers$matrix$legend_position,
        x$legend
    )

    if (is.null(legend_position) || identical(legend_position, "none")) {
        return(list(plot = NULL, position = "right", size = 0.14, spacing = 0))
    }

    legend_plot <- render_rif_plot(
        x = x$plots[[1]],
        layer = x$layers,
        legend = list(
            position = legend_position,
            show = TRUE,
            title_size = resolve_legend_title_size(x$legend, 12),
            label_size = resolve_legend_label_size(x$legend, 11)
        ),
        theme = x$theme
    )

    list(
        plot = cowplot::get_legend(legend_plot),
        position = legend_position,
        size = resolve_legend_size(x$legend, 0.14),
        spacing = resolve_legend_spacing(x$legend, 0)
    )
}

build_rif_panel_network_legend <- function(x) {
    show_legend <- resolve_network_manual_legend(
        x$layers$network$show_manual_legend,
        x$legend
    )

    if (!isTRUE(show_legend)) {
        return(list(plot = NULL, position = "right", size = 0.14, spacing = 0))
    }

    position <- x$legend$position
    if (is.null(position) || identical(position, "none")) {
        position <- "bottom"
    }

    list(
        plot = network_legend(
            node_color = x$layers$network$node_color,
            title_size = resolve_legend_title_size(x$legend, 4.1),
            label_size = resolve_legend_label_size(x$legend, 4.5)
        ),
        position = position,
        size = resolve_legend_size(x$legend, 0.14),
        spacing = resolve_legend_spacing(x$legend, 0)
    )
}

render_rif_matrix_plot <- function(x, config, legend, theme) {
    title <- rif_label_value(config$title, x$labels$title)
    subtitle <- rif_label_value(config$subtitle, x$labels$subtitle)
    caption <- rif_label_value(config$caption, x$labels$caption)
    legend_position <- resolve_matrix_legend_position(config$legend_position, legend)
    legend_spacing <- resolve_legend_spacing(legend, NULL)
    legend_title_size <- resolve_legend_title_size(legend, NULL)
    legend_label_size <- resolve_legend_label_size(legend, 10)
    title_size <- rif_theme_value(config$title_size, theme$title_size, 13)
    subtitle_size <- rif_theme_value(config$subtitle_size, theme$subtitle_size, 11)
    caption_size <- rif_theme_value(config$caption_size, theme$caption_size, 9)

    df <- prepare_matrix_plot_data(
        data = x$data,
        method = x$method,
        group = x$group,
        type = x$type,
        label_col = config$label_col,
        factor_s_label_col = config$factor_s_label_col,
        factor_r_label_col = config$factor_r_label_col,
        factor_s_col = config$factor_s_col,
        factor_r_col = config$factor_r_col,
        rif_col = config$rif_col,
        factor_s_name_col = config$factor_s_name_col,
        factor_r_name_col = config$factor_r_name_col,
        show_matrix_factor_names = config$show_matrix_factor_names,
        matrix_factor_name_wrap_width = config$matrix_factor_name_wrap_width
    )

    draw_matrix_plot(
        df = df,
        title = title,
        subtitle = subtitle,
        caption = caption,
        x_title = config$x_title,
        y_title = config$y_title,
        legend_position = legend_position,
        legend_spacing = legend_spacing,
        label_size = config$label_size,
        axis_text_size = config$axis_text_size,
        axis_title_size = config$axis_title_size,
        title_size = title_size,
        subtitle_size = subtitle_size,
        caption_size = caption_size,
        matrix_margin_top = config$matrix_margin_top,
        matrix_margin_right = config$matrix_margin_right,
        matrix_margin_bottom = config$matrix_margin_bottom,
        matrix_margin_left = config$matrix_margin_left,
        title_margin_bottom = config$title_margin_bottom,
        x_title_margin_top = config$x_title_margin_top,
        y_title_margin_right = config$y_title_margin_right,
        legend_title_size = legend_title_size,
        legend_label_size = legend_label_size
    )
}

render_rif_network_plot <- function(x, config, legend, theme) {
    title <- rif_label_value(config$title, x$labels$title)
    subtitle <- rif_label_value(config$subtitle, x$labels$subtitle)
    caption <- rif_label_value(config$caption, x$labels$caption)
    show_manual_legend <- resolve_network_manual_legend(config$show_manual_legend, legend)
    manual_legend_height <- resolve_legend_size(legend, config$manual_legend_height)
    manual_legend_spacing <- resolve_legend_spacing(legend, 0)
    legend_title_size <- resolve_legend_title_size(legend, 4.1)
    legend_label_size <- resolve_legend_label_size(legend, 4.1)
    title_size <- rif_theme_value(config$title_size, theme$title_size, 15)
    subtitle_size <- rif_theme_value(config$subtitle_size, theme$subtitle_size, 11)
    caption_size <- rif_theme_value(config$caption_size, theme$caption_size, 9)
    title_margin_bottom <- rif_theme_value(config$title_margin_bottom, NULL, 0)

    build_network_plot(
        data = x$data,
        method = x$method,
        group = x$group,
        type = x$type,
        label_col = config$label_col,
        factor_name_col = config$factor_name_col,
        from_col = config$from_col,
        to_col = config$to_col,
        rif_col = config$rif_col,
        rank_from_col = config$rank_from_col,
        rank_to_col = config$rank_to_col,
        layout = config$layout,
        title = title,
        subtitle = subtitle,
        caption = caption,
        title_size = title_size,
        subtitle_size = subtitle_size,
        caption_size = caption_size,
        title_margin_bottom = title_margin_bottom,
        remove_self_loops = config$remove_self_loops,
        node_size_range = config$node_size_range,
        edge_width_range = config$edge_width_range,
        node_color = config$node_color,
        show_edge_labels = config$show_edge_labels,
        edge_label_size = config$edge_label_size,
        rotate_edge_labels = config$rotate_edge_labels,
        edge_label_rotation_mode = config$edge_label_rotation_mode,
        edge_label_position = config$edge_label_position,
        edge_label_offset = config$edge_label_offset,
        show_manual_legend = show_manual_legend,
        show_node_labels = config$show_node_labels,
        node_label_size = config$node_label_size,
        show_network_factor_names = config$show_network_factor_names,
        factor_names = config$factor_names,
        factor_name_s_col = config$factor_name_s_col,
        factor_name_r_col = config$factor_name_r_col,
        factor_name_size = config$factor_name_size,
        factor_name_offset = config$factor_name_offset,
        factor_name_wrap_width = config$factor_name_wrap_width,
        factor_name_fontface = config$factor_name_fontface,
        factor_name_color = config$factor_name_color,
        factor_name_nudge = config$factor_name_nudge,
        wrap_labels = config$wrap_labels,
        wrap_width = config$wrap_width,
        label_replacements = config$label_replacements,
        node_adjustments = config$node_adjustments,
        label_nudge = config$label_nudge,
        edge_label_nudge = config$edge_label_nudge,
        coord_x_pad = config$coord_x_pad,
        coord_y_pad = config$coord_y_pad,
        network_margin_top = config$network_margin_top,
        network_margin_right = config$network_margin_right,
        network_margin_bottom = config$network_margin_bottom,
        network_margin_left = config$network_margin_left,
        manual_legend_height = manual_legend_height,
        manual_legend_spacing = manual_legend_spacing,
        legend_title_size = legend_title_size,
        legend_label_size = legend_label_size
    )
}
