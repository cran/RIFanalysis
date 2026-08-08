#' Add a network layer to a RIF plot
#'
#' Stores a RIF network layer specification in a `rif_plot` or `rif_panel`
#' object. Use `rif_render()` to build the final plot.
#'
#' @param x A `rif_plot` or `rif_panel` object.
#' @param layout Network layout passed to the network layer. Currently
#' `"circle"` is used by the drawing helpers.
#' @inheritParams plot_network
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @details
#' When `x` is a `rif_panel`, node sizes, node-label sizes, factor-name sizes,
#' and plot margins use panel-oriented defaults. Values supplied directly to
#' `rif_layer_network()` or later through `rif_layer_nodes()`,
#' `rif_network_labels()`, or `rif_network_layout()` override those defaults.
#' `wrap_width` controls short node labels from `label_col`;
#' `factor_name_wrap_width` controls longer external factor names from
#' `factor_name_col`.
#'
#' @export
rif_layer_network <- function(
    x,
    layout = "circle",
    label_col = "Factor_label",
    factor_name_col = "Factor_small",
    from_col = "factor_s",
    to_col = "factor_r",
    rif_col = "RIF",
    rank_from_col = "rank_s",
    rank_to_col = "rank_r",
    title = NULL,
    subtitle = NULL,
    caption = NULL,
    title_size = NULL,
    subtitle_size = NULL,
    caption_size = NULL,
    title_margin_bottom = 0,
    remove_self_loops = TRUE,
    node_size_range = NULL,
    edge_width_range = c(0.6, 4),
    node_color = "#9BE7A1",
    show_edge_labels = TRUE,
    edge_label_size = 3.5,
    rotate_edge_labels = TRUE,
    edge_label_rotation_mode = c("readable", "direction"),
    edge_label_position = 0.58,
    edge_label_offset = 0.04,
    show_manual_legend = NULL,
    show_node_labels = TRUE,
    node_label_size = NULL,
    show_network_factor_names = TRUE,
    factor_names = NULL,
    factor_name_s_col = NULL,
    factor_name_r_col = NULL,
    factor_name_size = NULL,
    factor_name_offset = 0.15,
    factor_name_wrap_width = 14,
    factor_name_fontface = "bold",
    factor_name_color = "black",
    factor_name_nudge = NULL,
    wrap_labels = TRUE,
    wrap_width = 10,
    label_replacements = NULL,
    node_adjustments = NULL,
    label_nudge = NULL,
    edge_label_nudge = NULL,
    coord_x_pad = 0.35,
    coord_y_pad = 0.15,
    network_margin_top = NULL,
    network_margin_right = NULL,
    network_margin_bottom = NULL,
    network_margin_left = NULL,
    manual_legend_height = 0.14
) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    edge_label_rotation_mode <- match.arg(edge_label_rotation_mode)

    defaults <- rif_network_layer_defaults(is_rif_panel(x))

    x$layers$plot_type <- "network"
    x$layers$network <- list(
        layout = layout,
        label_col = label_col,
        factor_name_col = factor_name_col,
        from_col = from_col,
        to_col = to_col,
        rif_col = rif_col,
        rank_from_col = rank_from_col,
        rank_to_col = rank_to_col,
        title = title,
        subtitle = subtitle,
        caption = caption,
        title_size = title_size,
        subtitle_size = subtitle_size,
        caption_size = caption_size,
        title_margin_bottom = title_margin_bottom,
        remove_self_loops = remove_self_loops,
        node_size_range = rif_layer_value(node_size_range, defaults$node_size_range),
        edge_width_range = edge_width_range,
        node_color = node_color,
        show_edge_labels = show_edge_labels,
        edge_label_size = edge_label_size,
        rotate_edge_labels = rotate_edge_labels,
        edge_label_rotation_mode = edge_label_rotation_mode,
        edge_label_position = edge_label_position,
        edge_label_offset = edge_label_offset,
        show_manual_legend = show_manual_legend,
        show_node_labels = show_node_labels,
        node_label_size = rif_layer_value(node_label_size, defaults$node_label_size),
        show_network_factor_names = show_network_factor_names,
        factor_names = factor_names,
        factor_name_s_col = factor_name_s_col,
        factor_name_r_col = factor_name_r_col,
        factor_name_size = rif_layer_value(factor_name_size, defaults$factor_name_size),
        factor_name_offset = factor_name_offset,
        factor_name_wrap_width = factor_name_wrap_width,
        factor_name_fontface = factor_name_fontface,
        factor_name_color = factor_name_color,
        factor_name_nudge = factor_name_nudge,
        wrap_labels = wrap_labels,
        wrap_width = wrap_width,
        label_replacements = label_replacements,
        node_adjustments = node_adjustments,
        label_nudge = label_nudge,
        edge_label_nudge = edge_label_nudge,
        coord_x_pad = coord_x_pad,
        coord_y_pad = coord_y_pad,
        network_margin_top = rif_layer_value(network_margin_top, defaults$network_margin_top),
        network_margin_right = rif_layer_value(network_margin_right, defaults$network_margin_right),
        network_margin_bottom = rif_layer_value(network_margin_bottom, defaults$network_margin_bottom),
        network_margin_left = rif_layer_value(network_margin_left, defaults$network_margin_left),
        manual_legend_height = manual_legend_height
    )

    x
}

rif_network_layer_defaults <- function(is_panel) {
    if (isTRUE(is_panel)) {
        return(list(
            node_size_range = c(7, 20),
            node_label_size = 4,
            factor_name_size = 4.5,
            network_margin_top = 10,
            network_margin_right = 5,
            network_margin_bottom = 10,
            network_margin_left = 15
        ))
    }

    list(
        node_size_range = c(5, 24),
        node_label_size = 3.7,
        factor_name_size = 4,
        network_margin_top = 10,
        network_margin_right = 5,
        network_margin_bottom = 10,
        network_margin_left = 15
    )
}
