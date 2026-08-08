#' Plot a RIF network
#'
#' Creates a directed network of pairwise Relative Importance Factor (RIF)
#' values. The network uses RIF categories for edge colors, RIF values for edge
#' width, and rank values for node size.
#'
#' @param data An object of class `rif_result_tbl`, `rif_results`, or
#' `rif_compare_results`. A data frame with pairwise columns can also be used.
#' @param method Estimation method used when `data` contains multiple methods.
#' Options are `"MLE-KS"` and `"Bootstrapping"`.
#' @param group Optional group value used to filter `data`.
#' @param type Optional type value used to filter `data`.
#' @param label_col Column used as short node labels when building the network
#' from a RIF result table. These labels are drawn near the nodes and are
#' wrapped with `wrap_width`.
#' @param factor_name_col Optional column used for longer external factor names
#' when building pairwise data from a RIF result table. These labels are drawn
#' outside the nodes and are wrapped with `factor_name_wrap_width`.
#' @param from_col Column with the source factor for pairwise data.
#' @param to_col Column with the target factor for pairwise data.
#' @param rif_col Column with RIF values.
#' @param rank_from_col Optional source rank column for pairwise data.
#' @param rank_to_col Optional target rank column for pairwise data.
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#' @param title_size Size of plot title.
#' @param subtitle_size Size of plot subtitle.
#' @param caption_size Size of plot caption.
#' @param title_margin_bottom Bottom margin for the title.
#' @param remove_self_loops Logical. Remove links where source and target are
#' the same node?
#' @param node_size_range Numeric range for node sizes. The range is reversed
#' so higher-ranked factors are drawn larger.
#' @param edge_width_range Numeric range for edge widths. Increase the second
#' value for thicker high-RIF links.
#' @param node_color Node color.
#' @param show_edge_labels Logical. Show RIF values on edges?
#' @param edge_label_size Edge label size.
#' @param rotate_edge_labels Logical. Rotate edge labels with edge direction?
#' @param edge_label_rotation_mode Rotation mode for edge labels. Options are
#' `"readable"` and `"direction"`.
#' @param edge_label_position Relative position of labels along each edge.
#' @param edge_label_offset Perpendicular offset for edge labels.
#' @param show_manual_legend Logical. Add the manual legend for rank, edge
#' strength, and RIF categories?
#' @param show_node_labels Logical. Show node labels?
#' @param node_label_size Node label size.
#' @param show_network_factor_names Logical. Show longer factor names outside
#' the network? The coordinate limits include these external labels to avoid
#' clipping.
#' @param factor_names Optional named character vector with longer factor names.
#' @param factor_name_s_col Optional source-factor long-name column.
#' @param factor_name_r_col Optional target-factor long-name column.
#' @param factor_name_size Factor name label size.
#' @param factor_name_offset Distance from each node to its longer factor name.
#' @param factor_name_wrap_width Wrap width for longer external factor names
#' from `factor_name_col`.
#' @param factor_name_fontface Font face for longer factor names.
#' @param factor_name_color Color for longer factor names.
#' @param factor_name_nudge Named list with x/y nudges for longer factor names.
#' @param wrap_labels Logical. Wrap node labels?
#' @param wrap_width Wrap width for short node labels from `label_col`.
#' @param label_replacements Optional named character vector with replacement
#' node labels.
#' @param node_adjustments Named list with x/y adjustments for node positions.
#' @param label_nudge Named list with x/y nudges for node labels.
#' @param edge_label_nudge Named list with x/y nudges for edge labels. Names
#' must use the `"from->to"` form.
#' @param coord_x_pad Extra x padding around the network and external labels.
#' @param coord_y_pad Extra y padding around the network and external labels.
#' @param network_margin_top Top plot margin.
#' @param network_margin_right Right plot margin.
#' @param network_margin_bottom Bottom plot margin.
#' @param network_margin_left Left plot margin.
#' @param manual_legend_height Relative height of the manual legend.
#'
#' @return A `ggplot` object or a `cowplot` object when
#' `show_manual_legend = TRUE`.
#'
#' @details
#' `plot_network()` accepts either ranked RIF result tables or already pairwise
#' data. Internal helper functions build the pairwise edges and node metadata;
#' these helpers are intentionally not exported.
#'
#' @export
plot_network <- function(
    data,
    method = c("MLE-KS", "Bootstrapping"),
    group = NULL,
    type = NULL,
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
    title_size = 16,
    subtitle_size = 12,
    caption_size = 9,
    title_margin_bottom = 0,
    remove_self_loops = TRUE,
    node_size_range = c(5, 24),
    edge_width_range = c(0.6, 4),
    node_color = "#9BE7A1",
    show_edge_labels = TRUE,
    edge_label_size = 3.5,
    rotate_edge_labels = TRUE,
    edge_label_rotation_mode = c("readable", "direction"),
    edge_label_position = 0.58,
    edge_label_offset = 0.04,
    show_manual_legend = FALSE,
    show_node_labels = TRUE,
    node_label_size = 3.7,
    show_network_factor_names = TRUE,
    factor_names = NULL,
    factor_name_s_col = NULL,
    factor_name_r_col = NULL,
    factor_name_size = 4,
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
    network_margin_top = 10,
    network_margin_right = 5,
    network_margin_bottom = 10,
    network_margin_left = 15,
    manual_legend_height = 0.14
) {
    method <- match.arg(method)
    edge_label_rotation_mode <- match.arg(edge_label_rotation_mode)

    rif_plot(
        data = data,
        method = method,
        group = group,
        type = type
    ) |>
        rif_layer_network(
            layout = "circle",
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
            node_size_range = node_size_range,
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
            node_label_size = node_label_size,
            show_network_factor_names = show_network_factor_names,
            factor_names = factor_names,
            factor_name_s_col = factor_name_s_col,
            factor_name_r_col = factor_name_r_col,
            factor_name_size = factor_name_size,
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
            network_margin_top = network_margin_top,
            network_margin_right = network_margin_right,
            network_margin_bottom = network_margin_bottom,
            network_margin_left = network_margin_left,
            manual_legend_height = manual_legend_height
        ) |>
        rif_legend(show = show_manual_legend) |>
        rif_render()
}

build_network_plot <- function(
    data,
    method,
    group,
    type,
    label_col,
    factor_name_col,
    from_col,
    to_col,
    rif_col,
    rank_from_col,
    rank_to_col,
    layout,
    title,
    subtitle,
    caption,
    title_size,
    subtitle_size,
    caption_size,
    title_margin_bottom,
    remove_self_loops,
    node_size_range,
    edge_width_range,
    node_color,
    show_edge_labels,
    edge_label_size,
    rotate_edge_labels,
    edge_label_rotation_mode,
    edge_label_position,
    edge_label_offset,
    show_manual_legend,
    show_node_labels,
    node_label_size,
    show_network_factor_names,
    factor_names,
    factor_name_s_col,
    factor_name_r_col,
    factor_name_size,
    factor_name_offset,
    factor_name_wrap_width,
    factor_name_fontface,
    factor_name_color,
    factor_name_nudge,
    wrap_labels,
    wrap_width,
    label_replacements,
    node_adjustments,
    label_nudge,
    edge_label_nudge,
    coord_x_pad,
    coord_y_pad,
    network_margin_top,
    network_margin_right,
    network_margin_bottom,
    network_margin_left,
    manual_legend_height,
    manual_legend_spacing,
    legend_title_size = 4.1,
    legend_label_size = 4.1
) {
    network_data <- prepare_network_data(
        data = data,
        method = method,
        group = group,
        type = type,
        label_col = label_col,
        factor_name_col = factor_name_col,
        from_col = from_col,
        to_col = to_col,
        rif_col = rif_col,
        rank_from_col = rank_from_col,
        rank_to_col = rank_to_col,
        factor_name_s_col = factor_name_s_col,
        factor_name_r_col = factor_name_r_col,
        factor_names = factor_names,
        remove_self_loops = remove_self_loops
    )

    df <- network_data$edges
    network_layout <- prepare_network_layout(
        edges = df,
        nodes = network_data$nodes,
        wrap_labels = wrap_labels,
        wrap_width = wrap_width,
        label_replacements = label_replacements,
        show_network_factor_names = show_network_factor_names,
        factor_name_wrap_width = factor_name_wrap_width,
        factor_name_offset = factor_name_offset,
        node_adjustments = node_adjustments,
        label_nudge = label_nudge,
        factor_name_nudge = factor_name_nudge,
        layout = layout,
        coord_x_pad = coord_x_pad,
        coord_y_pad = coord_y_pad
    )

    g <- network_layout$network
    layout_tbl <- network_layout$layout
    network_limits <- network_layout$limits

    edge_labels <- build_network_edge_labels(
        df = df,
        layout_tbl = layout_tbl,
        edge_label_position = edge_label_position,
        edge_label_offset = edge_label_offset,
        rotate_edge_labels = rotate_edge_labels,
        edge_label_rotation_mode = edge_label_rotation_mode
    )

    edge_labels <- apply_edge_label_nudge(edge_labels, edge_label_nudge)

    draw_network_plot(
        network = g,
        layout_tbl = layout_tbl,
        edge_labels = edge_labels,
        network_limits = network_limits,
        title = title,
        subtitle = subtitle,
        caption = caption,
        title_size = title_size,
        subtitle_size = subtitle_size,
        caption_size = caption_size,
        title_margin_bottom = title_margin_bottom,
        node_size_range = node_size_range,
        edge_width_range = edge_width_range,
        node_color = node_color,
        show_edge_labels = show_edge_labels,
        edge_label_size = edge_label_size,
        show_manual_legend = show_manual_legend,
        show_node_labels = show_node_labels,
        node_label_size = node_label_size,
        show_network_factor_names = show_network_factor_names,
        factor_name_size = factor_name_size,
        factor_name_fontface = factor_name_fontface,
        factor_name_color = factor_name_color,
        network_margin_top = network_margin_top,
        network_margin_right = network_margin_right,
        network_margin_bottom = network_margin_bottom,
        network_margin_left = network_margin_left,
        manual_legend_height = manual_legend_height,
        manual_legend_spacing = manual_legend_spacing,
        legend_title_size = legend_title_size,
        legend_label_size = legend_label_size
    )
}

draw_network_plot <- function(
    network,
    layout_tbl,
    edge_labels,
    network_limits,
    title,
    subtitle,
    caption,
    title_size,
    subtitle_size,
    caption_size,
    title_margin_bottom,
    node_size_range,
    edge_width_range,
    node_color,
    show_edge_labels,
    edge_label_size,
    show_manual_legend,
    show_node_labels,
    node_label_size,
    show_network_factor_names,
    factor_name_size,
    factor_name_fontface,
    factor_name_color,
    network_margin_top,
    network_margin_right,
    network_margin_bottom,
    network_margin_left,
    manual_legend_height,
    manual_legend_spacing = 0,
    legend_title_size = 4.1,
    legend_label_size = 4.1
) {
    .data <- rlang::.data

    p <- ggraph::ggraph(
        network,
        layout = "manual",
        x = layout_tbl$x,
        y = layout_tbl$y
    ) +
        ggraph::geom_edge_link(
            ggplot2::aes(
                color = .data$RIF_category,
                width = .data$RIF_value
            ),
            arrow = grid::arrow(
                length = grid::unit(4, "mm"),
                type = "closed"
            ),
            end_cap = ggraph::circle(5, "mm"),
            start_cap = ggraph::circle(5, "mm"),
            show.legend = FALSE
        ) +
        ggraph::geom_node_point(
            ggplot2::aes(size = .data$rank),
            color = node_color,
            show.legend = FALSE
        )

    if (show_node_labels) {
        p <- p +
            ggplot2::geom_text(
                data = layout_tbl,
                ggplot2::aes(
                    x = .data$label_x,
                    y = .data$label_y,
                    label = .data$label
                ),
                size = node_label_size,
                fontface = "bold",
                color = "black",
                inherit.aes = FALSE
            )
    }

    if (show_network_factor_names) {
        p <- p +
            ggplot2::geom_text(
                data = layout_tbl[!is.na(layout_tbl$factor_name), , drop = FALSE],
                ggplot2::aes(
                    x = .data$factor_x,
                    y = .data$factor_y,
                    label = .data$factor_name,
                    hjust = .data$factor_hjust,
                    vjust = .data$factor_vjust
                ),
                size = factor_name_size,
                fontface = factor_name_fontface,
                color = factor_name_color,
                inherit.aes = FALSE
            )
    }

    p <- p +
        scale_edge_color_rif_category() +
        ggraph::scale_edge_width(
            range = edge_width_range
        ) +
        ggplot2::scale_size_continuous(
            range = rev(node_size_range)
        ) +
        ggplot2::labs(
            title = title,
            subtitle = subtitle,
            caption = caption
        ) +
        ggplot2::theme_void() +
        ggplot2::coord_cartesian(
            xlim = network_limits$x,
            ylim = network_limits$y,
            clip = "off"
        ) +
        ggplot2::theme(
            plot.title = ggplot2::element_text(
                face = "bold",
                hjust = 0.5,
                size = title_size,
                color = "black",
                margin = ggplot2::margin(b = title_margin_bottom)
            ),
            plot.subtitle = ggplot2::element_text(
                face = "bold",
                hjust = 0.5,
                size = subtitle_size,
                color = "black"
            ),
            plot.caption = ggplot2::element_text(
                hjust = 1,
                size = caption_size,
                color = "black"
            ),
            plot.background = ggplot2::element_rect(fill = "white", color = NA),
            panel.background = ggplot2::element_rect(fill = "white", color = NA),
            plot.margin = ggplot2::margin(
                network_margin_top,
                network_margin_right,
                network_margin_bottom,
                network_margin_left
            )
        )

    if (show_edge_labels) {
        p <- p +
            ggplot2::geom_text(
                data = edge_labels,
                ggplot2::aes(
                    x = .data$x,
                    y = .data$y,
                    label = .data$label,
                    angle = .data$angle
                ),
                size = edge_label_size,
                color = "black",
                fontface = "bold",
                inherit.aes = FALSE
            )
    }

    if (show_manual_legend) {
        legend <- network_legend(
            node_color = node_color,
            title_size = legend_title_size,
            label_size = legend_label_size
        )

        if (manual_legend_spacing > 0) {
            p <- cowplot::plot_grid(
                p,
                rif_plot_spacer(),
                legend,
                ncol = 1,
                rel_heights = c(1, manual_legend_spacing, manual_legend_height)
            )
        } else {
            p <- cowplot::plot_grid(
                p,
                legend,
                ncol = 1,
                rel_heights = c(1, manual_legend_height)
            )
        }
    }

    p
}

prepare_network_data <- function(
    data,
    method,
    group,
    type,
    label_col,
    factor_name_col,
    from_col,
    to_col,
    rif_col,
    rank_from_col,
    rank_to_col,
    factor_name_s_col,
    factor_name_r_col,
    factor_names,
    remove_self_loops
) {
    pairwise_data <- prepare_plot_pairwise_data(
        data = data,
        method = method,
        group = group,
        type = type,
        label_col = label_col,
        factor_name_col = factor_name_col,
        source_col = from_col,
        target_col = to_col,
        rif_col = rif_col,
        rank_source_col = rank_from_col,
        rank_target_col = rank_to_col,
        source_name_col = factor_name_s_col,
        target_name_col = factor_name_r_col,
        factor_names = factor_names,
        remove_self_loops = remove_self_loops,
        empty_message = "No rows are available to build the RIF network."
    )

    pair_data <- pairwise_data$pairs

    edges <- data.frame(
        from = pair_data$factor_s,
        to = pair_data$factor_r,
        RIF_value = pair_data$rif_value,
        stringsAsFactors = FALSE
    )

    edges$RIF_category <- factor(
        rif_category(edges$RIF_value),
        levels = rif_category_levels()
    )

    list(edges = edges, nodes = pairwise_data$nodes)
}

prepare_network_layout <- function(
    edges,
    nodes,
    wrap_labels,
    wrap_width,
    label_replacements,
    show_network_factor_names,
    factor_name_wrap_width,
    factor_name_offset,
    node_adjustments,
    label_nudge,
    factor_name_nudge,
    layout,
    coord_x_pad,
    coord_y_pad
) {
    vertices <- nodes[order(nodes$rank), , drop = FALSE]
    vertices$label <- vertices$name

    if (wrap_labels) {
        vertices$label <- stringr::str_wrap(vertices$label, width = wrap_width)
    }

    if (!is.null(label_replacements)) {
        idx <- vertices$name %in% names(label_replacements)
        vertices$label[idx] <- unname(label_replacements[vertices$name[idx]])
    }

    if (show_network_factor_names) {
        vertices$factor_name <- stringr::str_wrap(
            vertices$factor_name,
            width = factor_name_wrap_width
        )
    }

    network <- igraph::graph_from_data_frame(
        d = edges[, c("from", "to", "RIF_value", "RIF_category"), drop = FALSE],
        vertices = vertices,
        directed = TRUE
    )

    layout_tbl <- ggraph::create_layout(network, layout = layout)
    layout_tbl <- as.data.frame(layout_tbl)
    layout_tbl$name <- igraph::V(network)$name

    layout_tbl <- merge(
        layout_tbl[, c("name", "x", "y"), drop = FALSE],
        vertices[, c("name", "label", "rank", "factor_name"), drop = FALSE],
        by = "name",
        all.x = TRUE,
        sort = FALSE
    )

    layout_tbl <- apply_named_xy_adjustments(layout_tbl, node_adjustments, "x", "y")

    layout_tbl$label_x <- layout_tbl$x
    layout_tbl$label_y <- layout_tbl$y
    layout_tbl <- apply_named_xy_adjustments(layout_tbl, label_nudge, "label_x", "label_y")

    radius <- sqrt(layout_tbl$x^2 + layout_tbl$y^2)
    unit_x <- ifelse(radius == 0, 0, layout_tbl$x / radius)
    unit_y <- ifelse(radius == 0, 0, layout_tbl$y / radius)

    layout_tbl$factor_x <- layout_tbl$x + factor_name_offset * unit_x
    layout_tbl$factor_y <- layout_tbl$y + factor_name_offset * unit_y
    layout_tbl$factor_hjust <- dplyr::case_when(
        layout_tbl$x > 0.10 ~ 0,
        layout_tbl$x < -0.10 ~ 1,
        TRUE ~ 0.5
    )
    layout_tbl$factor_vjust <- dplyr::case_when(
        layout_tbl$y > 0.10 ~ 0,
        layout_tbl$y < -0.10 ~ 1,
        TRUE ~ 0.5
    )

    layout_tbl <- apply_named_xy_adjustments(layout_tbl, factor_name_nudge, "factor_x", "factor_y")

    limits <- network_plot_limits(
        layout_tbl = layout_tbl,
        show_network_factor_names = show_network_factor_names,
        coord_x_pad = coord_x_pad,
        coord_y_pad = coord_y_pad
    )

    list(
        network = network,
        layout = layout_tbl,
        limits = limits
    )
}

build_network_edge_labels <- function(
    df,
    layout_tbl,
    edge_label_position,
    edge_label_offset,
    rotate_edge_labels,
    edge_label_rotation_mode
) {
    edge_labels <- merge(
        df,
        layout_tbl[, c("name", "x", "y"), drop = FALSE],
        by.x = "from",
        by.y = "name",
        all.x = TRUE,
        sort = FALSE
    )

    names(edge_labels)[names(edge_labels) == "x"] <- "x_from"
    names(edge_labels)[names(edge_labels) == "y"] <- "y_from"

    edge_labels <- merge(
        edge_labels,
        layout_tbl[, c("name", "x", "y"), drop = FALSE],
        by.x = "to",
        by.y = "name",
        all.x = TRUE,
        sort = FALSE
    )

    names(edge_labels)[names(edge_labels) == "x"] <- "x_to"
    names(edge_labels)[names(edge_labels) == "y"] <- "y_to"

    dx <- edge_labels$x_to - edge_labels$x_from
    dy <- edge_labels$y_to - edge_labels$y_from
    dist <- sqrt(dx^2 + dy^2)

    edge_labels$edge_id <- paste0(edge_labels$from, "->", edge_labels$to)
    edge_labels$x <- edge_labels$x_from +
        edge_label_position * dx +
        edge_label_offset * ifelse(dist == 0, 0, -dy / dist)
    edge_labels$y <- edge_labels$y_from +
        edge_label_position * dy +
        edge_label_offset * ifelse(dist == 0, 0, dx / dist)
    edge_labels$label <- round(edge_labels$RIF_value, 1)

    angle_raw <- atan2(dy, dx) * 180 / pi

    edge_labels$angle <- dplyr::case_when(
        !rotate_edge_labels ~ 0,
        edge_label_rotation_mode == "direction" ~ angle_raw,
        edge_label_rotation_mode == "readable" & angle_raw > 90 ~ angle_raw - 180,
        edge_label_rotation_mode == "readable" & angle_raw < -90 ~ angle_raw + 180,
        TRUE ~ angle_raw
    )

    edge_labels
}

apply_named_xy_adjustments <- function(data, adjustments, x_col, y_col) {
    if (is.null(adjustments)) {
        return(data)
    }

    for (nm in names(adjustments)) {
        idx <- data$name == nm

        if (any(idx)) {
            if (!is.null(adjustments[[nm]]$x)) {
                data[[x_col]][idx] <- data[[x_col]][idx] + adjustments[[nm]]$x
            }

            if (!is.null(adjustments[[nm]]$y)) {
                data[[y_col]][idx] <- data[[y_col]][idx] + adjustments[[nm]]$y
            }
        }
    }

    data
}

apply_edge_label_nudge <- function(edge_labels, edge_label_nudge) {
    if (is.null(edge_label_nudge)) {
        return(edge_labels)
    }

    for (ed in names(edge_label_nudge)) {
        idx <- edge_labels$edge_id == ed

        if (any(idx)) {
            if (!is.null(edge_label_nudge[[ed]]$x)) {
                edge_labels$x[idx] <- edge_labels$x[idx] + edge_label_nudge[[ed]]$x
            }

            if (!is.null(edge_label_nudge[[ed]]$y)) {
                edge_labels$y[idx] <- edge_labels$y[idx] + edge_label_nudge[[ed]]$y
            }
        }
    }

    edge_labels
}

network_plot_limits <- function(
    layout_tbl,
    show_network_factor_names,
    coord_x_pad,
    coord_y_pad
) {
    x_values <- layout_tbl$x
    y_values <- layout_tbl$y

    if (show_network_factor_names) {
        x_values <- c(x_values, layout_tbl$factor_x)
        y_values <- c(y_values, layout_tbl$factor_y)
    }

    list(
        x = range(x_values, na.rm = TRUE) + c(-coord_x_pad, coord_x_pad),
        y = range(y_values, na.rm = TRUE) + c(-coord_y_pad, coord_y_pad)
    )
}

network_legend <- function(
    node_color = "#9BE7A1",
    title_size = NULL,
    label_size = 4.1
) {
    rif_legend_palette <- rif_category_legend_palette()
    rif_labels <- names(rif_legend_palette)

    ggplot2::ggplot() +
        ggplot2::annotate("point", x = 2.20, y = 2.15, size = 5.5, color = node_color) +
        ggplot2::annotate("point", x = 2.20, y = 1.75, size = 3.0, color = node_color) +
        ggplot2::annotate("text", x = 2.50, y = 2.15, label = "Higher Rank", hjust = 0, size = label_size) +
        ggplot2::annotate("text", x = 2.50, y = 1.75, label = "Lower Rank", hjust = 0, size = label_size) +
        ggplot2::annotate(
            "segment",
            x = 2.20,
            xend = 2.45,
            y = 1.05,
            yend = 1.05,
            linewidth = 2.0,
            color = "gray40",
            arrow = grid::arrow(length = grid::unit(3.5, "mm"))
        ) +
        ggplot2::annotate(
            "segment",
            x = 2.20,
            xend = 2.45,
            y = 0.65,
            yend = 0.65,
            linewidth = 0.7,
            color = "gray70",
            arrow = grid::arrow(length = grid::unit(3.5, "mm"))
        ) +
        ggplot2::annotate(
            "text",
            x = 2.50,
            y = 1.05,
            label = "Low RIF (Strong Relationship)",
            hjust = 0,
            size = label_size
        ) +
        ggplot2::annotate(
            "text",
            x = 2.50,
            y = 0.65,
            label = "High RIF (Weak Relationship)",
            hjust = 0,
            size = label_size
        ) +
        ggplot2::annotate("segment", x = 4.50, xend = 5.00, y = 2.25, yend = 2.25, linewidth = 2.8, color = rif_legend_palette[1]) +
        ggplot2::annotate("segment", x = 4.50, xend = 5.00, y = 1.85, yend = 1.85, linewidth = 2.8, color = rif_legend_palette[2]) +
        ggplot2::annotate("segment", x = 4.50, xend = 5.00, y = 1.45, yend = 1.45, linewidth = 2.8, color = rif_legend_palette[3]) +
        ggplot2::annotate("segment", x = 4.50, xend = 5.00, y = 1.05, yend = 1.05, linewidth = 2.8, color = rif_legend_palette[4]) +
        ggplot2::annotate("segment", x = 4.50, xend = 5.00, y = 0.65, yend = 0.65, linewidth = 2.8, color = rif_legend_palette[5]) +
        ggplot2::annotate("text", x = 5.20, y = 2.25, label = rif_labels[1], hjust = 0, size = label_size) +
        ggplot2::annotate("text", x = 5.20, y = 1.85, label = rif_labels[2], hjust = 0, size = label_size) +
        ggplot2::annotate("text", x = 5.20, y = 1.45, label = rif_labels[3], hjust = 0, size = label_size) +
        ggplot2::annotate("text", x = 5.20, y = 1.05, label = rif_labels[4], hjust = 0, size = label_size) +
        ggplot2::annotate("text", x = 5.20, y = 0.65, label = rif_labels[5], hjust = 0, size = label_size) +
        ggplot2::coord_cartesian(
            xlim = c(0.4, 7.0),
            ylim = c(0.35, 2.45),
            clip = "off"
        ) +
        ggplot2::theme_void() +
        ggplot2::theme(
            plot.background = ggplot2::element_rect(fill = "white", color = NA),
            panel.background = ggplot2::element_rect(fill = "white", color = NA),
            plot.margin = ggplot2::margin(-15, 20, 0, 20)
        )
}
