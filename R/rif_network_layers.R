rif_require_network_layer <- function(x) {
    if (!is_rif_plot(x) && !is_rif_panel(x)) {
        stop("`x` must be a `rif_plot` or `rif_panel` object.", call. = FALSE)
    }

    if (!identical(x$layers$plot_type, "network")) {
        stop("Add `rif_layer_network()` before configuring network layers.", call. = FALSE)
    }

    x
}

#' Configure network nodes
#'
#' Updates node settings for a stored network layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a network layer.
#' @param color Node color.
#' @param size_range Numeric range for node sizes.
#' @param size_by Node size variable. Currently only `"rank"` is supported.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_layer_nodes <- function(
    x,
    color = NULL,
    size_range = NULL,
    size_by = NULL
) {
    x <- rif_require_network_layer(x)

    if (!is.null(size_by) && !identical(size_by, "rank")) {
        stop("`size_by` currently supports only \"rank\".", call. = FALSE)
    }

    if (!is.null(color)) {
        x$layers$network$node_color <- color
    }

    if (!is.null(size_range)) {
        x$layers$network$node_size_range <- size_range
    }

    x
}

#' Configure network edges
#'
#' Updates edge settings for a stored network layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a network layer.
#' @param width_range Numeric range for edge widths.
#' @param width_by Edge width variable. Currently only `"rif_value"` is
#' supported.
#' @param color_by Edge color variable. Currently only `"rif_category"` is
#' supported.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_layer_edges <- function(
    x,
    width_range = NULL,
    width_by = NULL,
    color_by = NULL
) {
    x <- rif_require_network_layer(x)

    if (!is.null(width_by) && !identical(width_by, "rif_value")) {
        stop("`width_by` currently supports only \"rif_value\".", call. = FALSE)
    }

    if (!is.null(color_by) && !identical(color_by, "rif_category")) {
        stop("`color_by` currently supports only \"rif_category\".", call. = FALSE)
    }

    if (!is.null(width_range)) {
        x$layers$network$edge_width_range <- width_range
    }

    x
}

#' Configure network edge labels
#'
#' Updates edge-label settings for a stored network layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a network layer.
#' @param show Logical. Show RIF values on edges?
#' @param size Edge label size.
#' @param position Relative position of labels along each edge.
#' @param offset Perpendicular offset for edge labels.
#' @param rotate Logical. Rotate edge labels with edge direction?
#' @param rotation_mode Rotation mode for edge labels. Options are `"readable"`
#' and `"direction"`.
#' @param nudge Named list with x/y nudges for edge labels.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_layer_edge_labels <- function(
    x,
    show = NULL,
    size = NULL,
    position = NULL,
    offset = NULL,
    rotate = NULL,
    rotation_mode = NULL,
    nudge = NULL
) {
    x <- rif_require_network_layer(x)

    if (!is.null(rotation_mode)) {
        rotation_mode <- match.arg(rotation_mode, c("readable", "direction"))
        x$layers$network$edge_label_rotation_mode <- rotation_mode
    }

    if (!is.null(show)) {
        x$layers$network$show_edge_labels <- show
    }

    if (!is.null(size)) {
        x$layers$network$edge_label_size <- size
    }

    if (!is.null(position)) {
        x$layers$network$edge_label_position <- position
    }

    if (!is.null(offset)) {
        x$layers$network$edge_label_offset <- offset
    }

    if (!is.null(rotate)) {
        x$layers$network$rotate_edge_labels <- rotate
    }

    if (!is.null(nudge)) {
        x$layers$network$edge_label_nudge <- nudge
    }

    x
}

#' Configure network labels
#'
#' Updates node-label and factor-name label settings for a stored network layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a network layer.
#' @param show_node_labels Logical. Show node labels?
#' @param node_label_size Node label size.
#' @param factor_names Optional named character vector with longer factor names.
#' @param factor_name_size Factor name label size.
#' @param factor_name_color Factor name label color.
#' @param factor_name_fontface Factor name label font face.
#' @param wrap_labels Logical. Wrap node labels?
#' @param wrap_width Wrap width for node labels.
#' @param factor_name_wrap_width Wrap width for longer factor names.
#' @param label_replacements Optional named character vector with replacement
#' node labels.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_network_labels <- function(
    x,
    show_node_labels = NULL,
    node_label_size = NULL,
    factor_names = NULL,
    factor_name_size = NULL,
    factor_name_color = NULL,
    factor_name_fontface = NULL,
    wrap_labels = NULL,
    wrap_width = NULL,
    factor_name_wrap_width = NULL,
    label_replacements = NULL
) {
    x <- rif_require_network_layer(x)

    if (!is.null(show_node_labels)) {
        x$layers$network$show_node_labels <- show_node_labels
    }

    if (!is.null(node_label_size)) {
        x$layers$network$node_label_size <- node_label_size
    }

    if (!is.null(factor_names)) {
        x$layers$network$factor_names <- factor_names
    }

    if (!is.null(factor_name_size)) {
        x$layers$network$factor_name_size <- factor_name_size
    }

    if (!is.null(factor_name_color)) {
        x$layers$network$factor_name_color <- factor_name_color
    }

    if (!is.null(factor_name_fontface)) {
        x$layers$network$factor_name_fontface <- factor_name_fontface
    }

    if (!is.null(wrap_labels)) {
        x$layers$network$wrap_labels <- wrap_labels
    }

    if (!is.null(wrap_width)) {
        x$layers$network$wrap_width <- wrap_width
    }

    if (!is.null(factor_name_wrap_width)) {
        x$layers$network$factor_name_wrap_width <- factor_name_wrap_width
    }

    if (!is.null(label_replacements)) {
        x$layers$network$label_replacements <- label_replacements
    }

    x
}

#' Configure network layout
#'
#' Updates layout and nudge settings for a stored network layer.
#'
#' @param x A `rif_plot` or `rif_panel` object with a network layer.
#' @param layout Network layout. Defaults to `"circle"`.
#' @param node_adjustments Named list with x/y adjustments for node positions.
#' @param label_nudge Named list with x/y nudges for node labels.
#' @param edge_label_nudge Named list with x/y nudges for edge labels.
#' @param factor_name_nudge Named list with x/y nudges for longer factor names.
#' @param factor_name_offset Distance from each node to its longer factor name.
#' @param coord_x_pad Extra x padding.
#' @param coord_y_pad Extra y padding.
#' @param margin Numeric vector of length four for top, right, bottom, and left
#' plot margins.
#' @param title_margin_bottom Bottom margin for the title.
#'
#' @return A `rif_plot` or `rif_panel` object.
#'
#' @export
rif_network_layout <- function(
    x,
    layout = NULL,
    node_adjustments = NULL,
    label_nudge = NULL,
    edge_label_nudge = NULL,
    factor_name_nudge = NULL,
    factor_name_offset = NULL,
    coord_x_pad = NULL,
    coord_y_pad = NULL,
    margin = NULL,
    title_margin_bottom = NULL
) {
    x <- rif_require_network_layer(x)

    if (!is.null(layout)) {
        x$layers$network$layout <- layout
    }

    if (!is.null(node_adjustments)) {
        x$layers$network$node_adjustments <- node_adjustments
    }

    if (!is.null(label_nudge)) {
        x$layers$network$label_nudge <- label_nudge
    }

    if (!is.null(edge_label_nudge)) {
        x$layers$network$edge_label_nudge <- edge_label_nudge
    }

    if (!is.null(factor_name_nudge)) {
        x$layers$network$factor_name_nudge <- factor_name_nudge
    }

    if (!is.null(factor_name_offset)) {
        x$layers$network$factor_name_offset <- factor_name_offset
    }

    if (!is.null(coord_x_pad)) {
        x$layers$network$coord_x_pad <- coord_x_pad
    }

    if (!is.null(coord_y_pad)) {
        x$layers$network$coord_y_pad <- coord_y_pad
    }

    if (!is.null(margin)) {
        if (!is.numeric(margin) || length(margin) != 4) {
            stop("`margin` must be a numeric vector of length four.", call. = FALSE)
        }

        x$layers$network$network_margin_top <- margin[[1]]
        x$layers$network$network_margin_right <- margin[[2]]
        x$layers$network$network_margin_bottom <- margin[[3]]
        x$layers$network$network_margin_left <- margin[[4]]
    }

    if (!is.null(title_margin_bottom)) {
        x$layers$network$title_margin_bottom <- title_margin_bottom
    }

    x
}
