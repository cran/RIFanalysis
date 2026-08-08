#' Plot a RIF matrix
#'
#' Creates a lower-triangular matrix of pairwise Relative Importance Factor
#' (RIF) values from RIF result tables.
#'
#' @param data An object of class `rif_result_tbl`, `rif_results`, or
#' `rif_compare_results`. A data frame with pairwise columns can also be used.
#' @param method Estimation method used when `data` contains multiple methods.
#' Options are `"MLE-KS"` and `"Bootstrapping"`.
#' @param group Optional group value used to filter `data`.
#' @param type Optional type value used to filter `data`.
#' @param label_col Default column used as factor labels on both matrix axes
#' when building the matrix from a RIF result table. Use a compact label
#' column, such as `"Factor_label_small"`, when axis labels need to stay short.
#' @param factor_s_label_col Optional column used for labels on the rank `s`
#' axis when building the matrix from a RIF result table. If `NULL`, `label_col`
#' is used.
#' @param factor_r_label_col Optional column used for labels on the rank `r`
#' axis when building the matrix from a RIF result table. If `NULL`, `label_col`
#' is used.
#' @param factor_s_col Column with the factor at rank s for pairwise data.
#' @param factor_r_col Column with the factor at rank r for pairwise data.
#' @param rif_col Column with RIF values.
#' @param title Plot title.
#' @param subtitle Plot subtitle.
#' @param caption Plot caption.
#' @param x_title Title for the x-axis.
#' @param y_title Title for the y-axis.
#' @param legend_position Legend position.
#' @param label_size Size of RIF labels inside cells.
#' @param axis_text_size Size of axis text.
#' @param axis_title_size Size of axis titles.
#' @param title_size Size of plot title.
#' @param subtitle_size Size of plot subtitle.
#' @param caption_size Size of plot caption.
#' @param matrix_margin_top Top plot margin.
#' @param matrix_margin_right Right plot margin.
#' @param matrix_margin_bottom Bottom plot margin.
#' @param matrix_margin_left Left plot margin.
#' @param title_margin_bottom Bottom margin for the title.
#' @param x_title_margin_top Top margin for the x-axis title.
#' @param y_title_margin_right Right margin for the y-axis title.
#' @param legend_title_size Size of legend title.
#' @param legend_label_size Size of legend labels.
#' @param show_matrix_factor_names Logical. Show longer factor names in axis
#' tick labels?
#' @param factor_s_name_col Optional source-factor long-name column.
#' @param factor_r_name_col Optional target-factor long-name column.
#' @param matrix_factor_name_wrap_width Wrap width for longer factor names and
#' compact axis tick labels.
#'
#' @return A `ggplot` object.
#'
#' @details
#' Cells are shown on and below the main diagonal, with rank `r` on the y-axis
#' and rank `s` on the x-axis. `plot_matrix()` accepts either ranked RIF result
#' tables or already pairwise data. Internal helper functions build and format
#' the pairwise data; these helpers are intentionally not exported. The layered
#' API equivalent is `rif_plot()` followed by `rif_layer_matrix()`,
#' `rif_legend()`, and `rif_render()`.
#'
#' @export
plot_matrix <- function(
    data,
    method = c("MLE-KS", "Bootstrapping"),
    group = NULL,
    type = NULL,
    label_col = "Factor_label",
    factor_s_label_col = NULL,
    factor_r_label_col = NULL,
    factor_s_col = "factor_s",
    factor_r_col = "factor_r",
    rif_col = "RIF",
    title = NULL,
    subtitle = NULL,
    caption = NULL,
    x_title = "s: Concept at rank s",
    y_title = "r: Concept at rank r",
    legend_position = "right",
    label_size = 3.8,
    axis_text_size = 10,
    axis_title_size = 12,
    title_size = 16,
    subtitle_size = 12,
    caption_size = 9,
    matrix_margin_top = 10,
    matrix_margin_right = 5,
    matrix_margin_bottom = 10,
    matrix_margin_left = 15,
    title_margin_bottom = 10,
    x_title_margin_top = 12,
    y_title_margin_right = 0,
    legend_title_size = NULL,
    legend_label_size = 10,
    show_matrix_factor_names = FALSE,
    factor_s_name_col = "factor_s_name",
    factor_r_name_col = "factor_r_name",
    matrix_factor_name_wrap_width = 14
) {
    method <- match.arg(method)

    legend_show <- !is.null(legend_position) && !identical(legend_position, "none")

    rif_plot(
        data = data,
        method = method,
        group = group,
        type = type
    ) |>
        rif_layer_matrix(
            label_col = label_col,
            factor_s_label_col = factor_s_label_col,
            factor_r_label_col = factor_r_label_col,
            factor_s_col = factor_s_col,
            factor_r_col = factor_r_col,
            rif_col = rif_col,
            title = title,
            subtitle = subtitle,
            caption = caption,
            x_title = x_title,
            y_title = y_title,
            legend_position = legend_position,
            label_size = label_size,
            axis_text_size = axis_text_size,
            axis_title_size = axis_title_size,
            title_size = title_size,
            subtitle_size = subtitle_size,
            caption_size = caption_size,
            matrix_margin_top = matrix_margin_top,
            matrix_margin_right = matrix_margin_right,
            matrix_margin_bottom = matrix_margin_bottom,
            matrix_margin_left = matrix_margin_left,
            title_margin_bottom = title_margin_bottom,
            x_title_margin_top = x_title_margin_top,
            y_title_margin_right = y_title_margin_right,
            show_matrix_factor_names = show_matrix_factor_names,
            factor_s_name_col = factor_s_name_col,
            factor_r_name_col = factor_r_name_col,
            matrix_factor_name_wrap_width = matrix_factor_name_wrap_width
        ) |>
        rif_legend(
            show = legend_show,
            position = legend_position,
            title_size = legend_title_size,
            label_size = legend_label_size
        ) |>
        rif_render()
}

prepare_matrix_plot_data <- function(
    data,
    method,
    group,
    type,
    label_col,
    factor_s_label_col,
    factor_r_label_col,
    factor_s_col,
    factor_r_col,
    rif_col,
    factor_s_name_col,
    factor_r_name_col,
    show_matrix_factor_names,
    matrix_factor_name_wrap_width
) {
    data <- as_rif_plot_data(data)
    factor_name_col <- resolve_matrix_ranked_factor_name_col(
        data = data,
        factor_s_col = factor_s_col,
        factor_r_col = factor_r_col,
        rif_col = rif_col,
        factor_s_name_col = factor_s_name_col,
        factor_r_name_col = factor_r_name_col
    )

    pairwise_data <- prepare_plot_pairwise_data(
        data = data,
        method = method,
        group = group,
        type = type,
        label_col = label_col,
        source_label_col = factor_s_label_col,
        target_label_col = factor_r_label_col,
        factor_name_col = factor_name_col,
        source_col = factor_s_col,
        target_col = factor_r_col,
        rif_col = rif_col,
        source_name_col = factor_s_name_col,
        target_name_col = factor_r_name_col,
        empty_message = "No rows are available to build the RIF matrix."
    )

    add_matrix_categories(
        df = pairwise_data$pairs,
        factor_s_levels = pairwise_data$factor_s_levels,
        factor_r_levels = pairwise_data$factor_r_levels,
        factor_s_name_col = "factor_s_name",
        factor_r_name_col = "factor_r_name",
        show_matrix_factor_names = show_matrix_factor_names,
        matrix_factor_name_wrap_width = matrix_factor_name_wrap_width
    )
}

resolve_matrix_ranked_factor_name_col <- function(
    data,
    factor_s_col,
    factor_r_col,
    rif_col,
    factor_s_name_col,
    factor_r_name_col
) {
    pair_cols <- c(factor_s_col, factor_r_col, rif_col)
    if (all(pair_cols %in% names(data))) {
        return(NULL)
    }

    candidates <- c(factor_s_name_col, factor_r_name_col, "Factor_small")
    candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
    match <- candidates[candidates %in% names(data)]

    if (length(match) == 0) {
        return(NULL)
    }

    match[[1]]
}

draw_matrix_plot <- function(
    df,
    title,
    subtitle,
    caption,
    x_title,
    y_title,
    legend_position,
    legend_spacing = NULL,
    label_size,
    axis_text_size,
    axis_title_size,
    title_size,
    subtitle_size,
    caption_size,
    matrix_margin_top,
    matrix_margin_right,
    matrix_margin_bottom,
    matrix_margin_left,
    title_margin_bottom,
    x_title_margin_top,
    y_title_margin_right,
    legend_title_size = NULL,
    legend_label_size = 10
) {
    .data <- rlang::.data

    ggplot2::ggplot(
        df,
        ggplot2::aes(
            x = .data$factor_s_plot,
            y = .data$factor_r_plot,
            fill = .data$rif_category
        )
    ) +
        ggplot2::geom_tile(color = "white", linewidth = 0.4) +
        ggplot2::geom_text(
            ggplot2::aes(label = round(.data$rif_value, 1)),
            size = label_size,
            fontface = "bold"
        ) +
        scale_fill_rif_category() +
        ggplot2::labs(
            title = title,
            subtitle = subtitle,
            caption = caption,
            x = x_title,
            y = y_title
        ) +
        ggplot2::coord_fixed() +
        ggplot2::theme_minimal() +
        ggplot2::theme(
            plot.background = ggplot2::element_rect(fill = "white", color = NA),
            panel.background = ggplot2::element_rect(fill = "white", color = NA),
            legend.background = ggplot2::element_rect(fill = "white", color = NA),
            legend.key = ggplot2::element_rect(fill = "white", color = NA),
            legend.position = legend_position,
            legend.box.spacing = if (is.null(legend_spacing)) {
                NULL
            } else {
                grid::unit(legend_spacing, "lines")
            },
            legend.title = ggplot2::element_text(
                face = "bold",
                size = legend_title_size
            ),
            legend.text = ggplot2::element_text(size = legend_label_size),
            plot.title = ggplot2::element_text(
                face = "bold",
                hjust = 0.5,
                size = title_size,
                margin = ggplot2::margin(b = title_margin_bottom)
            ),
            plot.subtitle = ggplot2::element_text(
                face = "bold",
                hjust = 0.5,
                size = subtitle_size
            ),
            plot.caption = ggplot2::element_text(
                hjust = 1,
                size = caption_size
            ),
            axis.title = ggplot2::element_text(
                face = "bold",
                size = axis_title_size
            ),
            axis.title.x = ggplot2::element_text(
                margin = ggplot2::margin(t = x_title_margin_top)
            ),
            axis.title.y = ggplot2::element_text(
                margin = ggplot2::margin(r = y_title_margin_right)
            ),
            axis.text.x = ggplot2::element_text(
                angle = 45,
                hjust = 1,
                vjust = 1,
                face = "bold",
                size = axis_text_size,
                lineheight = 0.85
            ),
            axis.text.y = ggplot2::element_text(
                face = "bold",
                size = axis_text_size,
                lineheight = 0.85
            ),
            panel.grid = ggplot2::element_blank(),
            plot.margin = ggplot2::margin(
                matrix_margin_top,
                matrix_margin_right,
                matrix_margin_bottom,
                matrix_margin_left
            )
        )
}

add_matrix_categories <- function(
    df,
    factor_s_levels,
    factor_r_levels,
    factor_s_name_col,
    factor_r_name_col,
    show_matrix_factor_names,
    matrix_factor_name_wrap_width
) {
    df$rif_category <- factor(
        rif_category(df$rif_value),
        levels = rif_category_levels()
    )

    df$factor_s <- factor(df$factor_s, levels = factor_s_levels)
    df$factor_r <- factor(df$factor_r, levels = factor_r_levels)

    df <- add_matrix_axis_labels(
        df = df,
        factor_s_levels = factor_s_levels,
        factor_r_levels = factor_r_levels,
        factor_s_name_col = factor_s_name_col,
        factor_r_name_col = factor_r_name_col,
        show_matrix_factor_names = show_matrix_factor_names,
        matrix_factor_name_wrap_width = matrix_factor_name_wrap_width
    )

    df
}

add_matrix_axis_labels <- function(
    df,
    factor_s_levels,
    factor_r_levels,
    factor_s_name_col,
    factor_r_name_col,
    show_matrix_factor_names,
    matrix_factor_name_wrap_width
) {
    if (
        show_matrix_factor_names &&
            factor_s_name_col %in% names(df) &&
            factor_r_name_col %in% names(df)
    ) {
        x_map <- unique(
            data.frame(
                factor = as.character(df$factor_s),
                name = as.character(df[[factor_s_name_col]]),
                stringsAsFactors = FALSE
            )
        )

        y_map <- unique(
            data.frame(
                factor = as.character(df$factor_r),
                name = as.character(df[[factor_r_name_col]]),
                stringsAsFactors = FALSE
            )
        )

        x_map$label <- paste0(
            x_map$factor,
            "\n(",
            stringr::str_wrap(x_map$name, width = matrix_factor_name_wrap_width),
            ")"
        )

        y_map$label <- paste0(
            y_map$factor,
            "\n(",
            stringr::str_wrap(y_map$name, width = matrix_factor_name_wrap_width),
            ")"
        )

        x_labels_ordered <- x_map$label[match(factor_s_levels, x_map$factor)]
        y_labels_ordered <- y_map$label[match(rev(factor_r_levels), y_map$factor)]

        df$factor_s_plot <- x_map$label[match(as.character(df$factor_s), x_map$factor)]
        df$factor_r_plot <- y_map$label[match(as.character(df$factor_r), y_map$factor)]

        df$factor_s_plot <- factor(df$factor_s_plot, levels = x_labels_ordered)
        df$factor_r_plot <- factor(df$factor_r_plot, levels = y_labels_ordered)
    } else {
        x_labels_ordered <- matrix_axis_label(
            factor_s_levels,
            width = matrix_factor_name_wrap_width
        )
        y_labels_ordered <- matrix_axis_label(
            rev(factor_r_levels),
            width = matrix_factor_name_wrap_width
        )

        df$factor_s_plot <- matrix_axis_label(
            as.character(df$factor_s),
            width = matrix_factor_name_wrap_width
        )
        df$factor_r_plot <- matrix_axis_label(
            as.character(df$factor_r),
            width = matrix_factor_name_wrap_width
        )

        df$factor_s_plot <- factor(df$factor_s_plot, levels = x_labels_ordered)
        df$factor_r_plot <- factor(df$factor_r_plot, levels = y_labels_ordered)
    }

    df
}

matrix_axis_label <- function(x, width) {
    x <- as.character(x)
    has_parentheses <- grepl("^.+ \\(.+\\)$", x)
    out <- stringr::str_wrap(x, width = width)

    if (any(has_parentheses)) {
        prefix <- sub("^(.+) \\((.+)\\)$", "\\1", x[has_parentheses])
        detail <- sub("^(.+) \\((.+)\\)$", "\\2", x[has_parentheses])
        out[has_parentheses] <- paste0(
            prefix,
            "\n(",
            stringr::str_wrap(detail, width = width),
            ")"
        )
    }

    out
}

matrix_legend <- function() {
    rif_legend_palette <- rif_category_legend_palette()

    df_leg <- data.frame(
        y = c(0.66, 0.64, 0.62, 0.60, 0.58),
        label = names(rif_legend_palette),
        fill  = names(rif_legend_palette)
    )

    ggplot2::ggplot(df_leg) +
        ggplot2::geom_tile(
            ggplot2::aes(
                x = 0.34,
                y = df_leg$y,
                fill = df_leg$fill
            ),
            width  = 0.35,
            height = 0.015,
        ) +

        ggplot2::geom_text(
            ggplot2::aes(
                x = 0.40,
                y = df_leg$y,
                label = df_leg$label
            ),
            hjust = 0,
            size  = 3.8
        ) +

        ggplot2::annotate(
            "text",
            x = 0.52,
            y = 0.68,
            label = "RIF Category",
            hjust = 0.5,
            fontface = "bold",
            size = 4.5
        ) +

        ggplot2::scale_fill_manual(values = rif_legend_palette) +

        ggplot2::coord_cartesian(
            xlim = c(0, 1),
            ylim = c(0.35, 0.80),
            expand = FALSE
        ) +

        ggplot2::theme_void() +
        ggplot2::theme(
            legend.position = "none",
            plot.margin = ggplot2::margin(0, 0, 0, 0)
        )
}
