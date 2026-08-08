#' Plot observed and theoretical Zipf distributions
#'
#' Creates a Zipf plot comparing observed counts with theoretical Zipf
#' counts computed by `rif_zipf()`. Labels can optionally be added.
#'
#' @param x An object of class `rif_zipf_tbl`, usually created with
#'   `rif_zipf()`.
#' @param group Optional group value used to filter `x`.
#' @param type Optional type value used to filter `x`.
#' @param label_col Optional column used for labels. Use `NULL` for no labels.
#' @param title Plot title.
#' @param x_title X-axis title.
#' @param y_title Y-axis title.
#' @param legend_title Legend title.
#' @param label_size Label size.
#' @param label_nudge_x Horizontal adjustment for labels.
#' @param label_nudge_y Vertical adjustment for labels.
#' @param label_force Repulsion force used by `ggrepel`.
#' @param show_observed Logical. Show observed counts.
#' @param show_theoretical Logical. Show theoretical Zipf counts.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' df <- data.frame(
#'     Factor = c("A", "B", "C", "D", "E", "F"),
#'     Count = c(100, 60, 35, 20, 12, 8)
#' )
#'
#' rif_data <- rif_prepare(
#'     data = df,
#'     factor_col = "Factor",
#'     count_col = "Count",
#'     prefix = "T"
#' )
#'
#' zipf_tbl <- rif_zipf(rif_data)
#'
#' plot_zipf(zipf_tbl)
#'
#' plot_zipf(
#'     zipf_tbl,
#'     label_col = "factor_label"
#' )
#'
#' @export
plot_zipf <- function(
    x,
    group = NULL,
    type = NULL,
    label_col = NULL,
    title = "Observed and theoretical Zipf distributions",
    x_title = "Rank",
    y_title = "Count",
    legend_title = "Distribution:",
    label_size = 3.5,
    label_nudge_x = 0,
    label_nudge_y = 0,
    label_force = 1,
    show_observed = TRUE,
    show_theoretical = TRUE
) {
    .data <- rlang::.data

    if (!inherits(x, "rif_zipf_tbl")) {
        stop("`x` must be an object of class `rif_zipf_tbl`.", call. = FALSE)
    }

    required_cols <- c("group", "type", "rank", "count", "zipfs")

    missing_cols <- setdiff(required_cols, names(x))

    if (length(missing_cols) > 0) {
        stop(
            "These columns are missing in `x`: ",
            paste(missing_cols, collapse = ", "),
            call. = FALSE
        )
    }

    if (!show_observed && !show_theoretical) {
        stop(
            "At least one of `show_observed` or `show_theoretical` must be TRUE.",
            call. = FALSE
        )
    }

    if (!is.null(label_col) && !label_col %in% names(x)) {
        stop(
            "Column `", label_col, "` not found in `x`.",
            call. = FALSE
        )
    }

    x <- filter_zipf_plot_data(
        x = x,
        group = group,
        type = type
    )

    p <- ggplot2::ggplot(
        x,
        ggplot2::aes(
            x = .data$rank,
            y = .data$count
        )
    ) +
        ggplot2::theme_bw() +
        ggplot2::labs(
            x = x_title,
            y = y_title,
            title = title
        ) +
        ggplot2::theme(
            legend.position = "top"
        )

    if (show_observed) {
        p <- p +
            ggplot2::geom_point(
                ggplot2::aes(color = "Observed")
            ) +
            ggplot2::geom_line(
                ggplot2::aes(color = "Observed")
            )
    }

    if (show_theoretical) {
        p <- p +
            ggplot2::geom_point(
                ggplot2::aes(
                    y = .data$zipfs,
                    color = "Theoretical"
                )
            ) +
            ggplot2::geom_line(
                ggplot2::aes(
                    y = .data$zipfs,
                    color = "Theoretical"
                )
            )
    }

    p <- p +
        ggplot2::scale_colour_manual(
            name = legend_title,
            values = c(
                "Observed" = "black",
                "Theoretical" = "red"
            )
        )

    if (!is.null(label_col)) {
        p <- p +
            ggrepel::geom_text_repel(
                ggplot2::aes(
                    label = .data[[label_col]]
                ),
                size = label_size,
                nudge_x = label_nudge_x,
                nudge_y = label_nudge_y,
                force = label_force,
                max.overlaps = Inf,
                box.padding = 0.35,
                point.padding = 0.25,
                segment.color = "gray50",
                show.legend = FALSE
            )
    }

    p
}

filter_zipf_plot_data <- function(x, group, type) {
    if (!is.null(group)) {
        if (!group %in% unique(as.character(x$group))) {
            stop("Group `", group, "` was not found in `x`.", call. = FALSE)
        }

        x <- x[as.character(x$group) == group, , drop = FALSE]
    }

    if (!is.null(type)) {
        if (!type %in% unique(as.character(x$type))) {
            stop("Type `", type, "` was not found in `x`.", call. = FALSE)
        }

        x <- x[as.character(x$type) == type, , drop = FALSE]
    }

    if (nrow(x) == 0) {
        stop("No rows are available for the selected group/type.", call. = FALSE)
    }

    groups <- unique(as.character(x$group))
    types <- unique(as.character(x$type))

    if (length(groups) > 1) {
        stop("`x` contains multiple groups. Use `group` to select one.", call. = FALSE)
    }

    if (length(types) > 1) {
        stop("`x` contains multiple types. Use `type` to select one.", call. = FALSE)
    }

    x
}
