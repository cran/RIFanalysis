#' Export RIF matrix and network visualizations
#'
#' Builds and exports RIF matrix and network plots from `rif_results` or
#' `rif_compare_results` objects. File names are generated automatically from
#' the selected group tag, type, method tag, plot kind, and scope.
#'
#' @param x An object of class `rif_results` or `rif_compare_results`.
#' @param output_dir Output directory.
#' @param scope Plot scope. `"auto"` uses `"individual"` for `rif_results`
#' objects and `"both"` for `rif_compare_results` objects. `"individual"`
#' creates one plot per group, type, and method. `"combined"` creates one
#' comparative panel per type and method with one subplot per group. `"both"`
#' creates individual plots and comparative panels. `"combined"` and `"both"`
#' are only available for `rif_compare_results` objects.
#' @param plot_types Plot types to export. Options are `"matrix"` and `"network"`.
#' @param methods Optional methods to include. If `NULL`, all methods in `x`
#' are used.
#' @param types Optional types to include. If `NULL`, all types in `x` are used.
#' @param groups Optional groups to include for individual plots. If `NULL`, all
#' groups in `x` are used.
#' @param formats Output format or formats. Options are `"png"` and `"pdf"`.
#' @param file_prefix Prefix used for output file names.
#' @param matrix_width Matrix plot width.
#' @param matrix_height Matrix plot height.
#' @param network_width Network plot width.
#' @param network_height Network plot height.
#' @param combined_matrix_width Combined matrix panel width.
#' @param combined_matrix_height Combined matrix panel height.
#' @param combined_network_width Combined network panel width.
#' @param combined_network_height Combined network panel height.
#' @param units Units for plot width and height.
#' @param dpi Resolution used for PNG output.
#' @param overwrite Logical. Should existing files be overwritten?
#' @param save Logical. Save plots to disk?
#' @param matrix_args Named list of matrix-layer arguments. Common entries are
#' `label_col`, `label_size`, `axis_text_size`, `axis_title_size`,
#' `matrix_margin_top`, `matrix_margin_right`, `matrix_margin_bottom`,
#' `matrix_margin_left`, `legend_title_size`, and `legend_label_size`.
#' Arguments are passed to `rif_layer_matrix()` and `rif_legend()` as
#' appropriate.
#' @param network_args Named list of network-layer arguments. Common entries are
#' `label_col`, `factor_name_col`, `node_size_range`, `node_label_size`,
#' `factor_name_size`, `wrap_width`, `factor_name_wrap_width`,
#' `coord_x_pad`, `coord_y_pad`, `network_margin_top`,
#' `network_margin_right`, `network_margin_bottom`, `network_margin_left`,
#' and `legend_label_size`. Arguments are passed to `rif_layer_network()` and
#' `rif_legend()` as appropriate.
#'
#' @details
#' `export_rif_visuals()` builds plots through the layered RIF plotting API.
#' Individual plots are created from `rif_plot()` objects, and comparative
#' plots are created from `rif_panel()` objects. Matrix arguments control the
#' matrix layer; network arguments control the network layer. In network plots,
#' `wrap_width` controls the short node labels from `label_col`, while
#' `factor_name_wrap_width` controls the longer external factor names from
#' `factor_name_col`.
#'
#' @return A list of class `rif_visual_export` with the plot plan, plot objects,
#' and exported file paths.
#'
#' @export
export_rif_visuals <- function(
    x,
    output_dir,
    scope = c("auto", "individual", "combined", "both"),
    plot_types = c("matrix", "network"),
    methods = NULL,
    types = NULL,
    groups = NULL,
    formats = "png",
    file_prefix = "rif",
    matrix_width = 10,
    matrix_height = 7.5,
    network_width = 10,
    network_height = 7.5,
    combined_matrix_width = 16,
    combined_matrix_height = 7.2,
    combined_network_width = 16,
    combined_network_height = 7.6,
    units = "in",
    dpi = 600,
    overwrite = TRUE,
    save = TRUE,
    matrix_args = list(),
    network_args = list()
) {
    scope <- match.arg(scope)

    valid_plot_types <- c("matrix", "network")
    if (!all(plot_types %in% valid_plot_types)) {
        stop(
            "`plot_types` must contain only: ",
            paste(valid_plot_types, collapse = ", "),
            ".",
            call. = FALSE
        )
    }

    valid_formats <- c("png", "pdf")
    if (!all(formats %in% valid_formats)) {
        stop(
            "`formats` must contain only: ",
            paste(valid_formats, collapse = ", "),
            ".",
            call. = FALSE
        )
    }

    if (!inherits(x, "rif_results") && !inherits(x, "rif_compare_results")) {
        stop(
            "`x` must be an object of class `rif_results` or ",
            "`rif_compare_results`.",
            call. = FALSE
        )
    }

    scopes <- resolve_rif_visual_scopes(x = x, scope = scope)

    data <- x$all_results

    required_cols <- c("Group", "Type", "Method")
    missing_cols <- setdiff(required_cols, names(data))
    if (length(missing_cols) > 0) {
        stop(
            "These columns are missing in `x$all_results`: ",
            paste(missing_cols, collapse = ", "),
            call. = FALSE
        )
    }

    plot_types <- unique(plot_types)
    formats <- unique(formats)

    available_groups <- unique(as.character(data$Group))
    available_types <- unique(as.character(data$Type))
    available_methods <- unique(as.character(data$Method))

    if (is.null(groups)) {
        groups <- available_groups
    }

    if (is.null(types)) {
        types <- available_types
    }

    if (is.null(methods)) {
        methods <- available_methods
    }

    groups <- intersect(groups, available_groups)
    types <- intersect(types, available_types)
    methods <- intersect(methods, available_methods)

    if (length(groups) == 0 || length(types) == 0 || length(methods) == 0) {
        stop("No group, type, and method combinations are available.", call. = FALSE)
    }

    plan <- build_rif_visual_plan(
        scopes = scopes,
        groups = groups,
        types = types,
        methods = methods,
        plot_types = plot_types,
        file_prefix = file_prefix
    )

    if (nrow(plan) == 0) {
        stop("No visual export plan could be built.", call. = FALSE)
    }

    plots <- vector("list", nrow(plan))
    names(plots) <- plan$name

    for (i in seq_len(nrow(plan))) {
        row <- plan[i, , drop = FALSE]
        plot_data <- filter_rif_visual_data(
            data = data,
            group = row$group,
            groups = groups,
            type = row$type,
            method = row$method,
            scope = row$scope
        )

        if (row$scope == "combined") {
            plots[[i]] <- build_rif_combined_visual_plot(
                data = plot_data,
                groups = groups,
                plan_row = row,
                matrix_args = matrix_args,
                network_args = network_args
            )

            next
        }

        title <- build_rif_visual_title(row)
        subtitle <- paste(
            rif_visual_display_label(row$method),
            rif_visual_display_label(row$type),
            sep = " - "
        )

        plots[[i]] <- build_rif_individual_visual_plot(
            data = plot_data,
            plan_row = row,
            title = title,
            subtitle = subtitle,
            matrix_args = matrix_args,
            network_args = network_args
        )
    }

    files <- character()

    if (save) {
        files <- save_rif_visual_plots(
            plots = plots,
            plan = plan,
            output_dir = output_dir,
            formats = formats,
            matrix_width = matrix_width,
            matrix_height = matrix_height,
            network_width = network_width,
            network_height = network_height,
            combined_matrix_width = combined_matrix_width,
            combined_matrix_height = combined_matrix_height,
            combined_network_width = combined_network_width,
            combined_network_height = combined_network_height,
            units = units,
            dpi = dpi,
            overwrite = overwrite
        )
    }

    out <- list(
        plan = plan,
        plots = plots,
        files = files
    )

    class(out) <- "rif_visual_export"

    out
}

resolve_rif_visual_scopes <- function(x, scope) {
    is_compare <- inherits(x, "rif_compare_results")

    if (!is_compare && scope %in% c("combined", "both")) {
        stop(
            "`scope = \"combined\"` and `scope = \"both\"` are only ",
            "available for `rif_compare_results` objects.",
            call. = FALSE
        )
    }

    if (scope == "auto") {
        if (is_compare) {
            return(c("individual", "combined"))
        }

        return("individual")
    }

    switch(
        scope,
        individual = "individual",
        combined = "combined",
        both = c("individual", "combined")
    )
}

force_rif_visual_args <- function(args, forced) {
    args[names(forced)] <- NULL
    c(args, forced)
}

rif_visual_layer_args <- function(args, fn) {
    allowed <- setdiff(names(formals(fn)), "x")
    args[names(args) %in% allowed]
}

rif_layer_matrix_do <- function(x, args) {
    do.call(
        rif_layer_matrix,
        c(list(x = x), rif_visual_layer_args(args, rif_layer_matrix))
    )
}

rif_layer_network_do <- function(x, args) {
    do.call(
        rif_layer_network,
        c(list(x = x), rif_visual_layer_args(args, rif_layer_network))
    )
}

rif_legend_do <- function(x, args) {
    do.call(rif_legend, c(list(x = x), args))
}

rif_visual_matrix_legend_args <- function(args, show, panel = FALSE) {
    out <- list(
        show = show,
        position = rif_label_value(args$legend_position, "right")
    )

    if (!is.null(args$legend_size)) {
        out$size <- args$legend_size
    }

    if (!is.null(args$legend_spacing)) {
        out$spacing <- args$legend_spacing
    }

    if (!is.null(args$legend_title_size)) {
        out$title_size <- args$legend_title_size
    } else if (isTRUE(panel)) {
        out$title_size <- 12
    }

    if (!is.null(args$legend_label_size)) {
        out$label_size <- args$legend_label_size
    } else if (isTRUE(panel)) {
        out$label_size <- 11
    }

    out
}

rif_visual_network_legend_args <- function(args, show, panel = FALSE) {
    out <- list(show = show)

    if (!is.null(args$legend_position)) {
        out$position <- args$legend_position
    }

    if (!is.null(args$legend_size)) {
        out$size <- args$legend_size
    }

    if (!is.null(args$legend_spacing)) {
        out$spacing <- args$legend_spacing
    }

    if (!is.null(args$legend_title_size)) {
        out$title_size <- args$legend_title_size
    }

    if (!is.null(args$legend_label_size)) {
        out$label_size <- args$legend_label_size
    } else if (isTRUE(panel)) {
        out$label_size <- 4.5
    }

    out
}

build_rif_visual_plan <- function(
    scopes,
    groups,
    types,
    methods,
    plot_types,
    file_prefix
) {
    plans <- list()

    if ("individual" %in% scopes) {
        plans$individual <- expand.grid(
            scope = "individual",
            group = groups,
            type = types,
            method = methods,
            plot_type = plot_types,
            stringsAsFactors = FALSE
        )
    }

    if ("combined" %in% scopes) {
        plans$combined <- expand.grid(
            scope = "combined",
            group = NA_character_,
            type = types,
            method = methods,
            plot_type = plot_types,
            stringsAsFactors = FALSE
        )
    }

    plan <- do.call(rbind, plans)
    rownames(plan) <- NULL

    plan$group_index <- ifelse(
        is.na(plan$group),
        NA_integer_,
        match(plan$group, groups)
    )

    plan$name <- vapply(
        seq_len(nrow(plan)),
        function(i) {
            row <- plan[i, , drop = FALSE]
            parts <- if (is.na(row$group)) {
                c(
                    file_prefix,
                    row$scope,
                    row$type,
                    rif_visual_method_tag(row$method),
                    row$plot_type
                )
            } else {
                c(
                    file_prefix,
                    row$scope,
                    rif_visual_group_tag(row$group),
                    row$type,
                    rif_visual_method_tag(row$method),
                    row$plot_type
                )
            }
            clean_rif_visual_name(paste(parts, collapse = "_"))
        },
        character(1)
    )

    plan
}

filter_rif_visual_data <- function(data, group, groups = NULL, type, method, scope) {
    out <- data[
        as.character(data$Type) == type &
            as.character(data$Method) == method,
        ,
        drop = FALSE
    ]

    if (scope == "individual") {
        out <- out[as.character(out$Group) == group, , drop = FALSE]
    } else {
        out <- out[as.character(out$Group) %in% groups, , drop = FALSE]
    }

    if (nrow(out) == 0) {
        stop("No rows are available for one planned visual.", call. = FALSE)
    }

    out
}

build_rif_individual_visual_plot <- function(
    data,
    plan_row,
    title,
    subtitle,
    matrix_args,
    network_args
) {
    if (plan_row$plot_type == "matrix") {
        args <- force_rif_visual_args(
            matrix_args,
            list(
                legend_position = "right",
                label_col = "Factor_label_small"
            )
        )

        return(
            rif_plot(data, method = plan_row$method, type = plan_row$type) |>
                rif_layer_matrix_do(c(args, list(title = title, subtitle = subtitle))) |>
                rif_legend_do(rif_visual_matrix_legend_args(args, show = TRUE)) |>
                rif_render()
        )
    }

    args <- network_args
    args$show_manual_legend <- NULL
    args <- force_rif_visual_args(
        args,
        list(
            show_manual_legend = TRUE,
            show_edge_labels = TRUE,
            show_node_labels = TRUE,
            show_network_factor_names = TRUE,
            factor_name_col = "Factor_small"
        )
    )

    rif_plot(data, method = plan_row$method, type = plan_row$type) |>
        rif_layer_network_do(c(args, list(title = title, subtitle = subtitle))) |>
        rif_legend_do(rif_visual_network_legend_args(args, show = TRUE)) |>
        rif_render()
}

build_rif_combined_visual_plot <- function(
    data,
    groups,
    plan_row,
    matrix_args,
    network_args
) {
    plot_type <- plan_row$plot_type
    title <- build_rif_combined_visual_title(plan_row)

    panel_plots <- vector("list", length(groups))
    names(panel_plots) <- groups

    for (i in seq_along(groups)) {
        group <- groups[[i]]
        group_data <- data[as.character(data$Group) == group, , drop = FALSE]

        if (nrow(group_data) == 0) {
            stop("No rows are available for one combined visual group.", call. = FALSE)
        }

        panel_plots[[i]] <- rif_plot(
            group_data,
            method = plan_row$method,
            type = plan_row$type
        ) |>
            rif_labels(title = build_rif_combined_group_title(group, i))
    }

    panel <- do.call(rif_panel, c(panel_plots, list(nrow = 1))) |>
        rif_labels(title = title)

    if (plot_type == "matrix") {
        args <- force_rif_visual_args(
            matrix_args,
            list(
                label_col = "Factor_label_small"
            )
        )

        return(
            panel |>
                rif_layer_matrix_do(args) |>
                rif_legend_do(rif_visual_matrix_legend_args(args, show = TRUE, panel = TRUE)) |>
                rif_render()
        )
    }

    args <- network_args
    args$show_manual_legend <- NULL
    args <- force_rif_visual_args(
        args,
        list(
            show_edge_labels = TRUE,
            show_node_labels = TRUE,
            show_network_factor_names = TRUE,
            factor_name_col = "Factor_small"
        )
    )

    panel |>
        rif_layer_network_do(args) |>
        rif_legend_do(rif_visual_network_legend_args(args, show = TRUE, panel = TRUE)) |>
        rif_render()
}

build_rif_combined_visual_title <- function(plan_row) {
    paste(
        rif_visual_display_label(plan_row$method),
        rif_visual_display_label(plan_row$type),
        sep = " - "
    )
}

build_rif_combined_group_title <- function(group, index) {
    paste0("Group ", index, " (", group, ")")
}

build_rif_visual_title <- function(plan_row) {
    if (is.na(plan_row$group)) {
        "All groups"
    } else {
        paste0("Group ", plan_row$group_index, " (", plan_row$group, ")")
    }
}

save_rif_visual_plots <- function(
    plots,
    plan,
    output_dir,
    formats,
    matrix_width,
    matrix_height,
    network_width,
    network_height,
    combined_matrix_width,
    combined_matrix_height,
    combined_network_width,
    combined_network_height,
    units,
    dpi,
    overwrite
) {
    if (!dir.exists(output_dir)) {
        dir.create(output_dir, recursive = TRUE)
    }

    files <- unlist(lapply(formats, function(fmt) {
        file.path(output_dir, paste0(plan$name, ".", fmt))
    }), use.names = FALSE)

    if (!overwrite && any(file.exists(files))) {
        stop("One or more output files already exist.", call. = FALSE)
    }

    for (scope in unique(plan$scope)) {
        for (plot_type in unique(plan$plot_type[plan$scope == scope])) {
            idx <- which(plan$scope == scope & plan$plot_type == plot_type)
            width <- if (plot_type == "matrix") {
                if (scope == "combined") combined_matrix_width else matrix_width
            } else {
                if (scope == "combined") combined_network_width else network_width
            }
            height <- if (plot_type == "matrix") {
                if (scope == "combined") combined_matrix_height else matrix_height
            } else {
                if (scope == "combined") combined_network_height else network_height
            }

            plot_subset <- plots[idx]
            names(plot_subset) <- plan$name[idx]

            export_rif_plots(
                plots = plot_subset,
                output_dir = output_dir,
                file_prefix = "",
                formats = formats,
                width = width,
                height = height,
                units = units,
                dpi = dpi,
                overwrite = TRUE
            )
        }
    }

    invisible(files)
}

clean_rif_visual_name <- function(x) {
    x <- gsub("[^A-Za-z0-9_-]+", "_", x)
    x <- gsub("_+", "_", x)
    x <- gsub("^_|_$", "", x)
    x
}

rif_visual_group_tag <- function(group) {
    group <- trimws(as.character(group))

    if (!nzchar(group)) {
        return("GROUP")
    }

    toupper(substr(group, 1, 3))
}

rif_visual_method_tag <- function(method) {
    method <- as.character(method)

    if (method == "MLE-KS") {
        return("KS")
    }

    if (method == "Bootstrapping") {
        return("BOOT")
    }

    method
}

rif_visual_display_label <- function(x) {
    x <- gsub("_+", " ", as.character(x))
    trimws(x)
}
