#' Run Z3 RIF visual workflow
#'
#' Creates matrix and network visualizations from individual or comparative RIF
#' results. The workflow accepts only `rif_results` and `rif_compare_results`
#' objects; use `rif_workflow_z1()` or `rif_workflow_z2()` first when starting
#' from prepared RIF tables.
#'
#' @param x An object of class `rif_results` or `rif_compare_results`.
#' @param output_dir Output directory.
#' @param scope Plot scope. Uses the same logic as `export_rif_visuals()`:
#' `"auto"` becomes `"individual"` for `rif_results` and `"both"` for
#' `rif_compare_results`.
#' @param plot_types Plot types to export. Options are `"matrix"` and `"network"`.
#' @param methods Optional methods to include. If `NULL`, all methods in `x`
#' are used.
#' @param types Optional types to include. If `NULL`, all types in `x` are used.
#' @param groups Optional groups to include for individual plots. If `NULL`, all
#' groups in `x` are used.
#' @param plot_formats Output format or formats. Options are `"png"` and `"pdf"`.
#' @param matrix_width Matrix plot width.
#' @param matrix_height Matrix plot height.
#' @param network_width Network plot width.
#' @param network_height Network plot height.
#' @param combined_matrix_width Combined matrix panel width.
#' @param combined_matrix_height Combined matrix panel height.
#' @param combined_network_width Combined network panel width.
#' @param combined_network_height Combined network panel height.
#' @param units Units for plot width and height.
#' @param plot_dpi Resolution used for PNG output.
#' @param overwrite Logical. Should existing files be overwritten?
#' @param save_plots Logical. Save plots to disk?
#' @param dpi Deprecated alias for `plot_dpi`. It will be removed in version
#' 1.0.0.
#' @param save Deprecated alias for `save_plots`. It will be removed in version
#' 1.0.0.
#' @param matrix_args Named list of additional arguments passed to
#' `plot_matrix()`.
#' @param network_args Named list of additional arguments passed to `plot_network()`.
#'
#' @return A list of class `rif_workflow_z3`.
#'
#' @export
rif_workflow_z3 <- function(
    x,
    output_dir = "Z3_results_RIF_visuals",
    scope = c("auto", "individual", "combined", "both"),
    plot_types = c("matrix", "network"),
    methods = NULL,
    types = NULL,
    groups = NULL,
    plot_formats = "png",
    matrix_width = 10,
    matrix_height = 7.5,
    network_width = 10,
    network_height = 7.5,
    combined_matrix_width = 16,
    combined_matrix_height = 7.2,
    combined_network_width = 16,
    combined_network_height = 7.6,
    units = "in",
    plot_dpi = 600,
    overwrite = TRUE,
    save_plots = FALSE,
    matrix_args = list(),
    network_args = list(),
    dpi = NULL,
    save = NULL
) {
    plot_dpi_supplied <- !missing(plot_dpi)
    save_plots_supplied <- !missing(save_plots)

    if (!is.null(dpi)) {
        warning(
            "`dpi` is deprecated and will be removed in RIFanalysis 1.0.0. ",
            "Use `plot_dpi` instead.",
            call. = FALSE
        )
        if (plot_dpi_supplied && !identical(plot_dpi, dpi)) {
            stop("`plot_dpi` and deprecated `dpi` must be identical.", call. = FALSE)
        }
        plot_dpi <- dpi
    }

    if (!is.null(save)) {
        warning(
            "`save` is deprecated and will be removed in RIFanalysis 1.0.0. ",
            "Use `save_plots` instead.",
            call. = FALSE
        )
        if (save_plots_supplied && !identical(save_plots, save)) {
            stop("`save_plots` and deprecated `save` must be identical.", call. = FALSE)
        }
        save_plots <- save
    }

    scope <- match.arg(scope)

    if (!inherits(x, "rif_results") && !inherits(x, "rif_compare_results")) {
        stop(
            "`x` must be an object of class `rif_results` or ",
            "`rif_compare_results`.",
            call. = FALSE
        )
    }

    visual_export <- export_rif_visuals(
        x = x,
        output_dir = output_dir,
        scope = scope,
        plot_types = plot_types,
        methods = methods,
        types = types,
        groups = groups,
        formats = plot_formats,
        save = FALSE,
        matrix_args = matrix_args,
        network_args = network_args
    )

    files <- character()

    if (save_plots) {
        files <- save_rif_workflow_z3_plots(
            x = x,
            plots = visual_export$plots,
            plan = visual_export$plan,
            output_dir = output_dir,
            groups = groups,
            formats = plot_formats,
            matrix_width = matrix_width,
            matrix_height = matrix_height,
            network_width = network_width,
            network_height = network_height,
            combined_matrix_width = combined_matrix_width,
            combined_matrix_height = combined_matrix_height,
            combined_network_width = combined_network_width,
            combined_network_height = combined_network_height,
            units = units,
            dpi = plot_dpi,
            overwrite = overwrite
        )
    }

    out <- list(
        input = x,
        plan = visual_export$plan,
        plots = visual_export$plots,
        files = files
    )

    class(out) <- "rif_workflow_z3"

    out
}

save_rif_workflow_z3_plots <- function(
    x,
    plots,
    plan,
    output_dir,
    groups,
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
    formats <- unique(formats)
    comparison_tag <- rif_workflow_z3_comparison_tag(x, groups)

    files <- unlist(lapply(formats, function(fmt) {
        vapply(seq_len(nrow(plan)), function(i) {
            rif_workflow_z3_file(
                plan[i, , drop = FALSE],
                output_dir,
                comparison_tag,
                fmt
            )
        }, character(1))
    }), use.names = FALSE)

    if (!overwrite && any(file.exists(files))) {
        stop("One or more output files already exist.", call. = FALSE)
    }

    for (fmt in formats) {
        for (i in seq_len(nrow(plan))) {
            row <- plan[i, , drop = FALSE]
            file <- rif_workflow_z3_file(row, output_dir, comparison_tag, fmt)
            output_subdir <- dirname(file)
            plot_name <- tools::file_path_sans_ext(basename(file))

            size <- rif_workflow_z3_plot_size(
                row = row,
                matrix_width = matrix_width,
                matrix_height = matrix_height,
                network_width = network_width,
                network_height = network_height,
                combined_matrix_width = combined_matrix_width,
                combined_matrix_height = combined_matrix_height,
                combined_network_width = combined_network_width,
                combined_network_height = combined_network_height
            )

            export_rif_plots(
                plots = stats::setNames(list(plots[[i]]), plot_name),
                output_dir = output_subdir,
                file_prefix = "",
                formats = fmt,
                width = size$width,
                height = size$height,
                units = units,
                dpi = dpi,
                overwrite = TRUE
            )
        }
    }

    invisible(files)
}

rif_workflow_z3_file <- function(row, output_dir, comparison_tag, fmt) {
    type_tag <- clean_rif_visual_name(row$type)
    method_tag <- rif_visual_method_tag(row$method)
    plot_type <- clean_rif_visual_name(row$plot_type)

    if (row$scope == "individual") {
        group_tag <- rif_visual_group_tag(row$group)
        folder <- file.path(
            output_dir,
            "individual",
            paste(group_tag, method_tag, sep = "_"),
            type_tag
        )
        name <- paste(group_tag, type_tag, method_tag, plot_type, sep = "_")
    } else {
        folder <- file.path(output_dir, "combined", method_tag, type_tag)
        name <- paste(comparison_tag, type_tag, method_tag, plot_type, sep = "_")
    }

    file.path(folder, paste0(clean_rif_visual_name(name), ".", fmt))
}

rif_workflow_z3_plot_size <- function(
    row,
    matrix_width,
    matrix_height,
    network_width,
    network_height,
    combined_matrix_width,
    combined_matrix_height,
    combined_network_width,
    combined_network_height
) {
    if (row$plot_type == "matrix") {
        if (row$scope == "combined") {
            return(list(
                width = combined_matrix_width,
                height = combined_matrix_height
            ))
        }

        return(list(width = matrix_width, height = matrix_height))
    }

    if (row$scope == "combined") {
        return(list(width = combined_network_width, height = combined_network_height))
    }

    list(width = network_width, height = network_height)
}

rif_workflow_z3_comparison_tag <- function(x, groups) {
    available_groups <- unique(as.character(x$all_results$Group))

    if (!is.null(groups)) {
        available_groups <- intersect(groups, available_groups)
    }

    group_tags <- vapply(available_groups, rif_visual_group_tag, character(1))
    paste(group_tags, collapse = "_vs_")
}
