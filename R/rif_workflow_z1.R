#' Run complete Z1 RIF workflow
#'
#' Runs the complete Z1 workflow for prepared RIF data: Zipf table,
#' power-law fitting, RIF computation, plots, and Excel export.
#'
#' @param rif_data An object of class `rif_tbl`, usually created with
#' `rif_prepare()`.
#' @param alpha_zipf Theoretical Zipf alpha value.
#' @param no_of_sims Number of bootstrap simulations.
#' @param threads Number of threads for `poweRlaw` bootstrap.
#' @param seed Random seed.
#' @param bootstrap_engine Bootstrap engine. `"manual"` is the recommended
#' default. `"poweRlaw"` is deprecated and will be removed in version 1.0.0.
#' @param output_dir Output directory. Required when saving files unless all
#' relevant file or directory paths are supplied explicitly.
#' @param title_prefix Plot title.
#' @param x_title X-axis title.
#' @param y_title Y-axis title.
#' @param excel_file Output Excel filename.
#' @param zipf_excel_file Output Excel filename for the Zipf table.
#' @param analysis_excel_file Output Excel filename for the complete power-law
#' analysis, including the individual bootstrap simulations.
#' @param save_excel Logical. Save RIF results to Excel?
#' @param save_plots Logical. Save Zipf plots to disk?
#' @param plot_formats Plot export format or formats. Options are `"png"` and `"pdf"`.
#' @param plot_format Deprecated alias for `plot_formats`.
#' @param plot_dir Output directory for plots. If `NULL`,
#' `results_powerlaw_basic` inside `output_dir` is used.
#' @param plot_width Plot width used when saving plots.
#' @param plot_height Plot height used when saving plots.
#' @param plot_dpi Resolution used when saving PNG plots.
#'
#' @return A list of class `rif_workflow_z1`.
#'
#' @export
rif_workflow_z1 <- function(
    rif_data,
    alpha_zipf = 1,
    no_of_sims = 1000,
    threads = 1,
    seed = 123,
    bootstrap_engine = c("manual", "poweRlaw"),
    output_dir = NULL,
    title_prefix = "Observed and theoretical Zipf distributions for ",
    x_title = "Rank",
    y_title = "Count",
    excel_file = NULL,
    zipf_excel_file = NULL,
    save_excel = FALSE,
    save_plots = FALSE,
    plot_formats = "png",
    plot_format = NULL,
    plot_dir = NULL,
    plot_width = 8,
    plot_height = 6,
    plot_dpi = 600,
    analysis_excel_file = NULL
) {
    bootstrap_engine <- match.arg(bootstrap_engine)

    if (!is.null(plot_format)) {
        plot_formats <- plot_format
    }

    valid_plot_formats <- c("png", "pdf")

    if (!all(plot_formats %in% valid_plot_formats)) {
        stop(
            "`plot_formats` must contain only: ",
            paste(valid_plot_formats, collapse = ", "),
            ".",
            call. = FALSE
        )
    }

    plot_formats <- unique(plot_formats)

    if (!inherits(rif_data, "rif_tbl")) {
        stop("`rif_data` must be an object of class `rif_tbl`.", call. = FALSE)
    }

    group_label <- unique(as.character(rif_data$group))[1]
    group_tag <- toupper(substr(group_label, 1, 3))

    if (save_excel && is.null(output_dir) &&
            (is.null(excel_file) || is.null(zipf_excel_file) ||
                is.null(analysis_excel_file))) {
        stop(
            "`output_dir` must be supplied when `save_excel = TRUE` unless ",
            "`excel_file`, `zipf_excel_file`, and `analysis_excel_file` are ",
            "supplied.",
            call. = FALSE
        )
    }

    if (save_plots && is.null(output_dir) && is.null(plot_dir)) {
        stop(
            "`output_dir` or `plot_dir` must be supplied when ",
            "`save_plots = TRUE`.",
            call. = FALSE
        )
    }

    if (save_excel && is.null(excel_file)) {
        excel_file <- file.path(
            output_dir,
            paste0(group_tag, "_RIF_3sheets.xlsx")
        )
    }

    if (save_excel && is.null(zipf_excel_file)) {
        zipf_excel_file <- file.path(
            output_dir,
            paste0(group_tag, "_RIF_zipf.xlsx")
        )
    }

    if (save_excel && is.null(analysis_excel_file)) {
        analysis_excel_file <- file.path(
            output_dir,
            paste0(group_tag, "_RIF_analysis_complete.xlsx")
        )
    }

    zipf_tbl <- rif_zipf(
        data = rif_data,
        alpha_zipf = alpha_zipf
    )

    analysis <- rif_analysis(
        data = rif_data,
        no_of_sims = no_of_sims,
        threads = threads,
        seed = seed,
        bootstrap_engine = bootstrap_engine
    )

    rif_results <- rif_compute_results(
        x = analysis,
        digits = 3
    )

    types <- unique(as.character(zipf_tbl$type))
    type_tags <- make_unique_rif_workflow_names(types)

    plots <- stats::setNames(lapply(types, function(type) {
        plot_title <- paste0(
            title_prefix,
            group_label,
            " - ",
            type
        )

        list(
            zipf = plot_zipf(
                zipf_tbl,
                type = type,
                label_col = "factor_label",
                title = plot_title,
                x_title = x_title,
                y_title = y_title
            ),
            zipf_labels = plot_zipf(
                zipf_tbl,
                type = type,
                label_col = "factor_label_small",
                title = plot_title,
                x_title = x_title,
                y_title = y_title
            )
        )
    }), types)

    files <- list()

    if (save_excel) {
        files$excel <- export_rif_excel(
            x = rif_results,
            file = excel_file,
            overwrite = TRUE
        )

        files$zipf_excel <- export_rif_excel(
            x = zipf_tbl,
            file = zipf_excel_file,
            overwrite = TRUE
        )

        files$analysis_excel <- export_rif_excel(
            x = analysis,
            file = analysis_excel_file,
            overwrite = TRUE
        )
    }

    if (save_plots) {
        if (is.null(plot_dir)) {
            plot_dir <- file.path(output_dir, "results_powerlaw_basic")
        }

        files$plots <- unlist(lapply(seq_along(types), function(i) {
            type_dir <- file.path(plot_dir, type_tags[[i]])

            export_rif_plots(
                plots = plots[[i]],
                output_dir = type_dir,
                file_prefix = paste(group_tag, type_tags[[i]], sep = "_"),
                formats = plot_formats,
                width = plot_width,
                height = plot_height,
                dpi = plot_dpi,
                overwrite = TRUE
            )
        }), use.names = FALSE)
    }

    result <- list(
        data = rif_data,
        zipf = zipf_tbl,
        analysis = analysis,
        rif_results = rif_results,
        plots = plots,
        files = files
    )

    class(result) <- "rif_workflow_z1"

    result
}

clean_rif_workflow_name <- function(x) {
    x <- gsub("[^A-Za-z0-9_-]+", "_", as.character(x))
    x <- gsub("_+", "_", x)
    x <- gsub("^_|_$", "", x)
    ifelse(nzchar(x), x, "type")
}

make_unique_rif_workflow_names <- function(x) {
    clean <- clean_rif_workflow_name(x)
    duplicated_clean <- duplicated(clean) | duplicated(clean, fromLast = TRUE)

    if (any(duplicated_clean)) {
        clean[duplicated_clean] <- paste0(
            clean[duplicated_clean],
            "_",
            seq_len(sum(duplicated_clean))
        )
    }

    clean
}
