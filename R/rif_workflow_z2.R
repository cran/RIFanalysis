#' Run complete Z2 comparative RIF workflow
#'
#' Runs the complete Z2 workflow for two RIF inputs. Both inputs must be the
#' same kind: either prepared RIF data or previously computed RIF results. If
#' the inputs are `rif_tbl` objects, the workflow runs `rif_workflow_z1()` for
#' each group and then creates the comparative tables. If the inputs are
#' `rif_results` objects, the workflow skips model fitting, RIF computation,
#' and Zipf plots, and only creates the comparative tables and Excel export.
#'
#' @param rif_data1 First object of class `rif_tbl` or `rif_results`.
#' @param rif_data2 Second object of class `rif_tbl` or `rif_results`. Must
#' have the same class family as `rif_data1`.
#' @param alpha_zipf Theoretical Zipf alpha value.
#' @param no_of_sims Number of bootstrap simulations.
#' @param threads Number of threads for `poweRlaw` bootstrap.
#' @param seed Random seed.
#' @param bootstrap_engine Bootstrap engine. `"manual"` is the recommended
#' default. `"poweRlaw"` is deprecated and will be removed in version 1.0.0.
#' @param output_dir Output directory. Required when saving files.
#' @param title_prefix Plot title.
#' @param x_title X-axis title.
#' @param y_title Y-axis title.
#' @param excel_file Output Excel filename.
#' @param save_excel Logical. Save comparative RIF results to Excel?
#' @param save_plots Logical. Save Zipf plots to disk? Only available when
#' both inputs are objects of class `rif_tbl`.
#' @param plot_formats Plot export format or formats. Options are `"png"` and `"pdf"`.
#' @param plot_format Deprecated alias for `plot_formats`.
#' @param plot_dir Output directory for plots. If `NULL`, each group subfolder
#' is used.
#' @param plot_width Plot width used when saving plots.
#' @param plot_height Plot height used when saving plots.
#' @param plot_dpi Resolution used when saving PNG plots.
#'
#' @return A list of class `rif_workflow_z2`.
#'
#' @export
rif_workflow_z2 <- function(
    rif_data1,
    rif_data2,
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
    save_excel = FALSE,
    save_plots = FALSE,
    plot_formats = "png",
    plot_format = NULL,
    plot_dir = NULL,
    plot_width = 8,
    plot_height = 6,
    plot_dpi = 600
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

    valid_input1 <- inherits(rif_data1, "rif_tbl") ||
        inherits(rif_data1, "rif_results")

    valid_input2 <- inherits(rif_data2, "rif_tbl") ||
        inherits(rif_data2, "rif_results")

    if (!valid_input1) {
        stop(
            "`rif_data1` must be an object of class `rif_tbl` or `rif_results`.",
            call. = FALSE
        )
    }

    if (!valid_input2) {
        stop(
            "`rif_data2` must be an object of class `rif_tbl` or `rif_results`.",
            call. = FALSE
        )
    }

    input_class1 <- if (inherits(rif_data1, "rif_tbl")) "rif_tbl" else "rif_results"
    input_class2 <- if (inherits(rif_data2, "rif_tbl")) "rif_tbl" else "rif_results"

    if (input_class1 != input_class2) {
        stop(
            "`rif_data1` and `rif_data2` must both be `rif_tbl` or both be ",
            "`rif_results`. Mixed inputs are not supported because they ",
            "produce incomplete workflow outputs.",
            call. = FALSE
        )
    }

    group_label_from_input <- function(x, input_class) {
        if (input_class == "rif_tbl") {
            return(unique(as.character(x$group))[1])
        }

        unique(as.character(x$all_results$Group))[1]
    }

    group_label1 <- group_label_from_input(rif_data1, input_class1)
    group_label2 <- group_label_from_input(rif_data2, input_class2)
    group_tag1 <- toupper(substr(group_label1, 1, 3))
    group_tag2 <- toupper(substr(group_label2, 1, 3))

    if ((save_excel || save_plots) && is.null(output_dir)) {
        stop(
            "`output_dir` must be supplied when `save_excel = TRUE` or ",
            "`save_plots = TRUE`.",
            call. = FALSE
        )
    }

    if (save_excel && is.null(excel_file)) {
        excel_file <- file.path(
            output_dir,
            paste0(group_tag1, "_vs_", group_tag2, "_RIF_comparative.xlsx")
        )
    }

    files <- list()
    plots <- list()

    if (input_class1 == "rif_tbl") {
        group_dir1 <- if (is.null(output_dir)) NULL else {
            file.path(output_dir, group_tag1)
        }
        group_dir2 <- if (is.null(output_dir)) NULL else {
            file.path(output_dir, group_tag2)
        }

        group_plot_dir1 <- if (is.null(plot_dir)) {
            NULL
        } else {
            file.path(plot_dir, group_tag1, "results_powerlaw_basic")
        }

        group_plot_dir2 <- if (is.null(plot_dir)) {
            NULL
        } else {
            file.path(plot_dir, group_tag2, "results_powerlaw_basic")
        }

        z1_group1 <- rif_workflow_z1(
            rif_data = rif_data1,
            alpha_zipf = alpha_zipf,
            no_of_sims = no_of_sims,
            threads = threads,
            seed = seed,
            bootstrap_engine = bootstrap_engine,
            output_dir = group_dir1,
            title_prefix = title_prefix,
            x_title = x_title,
            y_title = y_title,
            save_excel = save_excel,
            save_plots = save_plots,
            plot_formats = plot_formats,
            plot_dir = group_plot_dir1,
            plot_width = plot_width,
            plot_height = plot_height,
            plot_dpi = plot_dpi
        )

        z1_group2 <- rif_workflow_z1(
            rif_data = rif_data2,
            alpha_zipf = alpha_zipf,
            no_of_sims = no_of_sims,
            threads = threads,
            seed = seed,
            bootstrap_engine = bootstrap_engine,
            output_dir = group_dir2,
            title_prefix = title_prefix,
            x_title = x_title,
            y_title = y_title,
            save_excel = save_excel,
            save_plots = save_plots,
            plot_formats = plot_formats,
            plot_dir = group_plot_dir2,
            plot_width = plot_width,
            plot_height = plot_height,
            plot_dpi = plot_dpi
        )

        obj1 <- list(
            data = z1_group1$data,
            zipf = z1_group1$zipf,
            analysis = z1_group1$analysis,
            rif_results = z1_group1$rif_results,
            group_label = group_label1,
            input_class = input_class1
        )

        obj2 <- list(
            data = z1_group2$data,
            zipf = z1_group2$zipf,
            analysis = z1_group2$analysis,
            rif_results = z1_group2$rif_results,
            group_label = group_label2,
            input_class = input_class2
        )

        files$group1 <- z1_group1$files
        files$group2 <- z1_group2$files
        files$plots <- c(z1_group1$files$plots, z1_group2$files$plots)

        plots <- list(
            group1 = z1_group1$plots,
            group2 = z1_group2$plots
        )
    } else {
        obj1 <- list(
            data = NULL,
            zipf = NULL,
            analysis = NULL,
            rif_results = rif_data1,
            group_label = group_label1,
            input_class = input_class1
        )

        obj2 <- list(
            data = NULL,
            zipf = NULL,
            analysis = NULL,
            rif_results = rif_data2,
            group_label = group_label2,
            input_class = input_class2
        )

        if (save_plots) {
            warning(
                "`save_plots = TRUE` was ignored because Zipf plots can only ",
                "be created when both inputs are objects of class `rif_tbl`.",
                call. = FALSE
            )
        }
    }

    rif_comparison <- rif_compare_results(
        rif_results1 = obj1$rif_results,
        rif_results2 = obj2$rif_results
    )

    if (save_excel) {
        files$excel <- export_rif_excel(
            x = rif_comparison,
            file = excel_file,
            overwrite = TRUE
        )
    }

    result <- list(
        input1 = rif_data1,
        input2 = rif_data2,
        input_class1 = obj1$input_class,
        input_class2 = obj2$input_class,
        data1 = obj1$data,
        data2 = obj2$data,
        zipf1 = obj1$zipf,
        zipf2 = obj2$zipf,
        analysis1 = obj1$analysis,
        analysis2 = obj2$analysis,
        rif_results1 = obj1$rif_results,
        rif_results2 = obj2$rif_results,
        rif_comparison = rif_comparison,
        plots = plots,
        files = files
    )

    class(result) <- "rif_workflow_z2"

    result
}
