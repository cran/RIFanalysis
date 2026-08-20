#' Export RIF results to Excel
#'
#' Exports RIF analyses, RIF results, comparative RIF results, or Zipf tables
#' to an Excel workbook. Zipf tables are exported with one consolidated
#' `ZIPF_ALL` sheet and one additional sheet per type.
#'
#' @param x An object of class `rif_analysis`, `rif_results`,
#' `rif_compare_results`, or `rif_zipf_tbl`.
#' @param file Output Excel file path.
#' @param overwrite Logical. Should existing files be overwritten?
#'
#' @return The output file path, invisibly.
#'
#' @export
export_rif_excel <- function(
    x,
    file,
    overwrite = TRUE
) {

    output_dir <- dirname(file)

    if (!dir.exists(output_dir)) {
        dir.create(output_dir,
                   recursive = TRUE,
                   showWarnings = FALSE)
    }

    wb <- openxlsx::createWorkbook()

    if (inherits(x, "rif_analysis")) {

        analysis_sheets <- list(
            DATA = x$data,
            KS = x$tables$ks,
            BOOTSTRAP = x$tables$bootstrap,
            KS_BOOT = x$tables$ks_boot,
            BOOT_SIMULATIONS = combine_bootstrap_simulations(x)
        )

        for (sheet_name in names(analysis_sheets)) {
            openxlsx::addWorksheet(wb, sheet_name)
            openxlsx::writeData(wb, sheet_name, analysis_sheets[[sheet_name]])
        }

    } else if (inherits(x, "rif_zipf_tbl")) {

        openxlsx::addWorksheet(wb, "ZIPF_ALL")

        openxlsx::writeData(wb, "ZIPF_ALL", x)

        zipf_types <- unique(as.character(x$type))
        zipf_types <- zipf_types[!is.na(zipf_types)]
        zipf_sheet_names <- make_unique_excel_sheet_names(
            paste0("ZIPF_", zipf_types)
        )

        for (i in seq_along(zipf_types)) {
            type_data <- x[as.character(x$type) == zipf_types[[i]], , drop = FALSE]

            openxlsx::addWorksheet(wb, zipf_sheet_names[[i]])
            openxlsx::writeData(wb, zipf_sheet_names[[i]], type_data)
        }

    } else if (inherits(x, "rif_results")) {

        openxlsx::addWorksheet(wb, "KS")
        openxlsx::addWorksheet(wb, "BOOT")
        openxlsx::addWorksheet(wb, "ALL_RESULTS")

        openxlsx::writeData(wb, "KS", x$ks)
        openxlsx::writeData(wb, "BOOT", x$bootstrap)
        openxlsx::writeData(wb, "ALL_RESULTS", x$all_results)

    } else if (inherits(x, "rif_compare_results")) {

        openxlsx::addWorksheet(wb, "G1_KS")
        openxlsx::addWorksheet(wb, "G1_BOOT")
        openxlsx::addWorksheet(wb, "G2_KS")
        openxlsx::addWorksheet(wb, "G2_BOOT")
        openxlsx::addWorksheet(wb, "ALL_RESULTS")

        openxlsx::writeData(wb, "G1_KS", x$group1_ks)
        openxlsx::writeData(wb, "G1_BOOT", x$group1_bootstrap)
        openxlsx::writeData(wb, "G2_KS", x$group2_ks)
        openxlsx::writeData(wb, "G2_BOOT", x$group2_bootstrap)
        openxlsx::writeData(wb, "ALL_RESULTS", x$all_results)

    } else {

        stop(
            "`x` must be an object of class ",
            "`rif_analysis`, `rif_results`, `rif_compare_results`, or ",
            "`rif_zipf_tbl`.",
            call. = FALSE
        )

    }

    openxlsx::saveWorkbook(
        wb,
        file = file,
        overwrite = overwrite
    )

    invisible(file)
}

combine_bootstrap_simulations <- function(x) {
    bootstrap <- x$fit$bootstrap
    types <- unique(as.character(x$data$type))
    types <- types[!is.na(types)]

    if (is.data.frame(bootstrap)) {
        bootstrap <- stats::setNames(list(bootstrap), types[[1]])
    }

    if (!is.list(bootstrap) || is.null(names(bootstrap))) {
        stop(
            "`x$fit$bootstrap` must be a data frame or a named list of data frames.",
            call. = FALSE
        )
    }

    dplyr::bind_rows(lapply(names(bootstrap), function(type_name) {
        simulations <- bootstrap[[type_name]]

        if (!is.data.frame(simulations)) {
            stop(
                "Each element of `x$fit$bootstrap` must be a data frame.",
                call. = FALSE
            )
        }

        dplyr::mutate(
            simulations,
            Type = type_name,
            Simulation = seq_len(nrow(simulations)),
            .before = 1
        )
    }))
}

make_unique_excel_sheet_names <- function(x) {
    x <- gsub("[\\[\\]\\*\\?/\\\\:]", "_", x)
    x <- gsub("[^A-Za-z0-9 _-]+", "_", x)
    x <- trimws(x)
    x[x == ""] <- "Sheet"
    x <- substr(x, 1, 31)

    out <- character(length(x))
    seen <- character()

    for (i in seq_along(x)) {
        candidate <- x[[i]]
        suffix <- 1

        while (candidate %in% seen) {
            tag <- paste0("_", suffix)
            candidate <- paste0(substr(x[[i]], 1, 31 - nchar(tag)), tag)
            suffix <- suffix + 1
        }

        out[[i]] <- candidate
        seen <- c(seen, candidate)
    }

    out
}
