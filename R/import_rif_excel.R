#' Import RIF results from Excel
#'
#' Imports RIF computation results, comparative RIF results, or Zipf tables from
#' an Excel workbook created with `export_rif_excel()`.
#'
#' @param file Input Excel file path.
#'
#' @return An object of class `rif_results`, `rif_compare_results`, or
#' `rif_zipf_tbl`.
#'
#' @export
import_rif_excel <- function(file) {
    if (!file.exists(file)) {
        stop("`file` does not exist.", call. = FALSE)
    }

    sheets <- openxlsx::getSheetNames(file)

    rif_results_sheets <- c("KS", "BOOT", "ALL_RESULTS")
    rif_compare_sheets <- c(
        "G1_KS",
        "G1_BOOT",
        "G2_KS",
        "G2_BOOT",
        "ALL_RESULTS"
    )
    rif_zipf_all_sheet <- "ZIPF_ALL"

    if (all(rif_compare_sheets %in% sheets)) {
        out <- list(
            group1_ks = openxlsx::read.xlsx(file, sheet = "G1_KS"),
            group1_bootstrap = openxlsx::read.xlsx(file, sheet = "G1_BOOT"),
            group2_ks = openxlsx::read.xlsx(file, sheet = "G2_KS"),
            group2_bootstrap = openxlsx::read.xlsx(file, sheet = "G2_BOOT"),
            all_results = openxlsx::read.xlsx(file, sheet = "ALL_RESULTS")
        )

        class(out) <- "rif_compare_results"

        return(out)
    }

    if (all(rif_results_sheets %in% sheets)) {
        out <- list(
            ks = openxlsx::read.xlsx(file, sheet = "KS"),
            bootstrap = openxlsx::read.xlsx(file, sheet = "BOOT"),
            all_results = openxlsx::read.xlsx(file, sheet = "ALL_RESULTS")
        )

        class(out) <- "rif_results"

        return(out)
    }

    if (rif_zipf_all_sheet %in% sheets) {
        out <- openxlsx::read.xlsx(file, sheet = rif_zipf_all_sheet)

        class(out) <- c("rif_zipf_tbl", class(out))

        return(out)
    }

    stop(
        "The Excel file must contain either the RIF result sheets: ",
        paste(rif_results_sheets, collapse = ", "),
        "; or the comparative RIF result sheets: ",
        paste(rif_compare_sheets, collapse = ", "),
        "; or the Zipf result sheet: ",
        rif_zipf_all_sheet,
        ".",
        call. = FALSE
    )
}
