make_test_rif_analysis <- function(multiple_types = FALSE) {
    types <- if (multiple_types) c("Type A", "Type B") else "Type A"
    data <- data.frame(
        factor = paste0("factor_", seq_along(types)),
        count = seq_along(types) + 1,
        type = types
    )

    bootstrap <- if (multiple_types) {
        list(
            `Type A` = data.frame(Stat = c(0.1, 0.2), alfa = c(2.1, 2.2)),
            `Type B` = data.frame(Stat = 0.3, alfa = 2.3)
        )
    } else {
        data.frame(Stat = c(0.1, 0.2), alfa = c(2.1, 2.2))
    }

    out <- list(
        data = data,
        fit = list(bootstrap = bootstrap),
        tables = list(
            ks = data.frame(Type = types, Method = "MLE"),
            bootstrap = data.frame(Type = types, Method = "Bootstrapping"),
            ks_boot = data.frame(
                Type = rep(types, each = 2),
                Method = rep(c("MLE", "Bootstrapping"), length(types))
            )
        )
    )
    class(out) <- "rif_analysis"
    out
}

test_that("export_rif_excel exports a complete single-type analysis", {
    file <- tempfile(fileext = ".xlsx")
    analysis <- make_test_rif_analysis()

    expect_identical(export_rif_excel(analysis, file), file)
    expect_identical(
        openxlsx::getSheetNames(file),
        c("DATA", "KS", "BOOTSTRAP", "KS_BOOT", "BOOT_SIMULATIONS")
    )

    simulations <- openxlsx::read.xlsx(file, sheet = "BOOT_SIMULATIONS")
    expect_identical(simulations$Type, rep("Type A", 2))
    expect_equal(simulations$Simulation, 1:2)
    expect_equal(simulations$Stat, c(0.1, 0.2))
})

test_that("export_rif_excel combines bootstrap simulations by type", {
    file <- tempfile(fileext = ".xlsx")
    analysis <- make_test_rif_analysis(multiple_types = TRUE)

    export_rif_excel(analysis, file)
    simulations <- openxlsx::read.xlsx(file, sheet = "BOOT_SIMULATIONS")

    expect_identical(simulations$Type, c("Type A", "Type A", "Type B"))
    expect_equal(simulations$Simulation, c(1, 2, 1))
    expect_equal(simulations$Stat, c(0.1, 0.2, 0.3))
})
