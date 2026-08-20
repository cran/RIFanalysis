test_that("plot exports default to 600 DPI", {
    default_value <- function(fun, argument) {
        eval(formals(fun)[[argument]], envir = baseenv())
    }

    expect_identical(default_value(export_rif_plots, "dpi"), 600)
    expect_identical(default_value(export_rif_visuals, "dpi"), 600)
    expect_identical(default_value(rif_workflow_z1, "plot_dpi"), 600)
    expect_identical(default_value(rif_workflow_z2, "plot_dpi"), 600)
    expect_identical(default_value(rif_workflow_z3, "plot_dpi"), 600)
})
