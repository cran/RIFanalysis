test_that("Z3 uses the same save and DPI argument names as Z1 and Z2", {
    z3_formals <- formals(rif_workflow_z3)

    expect_identical(eval(z3_formals$plot_dpi, baseenv()), 600)
    expect_identical(eval(z3_formals$save_plots, baseenv()), FALSE)
    expect_identical(eval(z3_formals$plot_formats, baseenv()), "png")
    expect_false("formats" %in% names(z3_formals))
    expect_null(eval(z3_formals$dpi, baseenv()))
    expect_null(eval(z3_formals$save, baseenv()))
})

test_that("Z3 rejects conflicting deprecated aliases", {
    expect_warning(
        expect_error(
            rif_workflow_z3(
                x = NULL,
                plot_dpi = 600,
                dpi = 300
            ),
            "must be identical",
            fixed = TRUE
        ),
        "Use `plot_dpi` instead",
        fixed = TRUE
    )

    expect_warning(
        expect_error(
            rif_workflow_z3(
                x = NULL,
                save_plots = TRUE,
                save = FALSE
            ),
            "must be identical",
            fixed = TRUE
        ),
        "Use `save_plots` instead",
        fixed = TRUE
    )
})
