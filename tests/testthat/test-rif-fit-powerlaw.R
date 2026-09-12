test_that("rif_fit_powerlaw reproduces the manual group 1 reference fit", {
    data("data_no_type", package = "RIFanalysis", envir = environment())

    rif_data <- rif_prepare(
        data = data_no_type$data_gr1,
        factor_col = "factor",
        count_col = "count",
        factor_small_col = "factor_small",
        group_value = "Group 1",
        type_value = "corpus_type"
    )

    fit <- rif_fit_powerlaw(
        data = rif_data,
        no_of_sims = 25,
        threads = 1,
        seed = 123,
        bootstrap_engine = "manual"
    )

    expect_s3_class(fit, "rif_powerlaw_fit")
    expect_equal(nrow(fit$bootstrap), 25L)

    expect_equal(
        unname(unlist(fit$df_KS[c("alfa", "Xmin", "ntail", "Stat")])),
        c(2.001, 241, 7, 0.245),
        tolerance = 1e-6
    )

    boot_summary <- unname(unlist(
        fit$df_boot[c(
            "alfa", "sd_alfa", "Xmin", "sd_xmin",
            "ntail", "sd_ntail", "Stat", "sd_stat"
        )]
    ))
    expected_boot_summary <- c(
        2.350, 0.627, 295.56, 54.945, 6.56, 0.821, 0.244, 0.05
    )

    # R builds without long-double support can differ by one unit in the
    # final reported decimal for sd_alfa (0.628 instead of 0.627).
    expect_lte(abs(boot_summary[[2]] - expected_boot_summary[[2]]), 0.0011)
    expect_equal(
        boot_summary[-2],
        expected_boot_summary[-2],
        tolerance = 1e-6
    )

    expect_true(is.na(fit$df_KS$P_value))
    expect_equal(fit$df_boot$P_value, 0.52, tolerance = 1e-6)
})
