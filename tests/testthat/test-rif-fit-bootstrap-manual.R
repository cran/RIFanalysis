test_that("manual bootstrap is reproducible and namespace-safe", {
    data("data_no_type", package = "RIFanalysis", envir = environment())
    counts <- data_no_type$data_gr1$count
    global_names <- setdiff(
        ls(envir = .GlobalEnv, all.names = TRUE),
        ".Random.seed"
    )

    first <- rif_fit_bootstrap(
        counts = counts,
        no_of_sims = 25,
        threads = 1,
        seed = 123,
        engine = "manual"
    )

    second <- rif_fit_bootstrap(
        counts = counts,
        no_of_sims = 25,
        threads = 1,
        seed = 123,
        engine = "manual"
    )

    expect_identical(first$engine, "manual")
    expect_equal(first, second)
    expect_equal(nrow(first$bootstraps), 25L)
    expect_named(first$bootstraps, c("Stat", "Xmin", "alfa", "ntail"))
    expect_true(is.finite(first$table$P_value))
    expect_gte(first$table$P_value, 0)
    expect_lte(first$table$P_value, 1)
    expect_identical(
        setdiff(ls(envir = .GlobalEnv, all.names = TRUE), ".Random.seed"),
        global_names
    )
})

test_that("manual is the default bootstrap engine", {
    default_value <- function(fun, argument) {
        eval(formals(fun)[[argument]], envir = baseenv())
    }

    expect_identical(
        default_value(rif_fit_bootstrap, "engine"),
        c("manual", "poweRlaw")
    )
    expect_identical(
        default_value(rif_fit_powerlaw, "bootstrap_engine"),
        c("manual", "poweRlaw")
    )
    expect_identical(
        default_value(rif_analysis, "bootstrap_engine"),
        c("manual", "poweRlaw")
    )
    expect_identical(
        default_value(rif_workflow_z1, "bootstrap_engine"),
        c("manual", "poweRlaw")
    )
    expect_identical(
        default_value(rif_workflow_z2, "bootstrap_engine"),
        c("manual", "poweRlaw")
    )
})

test_that("deprecated poweRlaw failures recommend the manual engine", {
    data("data_no_type", package = "RIFanalysis", envir = environment())

    expect_warning(
        expect_error(
            rif_fit_bootstrap(
                counts = data_no_type$data_gr1$count,
                no_of_sims = 2,
                threads = 1,
                seed = 123,
                engine = "poweRlaw"
            ),
            "Use `engine = \"manual\"` instead.",
            fixed = TRUE
        ),
        "deprecated and will be removed in RIFanalysis 1.0.0",
        fixed = TRUE
    )
})
