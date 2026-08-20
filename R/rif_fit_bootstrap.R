#' Bootstrap estimates for discrete power-law model
#'
#' Estimates bootstrap summaries for a discrete power-law model.
#'
#' @param counts Numeric vector of count values.
#' @param model Optional fitted `poweRlaw::displ` model.
#' @param no_of_sims Number of bootstrap simulations.
#' @param threads Number of threads.
#' @param seed Random seed.
#' @param engine Bootstrap engine. `"manual"` is the recommended default.
#' `"poweRlaw"` is deprecated and will be removed in version 1.0.0 because
#' `poweRlaw::bootstrap_p()` can fail in clean package sessions.
#'
#' @return A list with bootstrap table and raw bootstrap results.
#'
#' @export
rif_fit_bootstrap <- function(
    counts,
    model = NULL,
    no_of_sims = 1000,
    threads = 1,
    seed = 123,
    engine = c("manual", "poweRlaw")
) {
    engine <- match.arg(engine)

    counts <- as.numeric(counts)
    counts <- counts[is.finite(counts) & counts > 0]

    if (length(counts) < 2) {
        stop("At least two positive count values are required.", call. = FALSE)
    }

    checkmate::assert_count(no_of_sims, positive = TRUE)
    checkmate::assert_count(threads, positive = TRUE)
    checkmate::assert_int(seed)

    finite_mean <- function(x) {
        x <- x[is.finite(x)]
        if (length(x) == 0) {
            return(NA_real_)
        }
        mean(x, na.rm = TRUE)
    }

    finite_sd <- function(x) {
        x <- x[is.finite(x)]
        if (length(x) <= 1) {
            return(NA_real_)
        }
        sd(x, na.rm = TRUE)
    }

    if (engine == "poweRlaw") {
        warning(
            "`engine = \"poweRlaw\"` is deprecated and will be removed in ",
            "RIFanalysis 1.0.0. Use `engine = \"manual\"` instead.",
            call. = FALSE
        )

        if (is.null(model)) {
            model <- poweRlaw::displ$new(counts)
            est <- poweRlaw::estimate_xmin(model)
            model$setXmin(est$xmin)
            model$setPars(est$pars)
        }

        # Keep this branch temporarily for backward compatibility. It is not
        # made to work by attaching poweRlaw or copying helper functions into
        # .GlobalEnv because packages must not alter the user's workspace.
        bs <- tryCatch(
            poweRlaw::bootstrap_p(
                model,
                no_of_sims = no_of_sims,
                threads = threads,
                seed = seed
            ),
            error = function(e) {
                stop(
                    "The deprecated poweRlaw bootstrap engine failed: ",
                    conditionMessage(e),
                    ". Use `engine = \"manual\"` instead.",
                    call. = FALSE
                )
            }
        )

        boot_results <- as.data.frame(bs$bootstraps)
        names(boot_results) <- c("Stat", "Xmin", "alfa", "ntail")

        p_value <- round(bs$p, 3)
    } else {
        manual <- rif_manual_powerlaw_bootstrap(
            counts = counts,
            model = model,
            no_of_sims = no_of_sims,
            threads = threads,
            seed = seed
        )

        boot_results <- manual$bootstraps
        p_value <- round(manual$p, 3)
    }

    df_boot <- data.frame(
        Method   = "Bootstrapping",
        alfa     = round(finite_mean(boot_results$alfa), 3),
        sd_alfa  = round(finite_sd(boot_results$alfa), 3),
        Xmin     = round(finite_mean(boot_results$Xmin), 3),
        sd_xmin  = round(finite_sd(boot_results$Xmin), 3),
        ntail    = round(finite_mean(boot_results$ntail), 3),
        sd_ntail = round(finite_sd(boot_results$ntail), 3),
        Stat     = round(finite_mean(boot_results$Stat), 3),
        sd_stat  = round(finite_sd(boot_results$Stat), 3),
        P_value  = p_value
    )

    list(
        bootstraps = boot_results,
        table = df_boot,
        engine = engine
    )
}

rif_manual_powerlaw_bootstrap <- function(
    counts,
    model = NULL,
    no_of_sims,
    threads,
    seed
) {
    estimate_start <- proc.time()[["elapsed"]]

    if (is.null(model)) {
        model <- poweRlaw::displ$new(counts)
        estimate <- poweRlaw::estimate_xmin(model)
        model$setXmin(estimate$xmin)
        model$setPars(estimate$pars)
    } else {
        estimate <- poweRlaw::estimate_xmin(model)

        if (is.null(model$getXmin()) || is.null(model$getPars())) {
            model$setXmin(estimate$xmin)
            model$setPars(estimate$pars)
        }
    }

    estimate_elapsed <- proc.time()[["elapsed"]] - estimate_start
    expected_seconds <- estimate_elapsed * no_of_sims / threads

    message(
        "Expected total run time for ",
        no_of_sims,
        " sims, using ",
        threads,
        " threads is ",
        signif(expected_seconds, 3),
        " seconds."
    )

    observed_ks <- unname(as.numeric(estimate$gof))
    xmin <- unname(as.numeric(model$getXmin()))
    lower_counts <- counts[counts < xmin]
    tail_probability <- mean(counts >= xmin)

    simulate_once <- function(i, fitted_model, lower, n, tail_probability) {
        tryCatch(
            {
                lower_n <- sum(stats::runif(n) > tail_probability)
                simulated <- c(
                    if (lower_n > 0L) {
                        sample(lower, lower_n, replace = TRUE)
                    } else {
                        numeric()
                    },
                    poweRlaw::dist_rand(fitted_model, n - lower_n)
                )

                simulated_model <- poweRlaw::displ$new(simulated)
                simulated_estimate <- suppressMessages(
                    poweRlaw::estimate_xmin(simulated_model)
                )

                c(
                    Stat = simulated_estimate$gof,
                    Xmin = simulated_estimate$xmin,
                    alfa = simulated_estimate$pars,
                    ntail = simulated_estimate$ntail
                )
            },
            error = function(e) {
                c(Stat = NA_real_, Xmin = NA_real_, alfa = NA_real_, ntail = NA_real_)
            }
        )
    }

    if (threads == 1L) {
        old_rng_kind <- RNGkind()
        old_seed_exists <- exists(
            ".Random.seed",
            envir = .GlobalEnv,
            inherits = FALSE
        )
        if (old_seed_exists) {
            old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        }

        on.exit(
            {
                do.call(RNGkind, as.list(old_rng_kind))
                if (old_seed_exists) {
                    assign(".Random.seed", old_seed, envir = .GlobalEnv)
                } else if (exists(
                    ".Random.seed",
                    envir = .GlobalEnv,
                    inherits = FALSE
                )) {
                    rm(".Random.seed", envir = .GlobalEnv)
                }
            },
            add = TRUE
        )

        RNGkind("L'Ecuyer-CMRG")
        set.seed(seed)
        simulations <- lapply(
            seq_len(no_of_sims),
            simulate_once,
            fitted_model = model,
            lower = lower_counts,
            n = length(counts),
            tail_probability = tail_probability
        )
    } else {
        cluster <- parallel::makeCluster(threads)
        on.exit(parallel::stopCluster(cluster), add = TRUE)
        parallel::clusterSetRNGStream(cluster, seed)

        simulations <- parallel::parLapply(
            cluster,
            seq_len(no_of_sims),
            simulate_once,
            fitted_model = model,
            lower = lower_counts,
            n = length(counts),
            tail_probability = tail_probability
        )
    }

    bootstraps <- as.data.frame(do.call(rbind, simulations))
    valid_stat <- is.finite(bootstraps$Stat)

    list(
        bootstraps = bootstraps,
        p = sum(bootstraps$Stat[valid_stat] >= observed_ks) / no_of_sims
    )
}
