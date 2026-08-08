#' Bootstrap estimates for discrete power-law model
#'
#' Estimates bootstrap summaries for a discrete power-law model.
#'
#' @param counts Numeric vector of count values.
#' @param model Optional fitted `poweRlaw::displ` model.
#' @param no_of_sims Number of bootstrap simulations.
#' @param threads Number of threads.
#' @param seed Random seed.
#' @param engine Bootstrap engine. Options are `"manual"` and `"poweRlaw"`.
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
    engine = c("poweRlaw", "manual")
) {
    engine <- match.arg(engine)

    counts <- as.numeric(counts)
    counts <- counts[is.finite(counts) & counts > 0]

    if (length(counts) < 2) {
        stop("At least two positive count values are required.", call. = FALSE)
    }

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
        if (is.null(model)) {
            model <- poweRlaw::displ$new(counts)
            est <- poweRlaw::estimate_xmin(model)
            model$setXmin(est$xmin)
            model$setPars(est$pars)
        }

        # NOTA: poweRlaw::bootstrap_p() usa parallel::clusterExport() para
        # enviar 'estimate_xmin' y 'dist_rand' a los nodos del cluster.
        # En versiones actuales de poweRlaw (>= 0.70.0) ambas funciones ya
        # estan exportadas por el paquete, por lo que clusterExport() las
        # encuentra directamente en el search path (via library(poweRlaw))
        # sin necesidad de copiarlas al entorno global del usuario. El
        # workaround que asignaba/removia objetos en .GlobalEnv se elimino
        # porque esta prohibido por las politicas de CRAN.
        bs <- poweRlaw::bootstrap_p(
            model,
            no_of_sims = no_of_sims,
            threads = threads,
            seed = seed
        )

        boot_results <- as.data.frame(bs$bootstraps)
        names(boot_results) <- c("Stat", "Xmin", "alfa", "ntail")

        p_value <- round(bs$p, 3)
    } else {
        set.seed(seed)

        boot_results <- replicate(
            no_of_sims,
            {
                sample_counts <- sample(
                    counts,
                    size = length(counts),
                    replace = TRUE
                )

                tryCatch(
                    {
                        m <- poweRlaw::displ$new(sample_counts)
                        est <- poweRlaw::estimate_xmin(m)

                        c(
                            Stat  = est$gof,
                            Xmin  = est$xmin,
                            alfa  = est$pars,
                            ntail = est$ntail
                        )
                    },
                    error = function(e) {
                        c(
                            Stat  = NA_real_,
                            Xmin  = NA_real_,
                            alfa  = NA_real_,
                            ntail = NA_real_
                        )
                    }
                )
            }
        )

        boot_results <- as.data.frame(t(boot_results))

        p_value <- NA_real_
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
