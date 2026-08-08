#' Fit discrete power-law model using MLE-KS
#'
#' Fits a discrete power-law model and returns MLE-KS summary statistics.
#'
#' @param counts Numeric vector of count values.
#'
#' @return A list with model, estimate, and summary table.
#'
#' @export
rif_fit_mle_ks <- function(counts) {

  counts <- as.numeric(counts)
  counts <- counts[is.finite(counts) & counts > 0]

  if (length(counts) < 2) {
    stop("At least two positive count values are required.", call. = FALSE)
  }

  model <- poweRlaw::displ$new(counts)

  estimate <- poweRlaw::estimate_xmin(model)

  model$setXmin(estimate$xmin)
  model$setPars(estimate$pars)

  df_ks <- data.frame(
    Method   = "MLE-KS",
    alfa     = round(estimate$pars, 3),
    sd_alfa  = NA_real_,
    Xmin     = round(estimate$xmin, 3),
    sd_xmin  = NA_real_,
    ntail    = round(estimate$ntail, 3),
    sd_ntail = NA_real_,
    Stat     = round(estimate$gof, 3),
    sd_stat  = NA_real_,
    P_value  = NA_real_
  )

  list(
    model = model,
    estimate = estimate,
    table = df_ks
  )
}
