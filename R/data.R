#' Example RIF datasets without a type variable
#'
#' A named list with two example data frames for workflows that do not use a
#' type variable. Each data frame contains factor labels and observed counts.
#'
#' @format A list with two data frames:
#' \describe{
#'   \item{data_gr1}{Group 1 data with columns `factor`, `factor_small`, and `count`.}
#'   \item{data_gr2}{Group 2 data with columns `factor`, `factor_small`, and `count`.}
#' }
#'
#' @usage data(data_no_type)
"data_no_type"

#' Example RIF datasets with a type variable
#'
#' A named list with two example data frames for workflows that use a type
#' variable. Each data frame contains type labels, factor labels, and observed
#' counts.
#'
#' @format A list with two data frames:
#' \describe{
#'   \item{data_gr1}{Group 1 data with columns `type1`, `factor1`, `factor_small1`, and `count1`.}
#'   \item{data_gr2}{Group 2 data with columns `type2`, `factor2`, `factor_small2`, and `count2`.}
#' }
#'
#' @usage data(data_by_type)
"data_by_type"
