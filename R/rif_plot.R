#' Create a RIF plot object
#'
#' Creates a lightweight plot specification that can be extended by RIF plotting
#' layers. This object stores the input data and selection context, but does not
#' draw a plot by itself.
#'
#' @param data An object accepted by RIF plot functions, such as `rif_results`,
#' `rif_compare_results`, `rif_result_tbl`, or a data frame.
#' @param method Estimation method. Options are `"MLE-KS"` and
#' `"Bootstrapping"`.
#' @param group Optional group value used by later plot layers.
#' @param type Optional type value used by later plot layers.
#'
#' @return An object of class `rif_plot`.
#'
#' @export
rif_plot <- function(
    data,
    method = c("MLE-KS", "Bootstrapping"),
    group = NULL,
    type = NULL
) {
    method <- match.arg(method)

    as_rif_plot_data(data)

    out <- list(
        data = data,
        method = method,
        group = group,
        type = type,
        labels = list(),
        legend = list(),
        layers = list(),
        theme = list()
    )

    class(out) <- "rif_plot"

    out
}

is_rif_plot <- function(x) {
    inherits(x, "rif_plot")
}
