rif_category <- function(x) {
    dplyr::case_when(
        x == 1 ~ "Stable",
        x > 1 & x <= 3 ~ "Moderate",
        x > 3 & x <= 6 ~ "Significant",
        x > 6 & x <= 9 ~ "Critical",
        x > 9 ~ "Dominant",
        TRUE ~ NA_character_
    )
}

rif_category_levels <- function() {
    c(
        "Stable",
        "Moderate",
        "Significant",
        "Critical",
        "Dominant"
    )
}

rif_category_palette <- function() {
    c(
        "Stable"      = "#BFDCEB",
        "Moderate"    = "#6BAED6",
        "Significant" = "#FDBE85",
        "Critical"    = "#F16913",
        "Dominant"    = "#D7301F"
    )
}

rif_category_labels <- function() {
    c(
        "Stable"      = "1.Stable = 1",
        "Moderate"    = "2.Moderate (1-3]",
        "Significant" = "3.Significant (3-6]",
        "Critical"    = "4.Critical (6-9]",
        "Dominant"    = "5.Dominant >9"
    )
}

rif_category_legend_palette <- function() {
    stats::setNames(
        unname(rif_category_palette()),
        unname(rif_category_labels())
    )
}

scale_fill_rif_category <- function(name = "RIF Category", drop = FALSE, ...) {
    ggplot2::scale_fill_manual(
        values = rif_category_palette(),
        labels = rif_category_labels(),
        name = name,
        drop = drop,
        ...
    )
}

scale_edge_color_rif_category <- function(drop = FALSE, ...) {
    ggraph::scale_edge_color_manual(
        values = rif_category_palette(),
        drop = drop,
        ...
    )
}
