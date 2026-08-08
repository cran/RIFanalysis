as_rif_plot_data <- function(data) {
    if (inherits(data, "rif_results")) {
        data <- data$all_results
    } else if (inherits(data, "rif_compare_results")) {
        data <- data$all_results
    }

    if (!is.data.frame(data)) {
        stop(
            "`data` must be a RIF result object or a data frame.",
            call. = FALSE
        )
    }

    data
}

prepare_plot_pairwise_data <- function(
    data,
    method,
    group,
    type,
    label_col,
    source_label_col = NULL,
    target_label_col = NULL,
    factor_name_col,
    source_col,
    target_col,
    rif_col,
    rank_source_col = NULL,
    rank_target_col = NULL,
    source_name_col = NULL,
    target_name_col = NULL,
    factor_names = NULL,
    remove_self_loops = FALSE,
    empty_message = "No rows are available to build pairwise plot data."
) {
    data <- as_rif_plot_data(data)
    pair_cols <- c(source_col, target_col, rif_col)

    if (all(pair_cols %in% names(data))) {
        out <- prepare_existing_pairwise_plot_data(
            data = data,
            source_col = source_col,
            target_col = target_col,
            rif_col = rif_col,
            rank_source_col = rank_source_col,
            rank_target_col = rank_target_col,
            source_name_col = source_name_col,
            target_name_col = target_name_col,
            remove_self_loops = remove_self_loops
        )
    } else {
        out <- build_ranked_pairwise_plot_data(
            data = data,
            method = method,
            group = group,
            type = type,
            label_col = label_col,
            source_label_col = source_label_col,
            target_label_col = target_label_col,
            factor_name_col = factor_name_col,
            rif_col = rif_col,
            remove_self_loops = remove_self_loops,
            empty_message = empty_message
        )
    }

    out$nodes <- apply_pairwise_factor_names(out$nodes, factor_names)
    out
}

build_ranked_pairwise_plot_data <- function(
    data,
    method,
    group,
    type,
    label_col,
    source_label_col,
    target_label_col,
    factor_name_col,
    rif_col,
    remove_self_loops,
    empty_message
) {
    if (is.null(source_label_col)) {
        source_label_col <- label_col
    }

    if (is.null(target_label_col)) {
        target_label_col <- label_col
    }

    required_cols <- c("Rank", source_label_col, target_label_col, rif_col)
    missing_cols <- setdiff(required_cols, names(data))

    if (length(missing_cols) > 0) {
        stop(
            "These columns are missing in `data`: ",
            paste(missing_cols, collapse = ", "),
            call. = FALSE
        )
    }

    if ("Method" %in% names(data)) {
        data <- data[data$Method == method, , drop = FALSE]
    }

    if (!is.null(group)) {
        data <- data[data$Group == group, , drop = FALSE]
    }

    if (!is.null(type)) {
        data <- data[data$Type == type, , drop = FALSE]
    }

    ensure_single_pairwise_group(data = data, group = group, type = type)

    data <- data[order(data$Rank), , drop = FALSE]
    data <- data[is.finite(data[[rif_col]]), , drop = FALSE]

    if (nrow(data) == 0) {
        stop(empty_message, call. = FALSE)
    }

    source_labels <- as.character(data[[source_label_col]])
    target_labels <- as.character(data[[target_label_col]])
    ranks <- as.integer(data$Rank)
    rif_values <- as.numeric(data[[rif_col]])

    pairs <- expand.grid(
        s_index = seq_along(ranks),
        r_index = seq_along(ranks)
    )

    pairs <- pairs[ranks[pairs$r_index] >= ranks[pairs$s_index], , drop = FALSE]

    pair_data <- data.frame(
        factor_s = source_labels[pairs$s_index],
        factor_r = target_labels[pairs$r_index],
        rif_value = rif_values[pairs$r_index] / rif_values[pairs$s_index],
        rank_s = ranks[pairs$s_index],
        rank_r = ranks[pairs$r_index],
        stringsAsFactors = FALSE
    )

    factor_name <- rep(NA_character_, length(labels))

    if (!is.null(factor_name_col) && factor_name_col %in% names(data)) {
        factor_name <- as.character(data[[factor_name_col]])
        pair_data$factor_s_name <- factor_name[pairs$s_index]
        pair_data$factor_r_name <- factor_name[pairs$r_index]
    }

    nodes <- data.frame(
        name = source_labels,
        rank = ranks,
        factor_name = factor_name,
        stringsAsFactors = FALSE
    )

    if (remove_self_loops) {
        pair_data <- pair_data[pair_data$factor_s != pair_data$factor_r, , drop = FALSE]
    }

    list(
        pairs = pair_data,
        nodes = nodes,
        factor_s_levels = source_labels,
        factor_r_levels = target_labels
    )
}

prepare_existing_pairwise_plot_data <- function(
    data,
    source_col,
    target_col,
    rif_col,
    rank_source_col,
    rank_target_col,
    source_name_col,
    target_name_col,
    remove_self_loops
) {
    factor_s_levels <- levels(data[[source_col]])
    factor_r_levels <- levels(data[[target_col]])

    if (is.null(factor_s_levels)) {
        factor_s_levels <- unique(as.character(data[[source_col]]))
    }

    if (is.null(factor_r_levels)) {
        factor_r_levels <- unique(as.character(data[[target_col]]))
    }

    pair_data <- data.frame(
        factor_s = as.character(data[[source_col]]),
        factor_r = as.character(data[[target_col]]),
        rif_value = as.numeric(data[[rif_col]]),
        rank_s = NA_integer_,
        rank_r = NA_integer_,
        stringsAsFactors = FALSE
    )

    if (!is.null(rank_source_col) && rank_source_col %in% names(data)) {
        pair_data$rank_s <- as.integer(data[[rank_source_col]])
    }

    if (!is.null(rank_target_col) && rank_target_col %in% names(data)) {
        pair_data$rank_r <- as.integer(data[[rank_target_col]])
    }

    if (!is.null(source_name_col) && source_name_col %in% names(data)) {
        pair_data$factor_s_name <- as.character(data[[source_name_col]])
    }

    if (!is.null(target_name_col) && target_name_col %in% names(data)) {
        pair_data$factor_r_name <- as.character(data[[target_name_col]])
    }

    nodes <- build_pairwise_nodes(pair_data)

    if (remove_self_loops) {
        pair_data <- pair_data[pair_data$factor_s != pair_data$factor_r, , drop = FALSE]
    }

    list(
        pairs = pair_data,
        nodes = nodes,
        factor_s_levels = factor_s_levels,
        factor_r_levels = factor_r_levels
    )
}

build_pairwise_nodes <- function(pair_data) {
    from_nodes <- data.frame(
        name = pair_data$factor_s,
        rank = pair_data$rank_s,
        factor_name = NA_character_,
        stringsAsFactors = FALSE
    )

    to_nodes <- data.frame(
        name = pair_data$factor_r,
        rank = pair_data$rank_r,
        factor_name = NA_character_,
        stringsAsFactors = FALSE
    )

    if ("factor_s_name" %in% names(pair_data)) {
        from_nodes$factor_name <- pair_data$factor_s_name
    }

    if ("factor_r_name" %in% names(pair_data)) {
        to_nodes$factor_name <- pair_data$factor_r_name
    }

    nodes <- rbind(from_nodes, to_nodes)
    nodes <- nodes[!is.na(nodes$name), , drop = FALSE]

    if (nrow(nodes) == 0) {
        stop("No nodes are available to build the RIF network.", call. = FALSE)
    }

    rank_nodes <- nodes[!is.na(nodes$rank), c("name", "rank"), drop = FALSE]
    all_names <- unique(nodes$name)

    if (nrow(rank_nodes) == 0) {
        rank_by_name <- data.frame(
            name = all_names,
            rank = seq_along(all_names),
            stringsAsFactors = FALSE
        )
    } else {
        rank_by_name <- stats::aggregate(
            rank ~ name,
            data = rank_nodes,
            FUN = min
        )

        missing_names <- setdiff(all_names, rank_by_name$name)
        if (length(missing_names) > 0) {
            rank_by_name <- rbind(
                rank_by_name,
                data.frame(
                    name = missing_names,
                    rank = max(rank_by_name$rank, na.rm = TRUE) + seq_along(missing_names),
                    stringsAsFactors = FALSE
                )
            )
        }
    }

    factor_by_name <- nodes[!is.na(nodes$factor_name), c("name", "factor_name"), drop = FALSE]
    factor_by_name <- factor_by_name[!duplicated(factor_by_name$name), , drop = FALSE]

    out <- merge(rank_by_name, factor_by_name, by = "name", all.x = TRUE, sort = FALSE)
    out <- out[order(out$rank), , drop = FALSE]

    out
}

apply_pairwise_factor_names <- function(nodes, factor_names) {
    if (!is.null(factor_names)) {
        idx <- nodes$name %in% names(factor_names)
        nodes$factor_name[idx] <- unname(factor_names[nodes$name[idx]])
    }

    nodes
}

ensure_single_pairwise_group <- function(data, group, type) {
    if ("Group" %in% names(data) && is.null(group)) {
        groups <- unique(as.character(data$Group))

        if (length(groups) > 1) {
            stop(
                "`data` contains multiple groups. Use `group` to select one.",
                call. = FALSE
            )
        }
    }

    if ("Type" %in% names(data) && is.null(type)) {
        types <- unique(as.character(data$Type))

        if (length(types) > 1) {
            stop(
                "`data` contains multiple types. Use `type` to select one.",
                call. = FALSE
            )
        }
    }
}
