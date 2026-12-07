pairwise_setwork <- function(data, elements, sets) {

  # Prepare data ===============================================================

  df <- data %>% dplyr::select(!!!sets)
  set_names <- names(df)
  set_n <- length(set_names)
  m <- as.matrix(df) == 1

  # Transform data =============================================================

  # Nodes: set sizes
  df_nodes <- tibble::tibble(name = as.character(seq_len(set_n)),
                             label = set_names,
                             size = colSums(m))

  # Edges: pairwise intersection sizes. Empty intersections get no edge, so
  # they don't show up as a thin line and a "0" in the legend.
  pairs <- utils::combn(set_n, 2)
  df_edges <- tibble::tibble(
    from = pairs[1, ],
    to = pairs[2, ],
    size = apply(pairs, 2, function(p) sum(m[, p[1]] & m[, p[2]]))
  ) %>%
    dplyr::filter(size > 0)

  # Create graph ===============================================================

  graph <- tidygraph::tbl_graph(nodes = df_nodes, edges = df_edges)

  graph %>%
    ggraph::ggraph(layout = "linear", circular = TRUE) +
    ggplot2::scale_size(range = c(1, 14)) +
    ggraph::scale_edge_width(range = c(1, 10)) +
    ggraph::geom_edge_link(ggplot2::aes(width = size),
                           colour = "dimgrey") +
    ggraph::geom_node_point(ggplot2::aes(size = size),
                            shape = 21,
                            colour = "dimgrey",
                            fill = "white") +
    ggraph::geom_node_label(ggplot2::aes(label = label),
                            nudge_y = -.1,
                            size = 3,
                            colour = "white",
                            fill = "grey") +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme_void() +
    ggplot2::labs(size = "Set Size", edge_width = "Intersection Size") +
    ggplot2::theme(legend.position = "bottom",
                   plot.margin = ggplot2::unit(rep(10, 4), "mm")) +
    ggplot2::guides(size = ggplot2::guide_legend(title.position = "top"),
                    edge_width = ggplot2::guide_legend(title.position = "top")) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(.15, .15))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(.10, .10)))
}
