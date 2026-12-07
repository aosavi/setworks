waterfall_setwork <- function(data, elements, sets, intersect_min = 1) {

  # Prepare data ===============================================================

  df <- data %>% dplyr::select(!!!sets)
  set_names <- names(df)
  set_n <- ncol(df)
  m <- as.matrix(df) == 1

  # Transform data =============================================================

  # All combinations of sets (singletons, pairs, triples, ...), in order of
  # size. Node names are the set numbers, e.g. "1 3 4".
  combs <- unlist(lapply(seq_len(set_n), function(k) {
    asplit(utils::combn(set_n, k), 2)
  }), recursive = FALSE)
  combs <- lapply(combs, as.integer)

  sizes <- vapply(combs, function(x) {
    sum(rowSums(m[, x, drop = FALSE]) == length(x))
  }, numeric(1))

  # Keep intersections >= intersect_min (and always keep full sets)
  keep <- lengths(combs) == 1 | sizes >= intersect_min
  combs <- combs[keep]

  df_nodes <- tibble::tibble(
    name = vapply(combs, paste, character(1), collapse = " "),
    size = sizes[keep]
  )

  # Edges: from each combination to every combination with one more set
  # that contains it
  df_edges <- which(outer(seq_along(combs), seq_along(combs),
                          Vectorize(function(i, j) {
                            length(combs[[j]]) == length(combs[[i]]) + 1 &&
                              all(combs[[i]] %in% combs[[j]])
                          })),
                    arr.ind = TRUE)
  df_edges <- tibble::tibble(from = df_edges[, 1], to = df_edges[, 2]) %>%
    dplyr::arrange(from, to) %>%
    dplyr::mutate(size = df_nodes$size[to])

  # Create graph ===============================================================

  graph <- tidygraph::tbl_graph(nodes = df_nodes, edges = df_edges)

  layout <- ggraph::create_layout(graph,
                                  layout = "igraph",
                                  algorithm = "sugiyama")

  # Legend keys for the numbered sets, e.g. "1  Espresso"
  set_keys <- factor(paste0(seq_len(set_n), "  ", set_names),
                     levels = paste0(seq_len(set_n), "  ", set_names))
  df_keys <- tibble::tibble(x = layout$x[1], y = layout$y[1], key = set_keys)

  layout %>% ggraph::ggraph() +
    ggplot2::geom_point(data = df_keys,
                        ggplot2::aes(x = x, y = y, shape = key),
                        alpha = 0, inherit.aes = FALSE,
                        key_glyph = ggplot2::draw_key_blank) +
    ggplot2::scale_shape_manual(values = rep(1, set_n)) +
    ggplot2::scale_size(range = c(1, 14),
                        breaks = c(5, 10, 50, 100)) +
    ggraph::scale_edge_width(range = c(1, 10)) +
    ggraph::geom_edge_link(ggplot2::aes(width = size),
                           colour = "dimgrey") +
    ggraph::geom_node_point(ggplot2::aes(size = size),
                            shape = 21,
                            colour = "dimgrey",
                            fill = "white") +
    ggraph::geom_node_label(ggplot2::aes(label = name),
                            nudge_y = -.3,
                            size = 3,
                            colour = "white",
                            fill = "grey") +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme_void() +
    ggplot2::labs(size = "Set/Intersection Size", edge_width = "Overlap Size",
                  shape = "Sets") +
    ggplot2::theme(legend.position = "bottom",
                   legend.key.width = ggplot2::unit(2, "mm"),
                   plot.margin = ggplot2::unit(rep(5, 4), "mm")) +
    ggplot2::guides(shape = ggplot2::guide_legend(title.position = "top",
                                                  position = "right",
                                                  ncol = 1, order = 1),
                    size = ggplot2::guide_legend(title.position = "top",
                                                 order = 2),
                    edge_width = ggplot2::guide_legend(title.position = "top",
                                                       order = 3)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(.075, .075))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(.10, .10)))
}
