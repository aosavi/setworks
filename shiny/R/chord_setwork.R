chord_setwork <- function(data, elements, sets, label_size = 2) {

  # Prepare data ===============================================================

  df <- data %>%
    dplyr::select(name = !!elements, !!!sets) %>%
    dplyr::mutate(name = as.character(name))
  set_names <- colnames(df)[-1]

  # Transform data =============================================================

  # Memberships: one row per element-in-set, i.e. one leaf on the circle.
  # Nodes get integer ids, so element names that coincide with set names (e.g.
  # the drink "Espresso" in the set "Espresso") can't collide.
  members <- df %>%
    tidyr::pivot_longer(-name, names_to = "set") %>%
    dplyr::filter(value == 1) %>%
    dplyr::select(label = name, set) %>%
    dplyr::mutate(set = factor(set, levels = set_names)) %>%
    dplyr::arrange(set, label)

  n_sets <- length(set_names)
  n_members <- nrow(members)

  # Nodes: root (1), sets (2 .. n_sets + 1), memberships (leaves)
  df_nodes <- tibble::tibble(
    id = seq_len(1 + n_sets + n_members),
    label = c("", set_names, members$label),
    set = factor(c(NA, set_names, as.character(members$set)),
                 levels = set_names),
    type = c("root", rep("set", n_sets), rep("member", n_members))
  )

  # Hierarchy edges: root -> set -> membership
  member_ids <- 1 + n_sets + seq_len(n_members)
  df_edges <- tibble::tibble(
    from = c(rep(1L, n_sets), 1L + as.integer(members$set)),
    to = c(1L + seq_len(n_sets), member_ids)
  )

  # Connections: the same element in two different sets
  member_nodes <- tibble::tibble(id = member_ids,
                                 label = members$label,
                                 set = members$set)
  df_connect <- member_nodes %>%
    dplyr::inner_join(member_nodes, by = "label",
                      suffix = c("_from", "_to"),
                      relationship = "many-to-many") %>%
    dplyr::filter(as.integer(set_from) < as.integer(set_to)) %>%
    dplyr::mutate(intersection = factor(
      paste(set_from, set_to, sep = " & "),
      levels = utils::combn(set_names, 2, paste, collapse = " & ")
    ))

  # Create graph ===============================================================

  graph <- tidygraph::tbl_graph(nodes = df_nodes, edges = df_edges)
  layout <- ggraph::create_layout(graph, layout = "dendrogram",
                                  circular = TRUE)

  # Label placement: radial text, flipped on the left half so it reads
  # left-to-right, and justified away from the circle.
  layout <- layout %>%
    dplyr::mutate(
      angle = atan2(y, x) * 180 / pi,
      flip = abs(angle) > 90,
      label_angle = ifelse(flip, angle + 180, angle),
      label_hjust = ifelse(flip, 1, 0)
    )

  # Long labels extend past the circle. Reserve room for them in absolute
  # units (text size is absolute too), and don't clip, so exported figures
  # never crop the labels (github issue: cropped chord diagram in PDF).
  label_mm <- max(nchar(members$label), 0) * label_size * 0.5 + 2

  p <- ggraph::ggraph(layout)

  if (nrow(df_connect) > 0) {
    p <- p +
      ggraph::geom_conn_bundle(
        data = ggraph::get_con(from = df_connect$id_from,
                               to = df_connect$id_to,
                               intersection = df_connect$intersection),
        ggplot2::aes(colour = intersection),
        alpha = .3,
        width = 1,
        tension = .8
      ) +
      ggraph::scale_edge_colour_discrete(drop = TRUE)
  }

  p +
    ggraph::geom_node_point(
      ggplot2::aes(x = x, y = y, colour = set, filter = type == "member"),
      size = 2
    ) +
    ggraph::geom_node_text(
      ggplot2::aes(x = x * 1.04, y = y * 1.04,
                   label = label, angle = label_angle, hjust = label_hjust,
                   colour = set, filter = type == "member"),
      size = label_size,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_discrete() +
    ggplot2::coord_fixed(xlim = c(-1.05, 1.05), ylim = c(-1.05, 1.05),
                         expand = FALSE, clip = "off") +
    ggplot2::theme_void() +
    ggplot2::labs(colour = "Set", edge_colour = "Intersection") +
    ggplot2::guides(
      colour = ggplot2::guide_legend(title.position = "top", nrow = 2,
                                     order = 1),
      edge_colour = ggplot2::guide_legend(title.position = "top", ncol = 2,
                                          override.aes = list(alpha = 1),
                                          order = 2)
    ) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.box.just = "left",
      legend.box.spacing = ggplot2::unit(label_mm, "mm"),
      plot.margin = ggplot2::unit(c(label_mm, label_mm, 2, label_mm), "mm")
    )
}
