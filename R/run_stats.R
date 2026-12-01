# ==============================================================================
# Pathfinding Visualizer (Pure R Shiny): Run Statistics & Comparison Store
# Computes telemetry, layout fingerprinting, and HTML summaries directly in R.
# ==============================================================================

pv_algo_labels <- function(algorithm, heuristic = "") {
  if (exists("pv_get_algorithm_meta")) {
    m <- pv_get_algorithm_meta(algorithm, heuristic)
    return(list(label = m$name, short = m$short, meta = m))
  }
  if (identical(algorithm, "bfs")) return(list(label = "Breadth-first Search", short = "BFS", meta = NULL))
  if (identical(algorithm, "dfs")) return(list(label = "Depth-first Search", short = "DFS", meta = NULL))
  if (identical(algorithm, "dijkstra")) return(list(label = "Dijkstra's Algorithm", short = "Dijkstra", meta = NULL))
  if (identical(algorithm, "astar")) return(list(label = "A* Search", short = "A*", meta = NULL))
  if (identical(algorithm, "greedy")) return(list(label = "Greedy Best-first Search", short = "Greedy", meta = NULL))
  if (identical(algorithm, "CLA")) {
    if (identical(heuristic, "extraPoweredManhattanDistance")) {
      return(list(label = "Convergent Swarm", short = "Convergent Swarm", meta = NULL))
    }
    return(list(label = "Swarm Algorithm", short = "Swarm", meta = NULL))
  }
  if (identical(algorithm, "bidirectional")) return(list(label = "Bidirectional Swarm", short = "Bidirectional", meta = NULL))
  list(label = as.character(algorithm), short = as.character(algorithm), meta = NULL)
}

pv_fmt_num <- function(v) {
  if (is.null(v) || length(v) == 0L || is.na(v) || !is.finite(v)) return("&mdash;")
  if (abs(v - round(v)) < 1e-9) return(as.character(round(v)))
  sprintf("%.1f", v)
}

pv_fmt_time <- function(ms) {
  if (is.null(ms) || length(ms) == 0L || is.na(ms) || !is.finite(ms)) return("&mdash;")
  if (ms >= 100) return(sprintf("%.0f ms", ms))
  if (ms >= 10) return(sprintf("%.1f ms", ms))
  sprintf("%.2f ms", ms)
}

pv_html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

pv_parse_id_list <- function(vec, str_val = NULL) {
  if (!is.null(str_val) && length(str_val) == 1L) {
    if (!nzchar(str_val)) return(character(0))
    return(strsplit(str_val, ",", fixed = TRUE)[[1]])
  }
  if (is.null(vec) || length(vec) == 0L) return(character(0))
  out <- as.character(unlist(vec))
  out[nzchar(out)]
}

pv_layout_signature <- function(req, walls = NULL) {
  if (is.null(walls)) walls <- pv_parse_id_list(req$walls, req$walls_str)
  walls <- sort(walls)
  paste(req$start, req$target, paste(walls, collapse = ","), sep = "|")
}

pv_build_stats_payload <- function(store) {
  if (is.null(store$last_key) || is.null(store$rows[[store$last_key]])) {
    return(list(
      has_current = FALSE,
      current_success = FALSE,
      summary_html = "No runs yet",
      table_html = '<div class="runStats-empty">Run an algorithm to compare its stats.</div>'
    ))
  }

  cur <- store$rows[[store$last_key]]
  metric_span <- function(lbl, val) {
    paste0('<span class="runStats-metric">', lbl, ' <b>', val, '</b></span>')
  }
  path_str <- if (!isTRUE(cur$success) || is.null(cur$path) || is.na(cur$path)) "No path" else as.character(cur$path)
  summary_parts <- c(
    paste0('<span class="runStats-name">', pv_html_escape(cur$short), '</span>'),
    metric_span("Nodes", cur$nodes),
    metric_span("Path", path_str),
    metric_span("Cost", pv_fmt_num(cur$cost)),
    metric_span("Time", pv_fmt_time(cur$time))
  )
  summary_html <- paste(summary_parts, collapse = '<span class="runStats-sep">&middot;</span>')

  row_list <- unname(store$rows)
  ord <- order(
    vapply(row_list, function(r) if (r$success) 0L else 1L, integer(1)),
    vapply(row_list, function(r) as.integer(r$nodes), integer(1)),
    vapply(row_list, function(r) r$label, character(1))
  )
  row_list <- row_list[ord]

  succ_nodes <- vapply(row_list[vapply(row_list, function(r) isTRUE(r$success), logical(1))],
                       function(r) as.integer(r$nodes), integer(1))
  best_nodes <- if (length(succ_nodes) > 0L) min(succ_nodes) else NA_integer_

  tr_html <- vapply(row_list, function(r) {
    classes <- character(0)
    if (identical(r$key, store$last_key)) classes <- c(classes, "is-current")
    if (isTRUE(r$success) && !is.na(best_nodes) && r$nodes == best_nodes) classes <- c(classes, "is-best")
    if (!isTRUE(r$success)) classes <- c(classes, "is-failed")
    runs_badge <- if (r$runs > 1L) paste0('<span class="runStats-runs">&times;', r$runs, '</span>') else ""
    p_str <- if (!isTRUE(r$success) || is.null(r$path) || is.na(r$path)) "No path" else as.character(r$path)

    tip_parts <- c(r$label)
    if (!is.null(r$optimality_note) && nzchar(r$optimality_note)) tip_parts <- c(tip_parts, r$optimality_note)
    if (!is.null(r$discovered) && !is.null(r$expanded)) {
      tip_parts <- c(tip_parts, sprintf(
        "Discovered: %d | Visited: %d | Expanded: %d | Peak frontier: %d | Remaining: %d",
        r$discovered, r$nodes, r$expanded,
        if (!is.null(r$peak_frontier)) r$peak_frontier else 0L,
        if (!is.null(r$frontier_remaining)) r$frontier_remaining else 0L
      ))
    }
    tip_attr <- pv_html_escape(paste(tip_parts, collapse = " — "))

    paste0(
      '<tr class="', paste(classes, collapse = " "), '" title="', tip_attr, '">',
      '<td class="runStats-algo">', pv_html_escape(r$label), runs_badge, '</td>',
      '<td>', r$nodes, '</td>',
      '<td>', p_str, '</td>',
      '<td>', pv_fmt_num(r$cost), '</td>',
      '<td>', pv_fmt_time(r$time), '</td>',
      '</tr>'
    )
  }, character(1))

  table_html <- paste0(
    '<table class="runStats-table"><thead><tr>',
    '<th>Algorithm</th>',
    '<th title="Unique nodes visited (hover row for discovered, expanded, peak frontier)">Nodes</th>',
    '<th title="Steps along the path that was found">Path</th>',
    '<th title="Actual traversal cost (turn costs) for weighted algorithms">Cost</th>',
    '<th title="Pure R solver execution time, animation excluded">Time</th>',
    '</tr></thead><tbody>',
    paste(tr_html, collapse = ""),
    '</tbody></table>'
  )

  list(
    has_current = TRUE,
    current_success = isTRUE(cur$success),
    summary_html = summary_html,
    table_html = table_html
  )
}
