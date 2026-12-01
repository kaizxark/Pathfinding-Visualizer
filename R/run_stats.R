# ==============================================================================
# Pathfinding Visualizer (Pure R Shiny): Run Statistics & Comparison Store
# Computes telemetry, layout fingerprinting, and HTML summaries directly in R.
# ==============================================================================

pv_algo_labels <- function(algorithm, heuristic = "") {
  if (identical(algorithm, "bfs")) return(list(label = "Breadth-first Search", short = "BFS"))
  if (identical(algorithm, "dfs")) return(list(label = "Depth-first Search", short = "DFS"))
  if (identical(algorithm, "dijkstra")) return(list(label = "Dijkstra's Algorithm", short = "Dijkstra"))
  if (identical(algorithm, "astar")) return(list(label = "A* Search", short = "A*"))
  if (identical(algorithm, "greedy")) return(list(label = "Greedy Best-first Search", short = "Greedy"))
  if (identical(algorithm, "CLA")) {
    if (identical(heuristic, "extraPoweredManhattanDistance")) {
      return(list(label = "Convergent Swarm", short = "Convergent Swarm"))
    }
    return(list(label = "Swarm Algorithm", short = "Swarm"))
  }
  if (identical(algorithm, "bidirectional")) return(list(label = "Bidirectional Swarm", short = "Bidirectional"))
  list(label = as.character(algorithm), short = as.character(algorithm))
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

pv_layout_signature <- function(req, walls = NULL, weights = NULL) {
  if (is.null(walls)) walls <- pv_parse_id_list(req$walls, req$walls_str)
  if (is.null(weights)) weights <- pv_parse_id_list(req$weights, req$weights_str)
  walls <- sort(walls)
  weights <- sort(weights)
  obj <- if (!is.null(req$object) && nzchar(req$object)) req$object else "-"
  paste(req$start, req$target, obj, paste(walls, collapse = ","), paste(weights, collapse = ","), sep = "|")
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
  path_str <- if (is.null(cur$path) || is.na(cur$path)) "&mdash;" else as.character(cur$path)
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
    p_str <- if (is.null(r$path) || is.na(r$path)) "&mdash;" else as.character(r$path)
    paste0(
      '<tr class="', paste(classes, collapse = " "), '">',
      '<td class="runStats-algo" title="', pv_html_escape(r$label), '">', pv_html_escape(r$label), runs_badge, '</td>',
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
    '<th title="Unique nodes visited">Nodes</th>',
    '<th title="Steps along the path that was found">Path</th>',
    '<th title="Weighted path cost (weights + turns), shown when the algorithm tracks one">Cost</th>',
    '<th title="Algorithm execution time in R, animation excluded">Time</th>',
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
