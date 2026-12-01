# ==============================================================================
# Pathfinding Visualizer: Authentic Multi-Trial Benchmarking Engine
# Runs isolated, stateless solver calls without UI rendering overhead and
# reports mean/median/sd execution time, frontier memory proxy, and guarantees.
# ==============================================================================

pv_benchmark_algorithms <- function(scenarios,
                                    algorithms = NULL,
                                    trials = 5L) {
  if (is.null(algorithms)) {
    algorithms <- list(
      list(algo = "bfs",           heur = ""),
      list(algo = "dfs",           heur = ""),
      list(algo = "dijkstra",      heur = ""),
      list(algo = "astar",         heur = "poweredManhattanDistance"),
      list(algo = "greedy",        heur = ""),
      list(algo = "CLA",           heur = "manhattanDistance"),
      list(algo = "CLA",           heur = "poweredManhattanDistance"),
      list(algo = "CLA",           heur = "extraPoweredManhattanDistance"),
      list(algo = "bidirectional", heur = "manhattanDistance")
    )
  }

  trials <- max(1L, as.integer(trials))
  rows_out <- list()

  for (a in algorithms) {
    meta <- pv_get_algorithm_meta(a$algo, a$heur)
    times_ms <- numeric(0)
    discovered <- integer(0)
    visited <- integer(0)
    expanded <- integer(0)
    peak_fr <- integer(0)
    rem_fr <- integer(0)
    steps <- numeric(0)
    costs <- numeric(0)
    succ_flags <- logical(0)

    for (sc in scenarios) {
      for (tr in seq_len(trials)) {
        t_start <- proc.time()[3]
        sol <- r_pathfind(
          algorithm = a$algo,
          heuristic = if (nzchar(a$heur)) a$heur else "manhattanDistance",
          rows = sc$rows,
          cols = sc$cols,
          start_id = sc$start_id,
          target_id = sc$target_id,
          walls = sc$walls
        )
        dt_ms <- (proc.time()[3] - t_start) * 1000

        times_ms <- c(times_ms, dt_ms)
        discovered <- c(discovered, sol$nodes_discovered)
        visited <- c(visited, sol$nodes_visited_count)
        expanded <- c(expanded, sol$nodes_expanded)
        peak_fr <- c(peak_fr, sol$peak_frontier)
        rem_fr <- c(rem_fr, sol$frontier_remaining)
        succ_flags <- c(succ_flags, isTRUE(sol$success))
        if (isTRUE(sol$success)) {
          steps <- c(steps, sol$path_length)
          costs <- c(costs, if (!is.null(sol$actual_cost)) sol$actual_cost else NA_real_)
        }
      }
    }

    rows_out[[length(rows_out) + 1L]] <- data.frame(
      algorithm = meta$name,
      informed = meta$informed,
      complete = meta$complete,
      optimal = meta$optimal,
      weighted = meta$weighted,
      runs = length(times_ms),
      success_rate = mean(succ_flags),
      mean_ms = round(mean(times_ms), 3),
      median_ms = round(median(times_ms), 3),
      sd_ms = round(if (length(times_ms) > 1L) sd(times_ms) else 0, 3),
      mean_discovered = round(mean(discovered), 1),
      mean_visited = round(mean(visited), 1),
      mean_expanded = round(mean(expanded), 1),
      mean_peak_frontier = round(mean(peak_fr), 1),
      mean_steps = if (length(steps) > 0L) round(mean(steps), 1) else NA_real_,
      mean_actual_cost = if (any(!is.na(costs))) round(mean(costs, na.rm = TRUE), 1) else NA_real_,
      stringsAsFactors = FALSE
    )
  }

  do.call(rbind, rows_out)
}
