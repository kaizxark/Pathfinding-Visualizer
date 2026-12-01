# ==============================================================================
# Pathfinding Visualizer: Authoritative Algorithm Metadata & Guarantees Registry
# Single source of truth for mathematical properties, movement assumptions,
# and complexity bounds of every implemented algorithm.
# ==============================================================================

pv_algorithm_registry <- function() {
  list(
    "dijkstra|" = list(
      id = "dijkstra",
      heuristic = "",
      name = "Dijkstra's Algorithm",
      short = "Dijkstra",
      category = "Shortest-Path",
      strategy = "Best-first uniform-cost expansion over (cell, heading) states by cumulative traversal cost g(s).",
      informed = FALSE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs.",
      optimal = TRUE,
      optimality_note = "Optimal for non-negative edge weights and non-negative turn costs (1/2/3).",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O((4V)^2) with active-frontier array scan (O(V log V) with binary heap).",
      space_complexity = "O(4V) for (cell, heading) state tables and frontier.",
      descriptor_html = "Dijkstra's Algorithm is <i><b>uninformed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i>, and <i><b>optimal</b></i> for non-negative weights (4-way orthogonal)."
    ),
    "astar|poweredManhattanDistance" = list(
      id = "astar",
      heuristic = "poweredManhattanDistance",
      name = "A* Search",
      short = "A*",
      category = "Informed Search",
      strategy = "Best-first expansion over (cell, heading) states ordered by f(s) = g(s) + h(cell), with tie-breaking on h(cell). Uses admissible Manhattan distance h (UI key retains legacy 'poweredManhattanDistance' identifier).",
      informed = TRUE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs.",
      optimal = TRUE,
      optimality_note = "Optimal when heuristic h is admissible and edge/turn weights are non-negative (Manhattan h <= min step cost 1).",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O((4V)^2) worst-case active-frontier scan; typically visits far fewer states than Dijkstra.",
      space_complexity = "O(4V) for (cell, heading) state tables and frontier.",
      descriptor_html = "A* Search is <i><b>informed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i>, and <i><b>optimal</b></i> under admissible Manhattan heuristic &amp; non-negative weights."
    ),
    "greedy|" = list(
      id = "greedy",
      heuristic = "",
      name = "Greedy Best-first Search",
      short = "Greedy",
      category = "Informed Search",
      strategy = "Expands frontier node minimizing local step cost + Manhattan heuristic h(n), ignoring cumulative path cost g(n).",
      informed = TRUE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs due to closed-set tracking.",
      optimal = FALSE,
      optimality_note = "Not optimal; ignores path cost accumulated from start.",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O(V^2) worst-case active-frontier scan.",
      space_complexity = "O(V) for frontier and closed mask.",
      descriptor_html = "Greedy Best-first Search is <i><b>informed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i> (finite grid), and <i><b>not optimal</b></i>."
    ),
    "CLA|manhattanDistance" = list(
      id = "CLA",
      heuristic = "manhattanDistance",
      name = "Swarm Algorithm",
      short = "Swarm",
      category = "Informed Heuristic Variant",
      strategy = "Weighted heuristic blend: g(curr) + (turn_cost + 1) * h(nbr), trading optimality for goal-directed speed.",
      informed = TRUE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs due to closed-set tracking.",
      optimal = FALSE,
      optimality_note = "Not optimal; heuristic multiplier inflates edge costs above admissible bounds.",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O(V^2) worst-case active-frontier scan.",
      space_complexity = "O(V) for frontier and closed mask.",
      descriptor_html = "Swarm Algorithm is <i><b>informed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i> (finite grid), and <i><b>not optimal</b></i>."
    ),
    "CLA|poweredManhattanDistance" = list(
      id = "CLA",
      heuristic = "poweredManhattanDistance",
      name = "Swarm (Powered Manhattan)",
      short = "Swarm^2",
      category = "Informed Heuristic Variant",
      strategy = "Experimental CLA heuristic variant: g(curr) + turn_cost + 1 + h(nbr)^2 (callable via API/benchmarks; not in navbar dropdown).",
      informed = TRUE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs due to closed-set tracking.",
      optimal = FALSE,
      optimality_note = "Not optimal; quadratic heuristic penalty is inadmissible.",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O(V^2) worst-case active-frontier scan.",
      space_complexity = "O(V) for frontier and closed mask.",
      descriptor_html = "Swarm (Powered Manhattan) is <i><b>informed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i>, and <i><b>not optimal</b></i>."
    ),
    "CLA|extraPoweredManhattanDistance" = list(
      id = "CLA",
      heuristic = "extraPoweredManhattanDistance",
      name = "Convergent Swarm Algorithm",
      short = "Convergent Swarm",
      category = "Informed Heuristic Variant",
      strategy = "Heavily greedy Swarm variant: g(curr) + (turn_cost + 1) * h(nbr)^7, strongly biasing expansion toward target.",
      informed = TRUE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs due to closed-set tracking.",
      optimal = FALSE,
      optimality_note = "Not optimal; seventh-power heuristic strongly prioritizes proximity over path cost.",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O(V^2) worst-case active-frontier scan.",
      space_complexity = "O(V) for frontier and closed mask.",
      descriptor_html = "Convergent Swarm Algorithm is <i><b>informed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i> (finite grid), and <i><b>not optimal</b></i>."
    ),
    "bidirectional|manhattanDistance" = list(
      id = "bidirectional",
      heuristic = "manhattanDistance",
      name = "Bidirectional Swarm Algorithm",
      short = "Bidirectional",
      category = "Bidirectional Informed Search",
      strategy = "Simultaneous forward (start->target) and backward (target->start) Swarm frontiers stopping on first closed-set intersection.",
      informed = TRUE,
      complete = TRUE,
      completeness_note = "Complete on finite connected undirected components.",
      optimal = FALSE,
      optimality_note = "Not optimal; uses non-admissible Swarm priorities and stops at first frontier intersection.",
      weighted = TRUE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal grid (turn costs 1/2/3).",
      time_complexity = "O(V^2) worst-case dual active-frontier scans.",
      space_complexity = "O(V) for dual frontiers and closed masks.",
      descriptor_html = "Bidirectional Swarm Algorithm is <i><b>informed</b></i>, <i><b>weighted</b></i>, <i><b>complete</b></i> (finite grid), and <i><b>not optimal</b></i>."
    ),
    "bfs|" = list(
      id = "bfs",
      heuristic = "",
      name = "Breadth-first Search",
      short = "BFS",
      category = "Uninformed Search",
      strategy = "FIFO queue level-order exploration (Up, Right, Down, Left), ignoring traversal costs.",
      informed = FALSE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs.",
      optimal = TRUE,
      optimality_note = "Optimal for unweighted graphs (minimum edge/step count); ignores turn costs.",
      weighted = FALSE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal unweighted grid (all traversable edges cost 1 step).",
      time_complexity = "O(V + E) = O(V) on 4-connected grid.",
      space_complexity = "O(V) for FIFO queue and explored mask.",
      descriptor_html = "Breadth-first Search is <i><b>uninformed</b></i>, <i><b>unweighted</b></i>, <i><b>complete</b></i>, and <i><b>optimal</b></i> for minimum step count."
    ),
    "dfs|" = list(
      id = "dfs",
      heuristic = "",
      name = "Depth-first Search",
      short = "DFS",
      category = "Uninformed Search",
      strategy = "LIFO stack exploration (pop order Up, Right, Down, Left) with pop-time visited marking, ignoring traversal costs.",
      informed = FALSE,
      complete = TRUE,
      completeness_note = "Complete on finite graphs via explored tracking.",
      optimal = FALSE,
      optimality_note = "Not optimal; returns first path discovered along depth-first branch.",
      weighted = FALSE,
      negative_weights = FALSE,
      diagonal_movement = FALSE,
      movement_model = "4-connected orthogonal unweighted grid.",
      time_complexity = "O(V + E) = O(V) on 4-connected grid.",
      space_complexity = "O(V) for stack and explored mask.",
      descriptor_html = "Depth-first Search is <i><b>uninformed</b></i>, <i><b>unweighted</b></i>, <i><b>complete</b></i> (finite grid), and <i><b>not optimal</b></i>."
    )
  )
}

pv_get_algorithm_meta <- function(algorithm, heuristic = "") {
  reg <- pv_algorithm_registry()
  heur <- if (is.null(heuristic) || is.na(heuristic)) "" else as.character(heuristic)
  key <- paste(as.character(algorithm), heur, sep = "|")
  if (!is.null(reg[[key]])) return(reg[[key]])

  # Fallback matching for normalized algorithm aliases
  if (identical(algorithm, "dijkstra")) return(reg[["dijkstra|"]])
  if (identical(algorithm, "astar")) return(reg[["astar|poweredManhattanDistance"]])
  if (identical(algorithm, "greedy")) return(reg[["greedy|"]])
  if (identical(algorithm, "bfs")) return(reg[["bfs|"]])
  if (identical(algorithm, "dfs")) return(reg[["dfs|"]])
  if (identical(algorithm, "bidirectional")) return(reg[["bidirectional|manhattanDistance"]])
  if (algorithm %in% c("CLA", "swarm")) return(reg[["CLA|manhattanDistance"]])
  if (identical(algorithm, "convergent_swarm")) return(reg[["CLA|extraPoweredManhattanDistance"]])

  list(
    id = as.character(algorithm),
    heuristic = heur,
    name = as.character(algorithm),
    short = as.character(algorithm),
    category = "Unknown",
    strategy = "",
    informed = FALSE,
    complete = FALSE,
    completeness_note = "",
    optimal = FALSE,
    optimality_note = "",
    weighted = FALSE,
    negative_weights = FALSE,
    diagonal_movement = FALSE,
    movement_model = "",
    time_complexity = "",
    space_complexity = "",
    descriptor_html = ""
  )
}
