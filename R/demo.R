# ==============================================================================
# Pathfinding Visualizer in R: Standalone Demo & Benchmark
# ==============================================================================

# Source all component files
source("R/grid.R")
source("R/unweighted_search.R")
source("R/dijkstra.R")
source("R/astar.R")
source("R/greedy_and_swarm.R")
source("R/bidirectional.R")
source("R/maze_algorithms.R")
source("R/visualize.R")

cat("================================================================\n")
cat("      PATHFINDING VISUALIZER (R IMPLEMENTATION DEMO)           \n")
cat("================================================================\n\n")

# 1. Create a 15x30 grid
set.seed(42)
rows <- 15
cols <- 30
start_coord <- c(7, 2)
target_coord <- c(7, 27)

cat(sprintf("Creating Grid: %d rows x %d cols\n", rows, cols))
cat(sprintf("Start: (%d, %d), Target: (%d, %d)\n\n", start_coord[1], start_coord[2], target_coord[1], target_coord[2]))

# Function to generate identical test maze for fair comparison
build_test_grid <- function() {
  set.seed(42)
  g <- create_grid(rows = rows, cols = cols, start_coord = start_coord, target_coord = target_coord)
  
  # Add horizontal wall with opening
  for (r in 3:11) {
    if (r != 6 && r != 10) add_wall(g, r, 12)
  }
  for (r in 4:12) {
    if (r != 7) add_wall(g, r, 20)
  }
  
  # Add weighted region
  for (r in 5:8) {
    for (c in 14:18) {
      add_weight(g, r, c, 15)
    }
  }
  return(g)
}

# 2. Run benchmark on all algorithms
algorithms <- list(
  "BFS"               = function(g) bfs(g),
  "DFS"               = function(g) dfs(g),
  "Dijkstra"          = function(g) dijkstra(g),
  "A* Search"         = function(g) astar(g),
  "Greedy Best-First" = function(g) greedy_best_first_search(g),
  "Swarm"             = function(g) swarm_algorithm(g),
  "Convergent Swarm"  = function(g) convergent_swarm(g),
  "Bidirectional"     = function(g) bidirectional_search(g)
)

results <- list()

for (name in names(algorithms)) {
  g <- build_test_grid()
  t0 <- Sys.time()
  res <- algorithms[[name]](g)
  t1 <- Sys.time()
  res$time_ms <- round(as.numeric(difftime(t1, t0, units = "secs")) * 1000, 2)
  results[[name]] <- res
}

# 3. Print Results Summary Table
cat(sprintf("%-20s | %-7s | %-15s | %-12s | %-10s\n",
            "Algorithm", "Found", "Nodes Visited", "Path Length", "Time (ms)"))
cat(paste(rep("-", 75), collapse = ""), "\n")

for (name in names(results)) {
  res <- results[[name]]
  cat(sprintf("%-20s | %-7s | %-15d | %-12d | %-10.2f\n",
              name,
              as.character(res$found),
              res$nodes_visited_count,
              res$path_length,
              res$time_ms))
}
cat(paste(rep("-", 75), collapse = ""), "\n\n")

# 4. Display ASCII visualization for A*
cat("--- Visualizing A* Search Shortest Path (ASCII) ---\n")
g_astar <- build_test_grid()
res_astar <- astar(g_astar)
print_ascii_grid(g_astar, path = res_astar$shortest_path, visited = res_astar$visited_order)

cat("\nLegend:\n")
cat("  S = Start Node\n")
cat("  T = Target Node\n")
cat("  # = Wall Node\n")
cat("  W = Weight Node (Weight = 15)\n")
cat("  * = Shortest Path Node\n")
cat("  . = Visited Node\n\n")

cat("Demo completed successfully!\n")
