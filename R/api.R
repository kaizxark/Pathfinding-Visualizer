# ==============================================================================
# Pathfinding Visualizer in R: Plumber REST API
# ==============================================================================

# To run this API in R:
#   install.packages("plumber")
#   pr <- plumber::plumb("R/api.R")
#   pr$run(port = 8000)

source("grid.R")
source("unweighted_search.R")
source("dijkstra.R")
source("astar.R")
source("greedy_and_swarm.R")
source("bidirectional.R")
source("maze_algorithms.R")

#* Health check
#* @get /health
function() {
  list(status = "ok", service = "Pathfinding Visualizer R API", timestamp = Sys.time())
}

#* Execute pathfinding algorithm on grid
#* @param rows:int Number of rows (default 20)
#* @param cols:int Number of cols (default 50)
#* @param start_row:int Start row index
#* @param start_col:int Start col index
#* @param target_row:int Target row index
#* @param target_col:int Target col index
#* @param algorithm:character Algorithm: "dijkstra", "astar", "bfs", "dfs", "greedy", "swarm", "convergent_swarm", "bidirectional"
#* @param walls:character Comma-separated list of "row-col" wall IDs
#* @param weights:character Comma-separated list of "row-col" weight IDs
#* @post /pathfind
function(rows = 20, cols = 50,
         start_row = 10, start_col = 10,
         target_row = 10, target_col = 40,
         algorithm = "astar",
         walls = "", weights = "") {
  
  g <- create_grid(
    rows = as.integer(rows),
    cols = as.integer(cols),
    start_coord = c(as.integer(start_row), as.integer(start_col)),
    target_coord = c(as.integer(target_row), as.integer(target_col))
  )
  
  # Add walls
  if (nzchar(walls)) {
    wall_ids <- strsplit(walls, ",")[[1]]
    for (wid in wall_ids) {
      coords <- id_to_coord(trimws(wid))
      add_wall(g, coords["row"], coords["col"])
    }
  }
  
  # Add weights
  if (nzchar(weights)) {
    weight_ids <- strsplit(weights, ",")[[1]]
    for (wtid in weight_ids) {
      coords <- id_to_coord(trimws(wtid))
      add_weight(g, coords["row"], coords["col"], 15)
    }
  }
  
  res <- switch(algorithm,
    "dijkstra"         = dijkstra(g),
    "astar"            = astar(g),
    "bfs"              = bfs(g),
    "dfs"              = dfs(g),
    "greedy"           = greedy_best_first_search(g),
    "swarm"            = swarm_algorithm(g),
    "convergent_swarm" = convergent_swarm(g),
    "bidirectional"    = bidirectional_search(g),
    astar(g)
  )
  
  return(list(
    algorithm = res$algorithm,
    found = res$found,
    visited_order = res$visited_order,
    shortest_path = res$shortest_path,
    nodes_visited_count = res$nodes_visited_count,
    path_length = res$path_length
  ))
}

#* Generate maze walls and weights
#* @param rows:int Number of rows
#* @param cols:int Number of cols
#* @param type:character "recursive_division", "random", or "stair"
#* @post /maze
function(rows = 20, cols = 50, type = "recursive_division") {
  g <- create_grid(rows = as.integer(rows), cols = as.integer(cols))
  
  if (type == "recursive_division") {
    recursive_division_maze(g)
  } else if (type == "random") {
    random_maze(g)
  } else if (type == "stair") {
    stair_pattern(g)
  }
  
  walls <- character(0)
  weights <- character(0)
  
  for (nid in ls(g$nodes)) {
    node <- g$nodes[[nid]]
    if (node$status == "wall") {
      walls <- c(walls, nid)
    } else if (node$weight > 0) {
      weights <- c(weights, nid)
    }
  }
  
  return(list(
    type = type,
    walls = walls,
    weights = weights
  ))
}
