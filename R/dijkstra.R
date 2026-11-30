# ==============================================================================
# Pathfinding Visualizer in R: Dijkstra's Algorithm
# ==============================================================================

#' Dijkstra's Algorithm (Weighted Search)
#'
#' The father of pathfinding algorithms; guarantees the shortest path
#' on weighted graphs with non-negative edge costs.
#' Also takes into account directional turn costs (straight: 1, 90°: 2, 180°: 3).
#'
#' @param grid The grid environment (from create_grid)
#' @param start_id Starting node ID ("row-col")
#' @param target_id Target node ID ("row-col")
#' @return A list with search results
dijkstra <- function(grid, start_id = grid$start, target_id = grid$target) {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  start_node <- grid$nodes[[start_id]]
  start_node$distance <- 0
  start_node$direction <- "right" # initial default direction
  
  # Min-heap / priority tracking using an unvisited hash set and distance vectors
  unvisited <- new.env(hash = TRUE, parent = emptyenv())
  all_node_ids <- ls(grid$nodes)
  for (nid in all_node_ids) {
    if (grid$nodes[[nid]]$status != "wall") {
      unvisited[[nid]] <- TRUE
    }
  }
  
  visited_order <- character(0)
  target_reached <- FALSE
  
  while (length(ls(unvisited)) > 0) {
    # Find unvisited node with smallest distance
    unvisited_ids <- ls(unvisited)
    min_dist <- Inf
    curr_id <- NULL
    
    for (nid in unvisited_ids) {
      d <- grid$nodes[[nid]]$distance
      if (d < min_dist) {
        min_dist <- d
        curr_id <- nid
      }
    }
    
    # If all remaining reachable nodes have distance Inf, no path exists
    if (is.null(curr_id) || min_dist == Inf) {
      break
    }
    
    rm(list = curr_id, envir = unvisited)
    curr_node <- grid$nodes[[curr_id]]
    
    visited_order <- c(visited_order, curr_id)
    curr_node$status <- "visited"
    
    if (curr_id == target_id) {
      target_reached <- TRUE
      break
    }
    
    # Check neighbors
    neighbors <- get_neighbors(grid, curr_id)
    for (nbr_id in neighbors) {
      if (exists(nbr_id, envir = unvisited)) {
        nbr_node <- grid$nodes[[nbr_id]]
        turn_info <- get_turn_distance(curr_node, nbr_node)
        
        # Turn cost + base step cost + node weight
        step_cost <- turn_info$cost + nbr_node$weight
        candidate_dist <- curr_node$distance + step_cost
        
        if (candidate_dist < nbr_node$distance) {
          nbr_node$distance <- candidate_dist
          nbr_node$previous_node <- curr_id
          nbr_node$direction <- turn_info$direction
          nbr_node$path <- turn_info$path
        }
      }
    }
  }
  
  shortest_path <- character(0)
  if (target_reached) {
    shortest_path <- reconstruct_path(grid, target_id)
  }
  
  return(list(
    algorithm = "Dijkstra's Algorithm",
    found = target_reached,
    visited_order = visited_order,
    shortest_path = shortest_path,
    nodes_visited_count = length(visited_order),
    path_length = length(shortest_path),
    total_cost = if (target_reached) grid$nodes[[target_id]]$distance else Inf
  ))
}
