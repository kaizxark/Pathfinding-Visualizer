# ==============================================================================
# Pathfinding Visualizer in R: A* Search Algorithm
# ==============================================================================

#' A* Search Algorithm
#'
#' Uses heuristics to guarantee the shortest path much faster than Dijkstra.
#' Evaluates nodes using f(n) = g(n) + h(n):
#' - g(n): actual cost from start node (distance + weights + turn penalties)
#' - h(n): Manhattan distance heuristic to target node
#' Includes secondary tie-breaking on h(n).
#'
#' @param grid The grid environment (from create_grid)
#' @param start_id Starting node ID ("row-col")
#' @param target_id Target node ID ("row-col")
#' @return A list with search results
astar <- function(grid, start_id = grid$start, target_id = grid$target) {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  target_node <- grid$nodes[[target_id]]
  start_node <- grid$nodes[[start_id]]
  
  start_node$distance <- 0
  start_node$heuristic_distance <- manhattan_distance(start_node, target_node)
  start_node$total_distance <- start_node$heuristic_distance
  start_node$direction <- "up" # matches astar.js initial orientation
  
  # Set of active / unvisited nodes
  open_set <- new.env(hash = TRUE, parent = emptyenv())
  open_set[[start_id]] <- TRUE
  
  visited_order <- character(0)
  target_reached <- FALSE
  
  while (length(ls(open_set)) > 0) {
    # Extract node with smallest total_distance (tie-break on smaller heuristic_distance)
    open_ids <- ls(open_set)
    best_id <- NULL
    best_total <- Inf
    best_h <- Inf
    
    for (nid in open_ids) {
      node <- grid$nodes[[nid]]
      if (node$total_distance < best_total) {
        best_total <- node$total_distance
        best_h <- node$heuristic_distance
        best_id <- nid
      } else if (node$total_distance == best_total) {
        if (node$heuristic_distance < best_h) {
          best_h <- node$heuristic_distance
          best_id <- nid
        }
      }
    }
    
    if (is.null(best_id) || best_total == Inf) {
      break
    }
    
    rm(list = best_id, envir = open_set)
    curr_node <- grid$nodes[[best_id]]
    
    visited_order <- c(visited_order, best_id)
    curr_node$status <- "visited"
    
    if (best_id == target_id) {
      target_reached <- TRUE
      break
    }
    
    neighbors <- get_neighbors(grid, best_id)
    for (nbr_id in neighbors) {
      nbr_node <- grid$nodes[[nbr_id]]
      if (nbr_node$status == "visited" || nbr_node$status == "wall") next
      
      turn_info <- get_turn_distance(curr_node, nbr_node)
      
      if (is.infinite(nbr_node$heuristic_distance)) {
        nbr_node$heuristic_distance <- manhattan_distance(nbr_node, target_node)
      }
      
      candidate_g <- curr_node$distance + nbr_node$weight + turn_info$cost
      
      if (candidate_g < nbr_node$distance) {
        nbr_node$distance <- candidate_g
        nbr_node$total_distance <- candidate_g + nbr_node$heuristic_distance
        nbr_node$previous_node <- best_id
        nbr_node$direction <- turn_info$direction
        nbr_node$path <- turn_info$path
        
        open_set[[nbr_id]] <- TRUE
      }
    }
  }
  
  shortest_path <- character(0)
  if (target_reached) {
    shortest_path <- reconstruct_path(grid, target_id)
  }
  
  return(list(
    algorithm = "A* Search",
    found = target_reached,
    visited_order = visited_order,
    shortest_path = shortest_path,
    nodes_visited_count = length(visited_order),
    path_length = length(shortest_path),
    total_cost = if (target_reached) grid$nodes[[target_id]]$distance else Inf
  ))
}
