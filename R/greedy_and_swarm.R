# ==============================================================================
# Pathfinding Visualizer in R: Greedy Best-First Search & Swarm Algorithms
# ==============================================================================

#' Greedy Best-First Search
#'
#' A heuristic-heavy pathfinding algorithm. Unlike Dijkstra or A*, it focuses
#' primarily on estimated distance to the target, leading to fast exploration
#' but without guaranteeing the shortest path.
#'
#' @param grid The grid environment (from create_grid)
#' @param start_id Starting node ID ("row-col")
#' @param target_id Target node ID ("row-col")
#' @return A list with search results
greedy_best_first_search <- function(grid, start_id = grid$start, target_id = grid$target) {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  target_node <- grid$nodes[[target_id]]
  start_node <- grid$nodes[[start_id]]
  start_node$distance <- 0
  start_node$direction <- "right"
  
  unvisited <- new.env(hash = TRUE, parent = emptyenv())
  for (nid in ls(grid$nodes)) {
    if (grid$nodes[[nid]]$status != "wall") {
      unvisited[[nid]] <- TRUE
    }
  }
  
  visited_order <- character(0)
  target_reached <- FALSE
  
  while (length(ls(unvisited)) > 0) {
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
    
    if (is.null(curr_id) || min_dist == Inf) break
    
    rm(list = curr_id, envir = unvisited)
    curr_node <- grid$nodes[[curr_id]]
    visited_order <- c(visited_order, curr_id)
    curr_node$status <- "visited"
    
    if (curr_id == target_id) {
      target_reached <- TRUE
      break
    }
    
    neighbors <- get_neighbors(grid, curr_id)
    for (nbr_id in neighbors) {
      if (exists(nbr_id, envir = unvisited)) {
        nbr_node <- grid$nodes[[nbr_id]]
        turn_info <- get_turn_distance(curr_node, nbr_node)
        
        # Greedy metric: neighbor weight + turn cost + Manhattan distance to target
        h <- manhattan_distance(nbr_node, target_node)
        candidate_dist <- nbr_node$weight + turn_info$cost + h
        
        if (candidate_dist < nbr_node$distance) {
          nbr_node$distance <- candidate_dist
          nbr_node$previous_node <- curr_id
          nbr_node$direction <- turn_info$direction
          nbr_node$path <- turn_info$path
        }
      }
    }
  }
  
  path <- character(0)
  if (target_reached) path <- reconstruct_path(grid, target_id)
  
  return(list(
    algorithm = "Greedy Best-First Search",
    found = target_reached,
    visited_order = visited_order,
    shortest_path = path,
    nodes_visited_count = length(visited_order),
    path_length = length(path)
  ))
}

#' Swarm Algorithm
#'
#' Co-developed by Clement Mihailescu & Hussein Farah.
#' A hybrid of Dijkstra's Algorithm and A* Search.
#' While it converges toward the target like A*, it explores neighboring nodes
#' surrounding the start node like Dijkstra.
#'
#' @param grid The grid environment
#' @param start_id Starting node ID
#' @param target_id Target node ID
#' @param heuristic Heuristic type: "manhattanDistance", "poweredManhattanDistance", or "extraPoweredManhattanDistance"
#' @return A list with search results
swarm_algorithm <- function(grid, start_id = grid$start, target_id = grid$target,
                            heuristic = "manhattanDistance") {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  target_node <- grid$nodes[[target_id]]
  start_node <- grid$nodes[[start_id]]
  start_node$distance <- 0
  start_node$direction <- "right"
  
  unvisited <- new.env(hash = TRUE, parent = emptyenv())
  for (nid in ls(grid$nodes)) {
    if (grid$nodes[[nid]]$status != "wall") {
      unvisited[[nid]] <- TRUE
    }
  }
  
  visited_order <- character(0)
  target_reached <- FALSE
  
  while (length(ls(unvisited)) > 0) {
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
    
    if (is.null(curr_id) || min_dist == Inf) break
    
    rm(list = curr_id, envir = unvisited)
    curr_node <- grid$nodes[[curr_id]]
    visited_order <- c(visited_order, curr_id)
    curr_node$status <- "visited"
    
    if (curr_id == target_id) {
      target_reached <- TRUE
      break
    }
    
    neighbors <- get_neighbors(grid, curr_id)
    for (nbr_id in neighbors) {
      if (exists(nbr_id, envir = unvisited)) {
        nbr_node <- grid$nodes[[nbr_id]]
        turn_info <- get_turn_distance(curr_node, nbr_node)
        weight_factor <- if (nbr_node$weight == 15) 15 else 1
        h <- manhattan_distance(nbr_node, target_node)
        
        # Replicates Swarm (CLA) distance update formula
        if (heuristic == "manhattanDistance") {
          candidate_dist <- curr_node$distance + (turn_info$cost + weight_factor) * h
        } else if (heuristic == "poweredManhattanDistance") {
          candidate_dist <- curr_node$distance + nbr_node$weight + turn_info$cost + (h^2)
        } else if (heuristic == "extraPoweredManhattanDistance") {
          candidate_dist <- curr_node$distance + (turn_info$cost + weight_factor) * (h^7)
        } else {
          candidate_dist <- curr_node$distance + (turn_info$cost + weight_factor) * h
        }
        
        if (candidate_dist < nbr_node$distance) {
          nbr_node$distance <- candidate_dist
          nbr_node$previous_node <- curr_id
          nbr_node$direction <- turn_info$direction
          nbr_node$path <- turn_info$path
        }
      }
    }
  }
  
  path <- character(0)
  if (target_reached) path <- reconstruct_path(grid, target_id)
  
  return(list(
    algorithm = paste("Swarm Algorithm (", heuristic, ")", sep = ""),
    found = target_reached,
    visited_order = visited_order,
    shortest_path = path,
    nodes_visited_count = length(visited_order),
    path_length = length(path)
  ))
}

#' Convergent Swarm Algorithm
#'
#' The faster, more heuristic-heavy variant of the Swarm Algorithm.
convergent_swarm <- function(grid, start_id = grid$start, target_id = grid$target) {
  swarm_algorithm(grid, start_id, target_id, heuristic = "poweredManhattanDistance")
}
