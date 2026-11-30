# ==============================================================================
# Pathfinding Visualizer in R: Bidirectional Search Algorithm
# ==============================================================================

#' Bidirectional Swarm / Pathfinding Algorithm
#'
#' Explores simultaneously from both the start node and the target node
#' until the two search frontiers meet.
#'
#' @param grid The grid environment
#' @param start_id Starting node ID
#' @param target_id Target node ID
#' @return A list with search results
bidirectional_search <- function(grid, start_id = grid$start, target_id = grid$target) {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  start_node <- grid$nodes[[start_id]]
  target_node <- grid$nodes[[target_id]]
  
  start_node$distance <- 0
  start_node$direction <- "right"
  
  target_node$other_distance <- 0
  target_node$other_direction <- "left"
  
  visited_forward <- new.env(hash = TRUE, parent = emptyenv())
  visited_backward <- new.env(hash = TRUE, parent = emptyenv())
  
  unvisited_one <- new.env(hash = TRUE, parent = emptyenv())
  unvisited_two <- new.env(hash = TRUE, parent = emptyenv())
  
  for (nid in ls(grid$nodes)) {
    if (grid$nodes[[nid]]$status != "wall") {
      unvisited_one[[nid]] <- TRUE
      unvisited_two[[nid]] <- TRUE
    }
  }
  
  visited_order <- character(0)
  meeting_node_id <- NULL
  
  while (length(ls(unvisited_one)) > 0 && length(ls(unvisited_two)) > 0) {
    # Pick min distance in forward frontier
    ids_one <- ls(unvisited_one)
    min_dist_one <- Inf
    curr_one_id <- NULL
    for (nid in ids_one) {
      d <- grid$nodes[[nid]]$distance
      if (d < min_dist_one) {
        min_dist_one <- d
        curr_one_id <- nid
      }
    }
    
    # Pick min distance in backward frontier
    ids_two <- ls(unvisited_two)
    min_dist_two <- Inf
    curr_two_id <- NULL
    for (nid in ids_two) {
      d <- grid$nodes[[nid]]$other_distance
      if (d < min_dist_two) {
        min_dist_two <- d
        curr_two_id <- nid
      }
    }
    
    if (is.null(curr_one_id) || is.null(curr_two_id) || min_dist_one == Inf || min_dist_two == Inf) {
      break
    }
    
    rm(list = curr_one_id, envir = unvisited_one)
    rm(list = curr_two_id, envir = unvisited_two)
    
    node_one <- grid$nodes[[curr_one_id]]
    node_two <- grid$nodes[[curr_two_id]]
    
    visited_order <- c(visited_order, curr_one_id, curr_two_id)
    visited_forward[[curr_one_id]] <- TRUE
    visited_backward[[curr_two_id]] <- TRUE
    
    # Check for collision
    if (exists(curr_one_id, envir = visited_backward)) {
      meeting_node_id <- curr_one_id
      break
    }
    if (exists(curr_two_id, envir = visited_forward)) {
      meeting_node_id <- curr_two_id
      break
    }
    if (curr_one_id == curr_two_id) {
      meeting_node_id <- curr_one_id
      break
    }
    
    # Update forward neighbors
    nbrs_one <- get_neighbors(grid, curr_one_id)
    for (nbr_id in nbrs_one) {
      if (exists(nbr_id, envir = unvisited_one)) {
        nbr <- grid$nodes[[nbr_id]]
        turn_info <- get_turn_distance(node_one, nbr)
        cand <- node_one$distance + turn_info$cost + nbr$weight
        if (cand < nbr$distance) {
          nbr$distance <- cand
          nbr$previous_node <- curr_one_id
          nbr$direction <- turn_info$direction
        }
      }
    }
    
    # Update backward neighbors
    nbrs_two <- get_neighbors(grid, curr_two_id)
    for (nbr_id in nbrs_two) {
      if (exists(nbr_id, envir = unvisited_two)) {
        nbr <- grid$nodes[[nbr_id]]
        turn_info <- get_turn_distance(node_two, nbr)
        cand <- node_two$other_distance + turn_info$cost + nbr$weight
        if (cand < nbr$other_distance) {
          nbr$other_distance <- cand
          nbr$other_previous_node <- curr_two_id
          nbr$other_direction <- turn_info$direction
        }
      }
    }
  }
  
  # Reconstruct bidirectional path
  path <- character(0)
  if (!is.null(meeting_node_id)) {
    # From meeting node backward to start
    curr <- meeting_node_id
    while (!is.null(curr)) {
      path <- c(curr, path)
      curr <- grid$nodes[[curr]]$previous_node
    }
    
    # From meeting node forward to target
    curr <- grid$nodes[[meeting_node_id]]$other_previous_node
    while (!is.null(curr)) {
      path <- c(path, curr)
      curr <- grid$nodes[[curr]]$other_previous_node
    }
  }
  
  return(list(
    algorithm = "Bidirectional Swarm Search",
    found = !is.null(meeting_node_id),
    visited_order = visited_order,
    shortest_path = path,
    nodes_visited_count = length(visited_order),
    path_length = length(path),
    meeting_node = meeting_node_id
  ))
}
