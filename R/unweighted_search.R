# ==============================================================================
# Pathfinding Visualizer in R: Unweighted Search Algorithms (BFS & DFS)
# ==============================================================================

#' Breadth-First Search (BFS)
#'
#' Explores nodes level by level using a FIFO queue.
#' Guarantees the shortest path on unweighted grids.
#'
#' @param grid The grid environment (from create_grid)
#' @param start_id Starting node ID ("row-col")
#' @param target_id Target node ID ("row-col")
#' @return A list with results:
#'   - found: logical, whether target was reached
#'   - visited_order: vector of node IDs in visit order
#'   - shortest_path: vector of node IDs along the path
#'   - nodes_visited_count: integer
#'   - path_length: integer
bfs <- function(grid, start_id = grid$start, target_id = grid$target) {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  # FIFO Queue
  queue <- list(grid$nodes[[start_id]])
  visited <- new.env(hash = TRUE, parent = emptyenv())
  visited[[start_id]] <- TRUE
  
  visited_order <- character(0)
  target_reached <- FALSE
  
  while (length(queue) > 0) {
    curr <- queue[[1]]
    queue <- queue[-1]
    
    visited_order <- c(visited_order, curr$id)
    curr$status <- "visited"
    
    if (curr$id == target_id) {
      target_reached <- TRUE
      break
    }
    
    neighbors <- get_neighbors(grid, curr$id, order = "bfs")
    for (nbr_id in neighbors) {
      if (!exists(nbr_id, envir = visited)) {
        visited[[nbr_id]] <- TRUE
        nbr_node <- grid$nodes[[nbr_id]]
        nbr_node$previous_node <- curr$id
        queue[[length(queue) + 1]] <- nbr_node
      }
    }
  }
  
  shortest_path <- character(0)
  if (target_reached) {
    shortest_path <- reconstruct_path(grid, target_id)
  }
  
  return(list(
    algorithm = "Breadth-First Search (BFS)",
    found = target_reached,
    visited_order = visited_order,
    shortest_path = shortest_path,
    nodes_visited_count = length(visited_order),
    path_length = length(shortest_path)
  ))
}

#' Depth-First Search (DFS)
#'
#' Explores as deep as possible along each branch before backtracking (LIFO stack).
#' Does NOT guarantee the shortest path.
#'
#' @param grid The grid environment (from create_grid)
#' @param start_id Starting node ID ("row-col")
#' @param target_id Target node ID ("row-col")
#' @return A list with search results
dfs <- function(grid, start_id = grid$start, target_id = grid$target) {
  if (is.null(start_id) || is.null(target_id) || start_id == target_id) {
    return(list(found = FALSE, visited_order = character(0), shortest_path = character(0)))
  }
  
  # LIFO Stack
  stack <- list(grid$nodes[[start_id]])
  visited <- new.env(hash = TRUE, parent = emptyenv())
  
  visited_order <- character(0)
  target_reached <- FALSE
  
  while (length(stack) > 0) {
    # Pop from top of stack
    curr <- stack[[length(stack)]]
    stack <- stack[-length(stack)]
    
    if (exists(curr$id, envir = visited)) next
    visited[[curr$id]] <- TRUE
    
    visited_order <- c(visited_order, curr$id)
    curr$status <- "visited"
    
    if (curr$id == target_id) {
      target_reached <- TRUE
      break
    }
    
    # DFS neighbor order
    neighbors <- get_neighbors(grid, curr$id, order = "dfs")
    for (nbr_id in neighbors) {
      if (!exists(nbr_id, envir = visited)) {
        nbr_node <- grid$nodes[[nbr_id]]
        if (is.null(nbr_node$previous_node)) {
          nbr_node$previous_node <- curr$id
        }
        stack[[length(stack) + 1]] <- nbr_node
      }
    }
  }
  
  path <- character(0)
  if (target_reached) {
    path <- reconstruct_path(grid, target_id)
  }
  
  return(list(
    algorithm = "Depth-First Search (DFS)",
    found = target_reached,
    visited_order = visited_order,
    shortest_path = path,
    nodes_visited_count = length(visited_order),
    path_length = length(path)
  ))
}
