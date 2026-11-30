# ==============================================================================
# Pathfinding Visualizer in R: Grid and Node Representation
# ==============================================================================

#' Create a Node object
#'
#' @param id String identifier in "row-col" format (0-indexed to match JS)
#' @param row 0-indexed row coordinate
#' @param col 0-indexed col coordinate
#' @param status Initial status: "unvisited", "wall", "start", "target"
#' @param weight Weight of the node (default 0, standard weight node = 15)
#' @return An environment representing the mutable Node
create_node <- function(id, row, col, status = "unvisited", weight = 0) {
  node <- new.env(parent = emptyenv())
  node$id <- id
  node$row <- row
  node$col <- col
  node$status <- status
  node$weight <- weight
  node$distance <- Inf
  node$total_distance <- Inf
  node$heuristic_distance <- Inf
  node$direction <- NULL
  node$previous_node <- NULL
  node$path <- NULL
  
  # For bidirectional search
  node$other_distance <- Inf
  node$other_direction <- NULL
  node$other_previous_node <- NULL
  node$other_status <- status
  
  return(node)
}

#' Convert row and col to "row-col" ID
coord_to_id <- function(row, col) {
  paste0(row, "-", col)
}

#' Convert "row-col" ID to numeric c(row, col)
id_to_coord <- function(id) {
  parts <- as.integer(strsplit(id, "-")[[1]])
  return(c(row = parts[1], col = parts[2]))
}

#' Create a 2D Grid structure for pathfinding
#'
#' @param rows Number of rows in the grid
#' @param cols Number of columns in the grid
#' @param start_coord c(row, col) for start position (0-indexed)
#' @param target_coord c(row, col) for target position (0-indexed)
#' @return A grid environment containing the nodes and dimensions
create_grid <- function(rows = 20, cols = 50, start_coord = c(10, 10), target_coord = c(10, 40)) {
  grid <- new.env(parent = emptyenv())
  grid$rows <- rows
  grid$cols <- cols
  grid$nodes <- new.env(hash = TRUE, parent = emptyenv())
  grid$board_array <- matrix(character(rows * cols), nrow = rows, ncol = cols)
  
  for (r in 0:(rows - 1)) {
    for (c in 0:(cols - 1)) {
      id <- coord_to_id(r, c)
      grid$nodes[[id]] <- create_node(id, r, c)
      grid$board_array[r + 1, c + 1] <- id
    }
  }
  
  grid$start <- coord_to_id(start_coord[1], start_coord[2])
  grid$target <- coord_to_id(target_coord[1], target_coord[2])
  grid$nodes[[grid$start]]$status <- "start"
  grid$nodes[[grid$target]]$status <- "target"
  
  return(grid)
}

#' Add a wall at given row and column
add_wall <- function(grid, row, col) {
  id <- coord_to_id(row, col)
  if (exists(id, envir = grid$nodes)) {
    if (id != grid$start && id != grid$target) {
      grid$nodes[[id]]$status <- "wall"
      grid$nodes[[id]]$weight <- 0
    }
  }
}

#' Add a weight at given row and column (default weight = 15)
add_weight <- function(grid, row, col, weight = 15) {
  id <- coord_to_id(row, col)
  if (exists(id, envir = grid$nodes)) {
    if (id != grid$start && id != grid$target && grid$nodes[[id]]$status != "wall") {
      grid$nodes[[id]]$weight <- weight
    }
  }
}

#' Calculate Manhattan distance between two nodes
manhattan_distance <- function(node_a, node_b) {
  abs(node_a$row - node_b$row) + abs(node_a$col - node_b$col)
}

#' Calculate turn distance and resulting direction
#'
#' Replicates the turning cost mechanics from getDistance.js:
#' - Moving straight: cost 1
#' - 90-degree turn + move: cost 2
#' - 180-degree turn + move: cost 3
#'
#' @param node_from Source node
#' @param node_to Destination adjacent node
#' @return list(cost = numeric, path = character vector, direction = string)
get_turn_distance <- function(node_from, node_to) {
  r1 <- node_from$row
  c1 <- node_from$col
  r2 <- node_to$row
  c2 <- node_to$col
  dir <- node_from$direction
  if (is.null(dir)) dir <- "right" # default orientation
  
  # Moving UP (r2 < r1)
  if (r2 < r1) {
    if (dir == "up")    return(list(cost = 1, path = c("f"), direction = "up"))
    if (dir == "right") return(list(cost = 2, path = c("l", "f"), direction = "up"))
    if (dir == "left")  return(list(cost = 2, path = c("r", "f"), direction = "up"))
    if (dir == "down")  return(list(cost = 3, path = c("r", "r", "f"), direction = "up"))
  }
  
  # Moving DOWN (r2 > r1)
  if (r2 > r1) {
    if (dir == "up")    return(list(cost = 3, path = c("r", "r", "f"), direction = "down"))
    if (dir == "right") return(list(cost = 2, path = c("r", "f"), direction = "down"))
    if (dir == "left")  return(list(cost = 2, path = c("l", "f"), direction = "down"))
    if (dir == "down")  return(list(cost = 1, path = c("f"), direction = "down"))
  }
  
  # Moving LEFT (c2 < c1)
  if (c2 < c1) {
    if (dir == "up")    return(list(cost = 2, path = c("l", "f"), direction = "left"))
    if (dir == "right") return(list(cost = 3, path = c("l", "l", "f"), direction = "left"))
    if (dir == "left")  return(list(cost = 1, path = c("f"), direction = "left"))
    if (dir == "down")  return(list(cost = 2, path = c("r", "f"), direction = "left"))
  }
  
  # Moving RIGHT (c2 > c1)
  if (c2 > c1) {
    if (dir == "up")    return(list(cost = 2, path = c("r", "f"), direction = "right"))
    if (dir == "right") return(list(cost = 1, path = c("f"), direction = "right"))
    if (dir == "left")  return(list(cost = 3, path = c("r", "r", "f"), direction = "right"))
    if (dir == "down")  return(list(cost = 2, path = c("l", "f"), direction = "right"))
  }
  
  return(list(cost = 1, path = c("f"), direction = dir))
}

#' Retrieve orthogonal neighbors of a node
#'
#' @param grid The grid environment
#' @param node_id The ID of the node ("row-col")
#' @param order Character vector of directions or algorithm style ("bfs" or "default")
#' @return Character vector of neighbor IDs
get_neighbors <- function(grid, node_id, order = "default") {
  coords <- id_to_coord(node_id)
  r <- coords["row"]
  c <- coords["col"]
  
  neighbors <- character(0)
  
  # Order: Up, Right, Down, Left (matching original JS implementation)
  candidates <- list(
    up    = c(r - 1, c),
    right = c(r, c + 1),
    down  = c(r + 1, c),
    left  = c(r, c - 1)
  )
  
  for (cand in candidates) {
    cr <- cand[1]
    cc <- cand[2]
    if (cr >= 0 && cr < grid$rows && cc >= 0 && cc < grid$cols) {
      cand_id <- coord_to_id(cr, cc)
      if (grid$nodes[[cand_id]]$status != "wall") {
        if (order == "dfs") {
          neighbors <- c(cand_id, neighbors) # prepend for DFS stack order
        } else {
          neighbors <- c(neighbors, cand_id) # append for BFS / Dijkstra / A*
        }
      }
    }
  }
  
  return(neighbors)
}

#' Reconstruct shortest path from target back to start
#'
#' @param grid The grid environment
#' @param target_id ID of the target node
#' @return Character vector of node IDs in path from start to target
reconstruct_path <- function(grid, target_id) {
  path <- character(0)
  curr <- target_id
  
  while (!is.null(curr)) {
    path <- c(curr, path)
    node <- grid$nodes[[curr]]
    curr <- node$previous_node
  }
  
  return(path)
}
