# ==============================================================================
# Pathfinding Visualizer: Complete Core R Engine
# Compatible with both native R and WebAssembly (webR)
# ==============================================================================

# Coordinate translation
r_coord_to_id <- function(r, c) {
  paste0(r, "-", c)
}

r_id_to_coord <- function(id) {
  parts <- as.integer(strsplit(id, "-")[[1]])
  c(row = parts[1], col = parts[2])
}

# Manhattan distance
r_manhattan_distance <- function(r1, c1, r2, c2) {
  abs(r1 - r2) + abs(c1 - c2)
}

# Turn distance & direction mechanics matching Clement's getDistance.js
r_get_turn_distance <- function(r1, c1, r2, c2, dir) {
  if (is.null(dir) || is.na(dir) || dir == "") dir <- "right"
  
  # Moving UP (r2 < r1)
  if (r2 < r1) {
    if (dir == "up")    return(list(cost = 1, dir = "up"))
    if (dir == "right") return(list(cost = 2, dir = "up"))
    if (dir == "left")  return(list(cost = 2, dir = "up"))
    if (dir == "down")  return(list(cost = 3, dir = "up"))
  }
  # Moving DOWN (r2 > r1)
  if (r2 > r1) {
    if (dir == "up")    return(list(cost = 3, dir = "down"))
    if (dir == "right") return(list(cost = 2, dir = "down"))
    if (dir == "left")  return(list(cost = 2, dir = "down"))
    if (dir == "down")  return(list(cost = 1, dir = "down"))
  }
  # Moving LEFT (c2 < c1)
  if (c2 < c1) {
    if (dir == "up")    return(list(cost = 2, dir = "left"))
    if (dir == "right") return(list(cost = 3, dir = "left"))
    if (dir == "left")  return(list(cost = 1, dir = "left"))
    if (dir == "down")  return(list(cost = 2, dir = "left"))
  }
  # Moving RIGHT (c2 > c1)
  if (c2 > c1) {
    if (dir == "up")    return(list(cost = 2, dir = "right"))
    if (dir == "right") return(list(cost = 1, dir = "right"))
    if (dir == "left")  return(list(cost = 3, dir = "right"))
    if (dir == "down")  return(list(cost = 2, dir = "right"))
  }
  return(list(cost = 1, dir = dir))
}

# Get orthogonal neighbors: Up, Right, Down, Left
r_get_neighbors <- function(r, c, rows, cols, walls_set, order = "default") {
  candidates <- list(
    c(r - 1, c),
    c(r, c + 1),
    c(r + 1, c),
    c(r, c - 1)
  )
  nbrs <- character(0)
  for (cand in candidates) {
    cr <- cand[1]
    cc <- cand[2]
    if (cr >= 0 && cr < rows && cc >= 0 && cc < cols) {
      cid <- r_coord_to_id(cr, cc)
      if (!exists(cid, envir = walls_set)) {
        if (order == "dfs") {
          nbrs <- c(cid, nbrs)
        } else {
          nbrs <- c(nbrs, cid)
        }
      }
    }
  }
  nbrs
}

#' Master Pathfinding Function in R
#'
#' @param algorithm Name of algorithm: "dijkstra", "astar", "bfs", "dfs", "greedy", "swarm", "convergent_swarm", "bidirectional"
#' @param heuristic Heuristic type: "manhattanDistance", "poweredManhattanDistance", "extraPoweredManhattanDistance"
#' @param rows Grid row count
#' @param cols Grid column count
#' @param start_id Start node ID ("r-c")
#' @param target_id Target node ID ("r-c")
#' @param walls Vector of wall node IDs
#' @param weights Vector of weight node IDs (weight = 15)
#' @return A list with success, visited_order, shortest_path, previous_map, directions_map, middle_node
r_pathfind <- function(algorithm, heuristic = "manhattanDistance",
                       rows, cols, start_id, target_id,
                       walls = character(0), weights = character(0)) {
  
  t0 <- Sys.time()
  
  if (is.null(start_id) || is.null(target_id) || start_id == "" || target_id == "" || start_id == target_id) {
    return(list(
      success = FALSE,
      visited_order = character(0),
      shortest_path = character(0),
      prev_ids = character(0),
      prev_vals = character(0),
      dir_ids = character(0),
      dir_vals = character(0),
      middle_node = "",
      elapsed_ms = 0
    ))
  }
  
  # Fast hash lookup sets
  walls_set <- new.env(hash = TRUE, parent = emptyenv())
  for (w in walls) walls_set[[w]] <- TRUE
  
  weights_set <- new.env(hash = TRUE, parent = emptyenv())
  for (wt in weights) weights_set[[wt]] <- TRUE
  
  # Coordinate caches
  start_coords <- r_id_to_coord(start_id)
  target_coords <- r_id_to_coord(target_id)
  
  # Node state environments for fast mutation
  node_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_tot_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_h_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_prev <- new.env(hash = TRUE, parent = emptyenv())
  node_dir <- new.env(hash = TRUE, parent = emptyenv())
  
  # For bidirectional
  node_other_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_other_prev <- new.env(hash = TRUE, parent = emptyenv())
  node_other_dir <- new.env(hash = TRUE, parent = emptyenv())
  
  visited_order <- character(0)
  target_reached <- FALSE
  middle_node_id <- ""
  
  # --------------------------------------------------------------------------
  # 1. BREADTH-FIRST SEARCH (BFS)
  # --------------------------------------------------------------------------
  if (algorithm == "bfs") {
    queue <- c(start_id)
    explored <- new.env(hash = TRUE, parent = emptyenv())
    explored[[start_id]] <- TRUE
    
    while (length(queue) > 0) {
      curr_id <- queue[1]
      queue <- queue[-1]
      
      visited_order <- c(visited_order, curr_id)
      if (curr_id == target_id) {
        target_reached <- TRUE
        break
      }
      
      coords <- r_id_to_coord(curr_id)
      nbrs <- r_get_neighbors(coords[1], coords[2], rows, cols, walls_set, order = "bfs")
      
      for (nbr_id in nbrs) {
        if (!exists(nbr_id, envir = explored)) {
          explored[[nbr_id]] <- TRUE
          node_prev[[nbr_id]] <- curr_id
          queue <- c(queue, nbr_id)
        }
      }
    }
  }
  
  # --------------------------------------------------------------------------
  # 2. DEPTH-FIRST SEARCH (DFS)
  # --------------------------------------------------------------------------
  else if (algorithm == "dfs") {
    stack <- c(start_id)
    explored <- new.env(hash = TRUE, parent = emptyenv())
    
    while (length(stack) > 0) {
      curr_id <- stack[length(stack)]
      stack <- stack[-length(stack)]
      
      if (exists(curr_id, envir = explored)) next
      explored[[curr_id]] <- TRUE
      
      visited_order <- c(visited_order, curr_id)
      if (curr_id == target_id) {
        target_reached <- TRUE
        break
      }
      
      coords <- r_id_to_coord(curr_id)
      nbrs <- r_get_neighbors(coords[1], coords[2], rows, cols, walls_set, order = "dfs")
      
      for (nbr_id in nbrs) {
        if (!exists(nbr_id, envir = explored)) {
          if (!exists(nbr_id, envir = node_prev)) {
            node_prev[[nbr_id]] <- curr_id
          }
          stack <- c(stack, nbr_id)
        }
      }
    }
  }
  
  # --------------------------------------------------------------------------
  # 3. A* SEARCH
  # --------------------------------------------------------------------------
  else if (algorithm == "astar") {
    node_dist[[start_id]] <- 0
    h0 <- r_manhattan_distance(start_coords[1], start_coords[2], target_coords[1], target_coords[2])
    node_h_dist[[start_id]] <- h0
    node_tot_dist[[start_id]] <- h0
    node_dir[[start_id]] <- "up"
    
    open_set <- new.env(hash = TRUE, parent = emptyenv())
    open_set[[start_id]] <- TRUE
    closed_set <- new.env(hash = TRUE, parent = emptyenv())
    
    while (length(ls(open_set)) > 0) {
      open_ids <- ls(open_set)
      best_id <- NULL
      best_total <- Inf
      best_h <- Inf
      
      for (nid in open_ids) {
        t_d <- node_tot_dist[[nid]]
        h_d <- node_h_dist[[nid]]
        if (t_d < best_total) {
          best_total <- t_d
          best_h <- h_d
          best_id <- nid
        } else if (t_d == best_total) {
          if (h_d < best_h) {
            best_h <- h_d
            best_id <- nid
          }
        }
      }
      
      if (is.null(best_id) || best_total == Inf) break
      
      rm(list = best_id, envir = open_set)
      closed_set[[best_id]] <- TRUE
      visited_order <- c(visited_order, best_id)
      
      if (best_id == target_id) {
        target_reached <- TRUE
        break
      }
      
      curr_coords <- r_id_to_coord(best_id)
      curr_dist <- node_dist[[best_id]]
      curr_dir <- node_dir[[best_id]]
      
      nbrs <- r_get_neighbors(curr_coords[1], curr_coords[2], rows, cols, walls_set)
      for (nbr_id in nbrs) {
        if (exists(nbr_id, envir = closed_set)) next
        
        nbr_coords <- r_id_to_coord(nbr_id)
        turn <- r_get_turn_distance(curr_coords[1], curr_coords[2], nbr_coords[1], nbr_coords[2], curr_dir)
        weight <- if (exists(nbr_id, envir = weights_set)) 15 else 0
        
        if (!exists(nbr_id, envir = node_h_dist)) {
          node_h_dist[[nbr_id]] <- r_manhattan_distance(nbr_coords[1], nbr_coords[2], target_coords[1], target_coords[2])
        }
        
        cand_dist <- curr_dist + weight + turn$cost
        prev_cand_dist <- if (exists(nbr_id, envir = node_dist)) node_dist[[nbr_id]] else Inf
        
        if (cand_dist < prev_cand_dist) {
          node_dist[[nbr_id]] <- cand_dist
          node_tot_dist[[nbr_id]] <- cand_dist + node_h_dist[[nbr_id]]
          node_prev[[nbr_id]] <- best_id
          node_dir[[nbr_id]] <- turn$dir
          open_set[[nbr_id]] <- TRUE
        }
      }
    }
  }
  
  # --------------------------------------------------------------------------
  # 4. BIDIRECTIONAL SEARCH
  # --------------------------------------------------------------------------
  else if (algorithm == "bidirectional") {
    node_dist[[start_id]] <- 0
    node_dir[[start_id]] <- "right"
    node_other_dist[[target_id]] <- 0
    node_other_dir[[target_id]] <- "left"
    
    unvis_one <- new.env(hash = TRUE, parent = emptyenv())
    unvis_two <- new.env(hash = TRUE, parent = emptyenv())
    
    for (r in 0:(rows - 1)) {
      for (c in 0:(cols - 1)) {
        nid <- r_coord_to_id(r, c)
        if (!exists(nid, envir = walls_set)) {
          unvis_one[[nid]] <- TRUE
          unvis_two[[nid]] <- TRUE
        }
      }
    }
    
    vis_one <- new.env(hash = TRUE, parent = emptyenv())
    vis_two <- new.env(hash = TRUE, parent = emptyenv())
    
    while (length(ls(unvis_one)) > 0 && length(ls(unvis_two)) > 0) {
      # Forward frontier min
      min_d1 <- Inf
      curr_one <- NULL
      for (nid in ls(unvis_one)) {
        d <- if (exists(nid, envir = node_dist)) node_dist[[nid]] else Inf
        if (d < min_d1) {
          min_d1 <- d
          curr_one <- nid
        }
      }
      
      # Backward frontier min
      min_d2 <- Inf
      curr_two <- NULL
      for (nid in ls(unvis_two)) {
        d <- if (exists(nid, envir = node_other_dist)) node_other_dist[[nid]] else Inf
        if (d < min_d2) {
          min_d2 <- d
          curr_two <- nid
        }
      }
      
      if (is.null(curr_one) || is.null(curr_two) || min_d1 == Inf || min_d2 == Inf) break
      
      rm(list = curr_one, envir = unvis_one)
      rm(list = curr_two, envir = unvis_two)
      
      visited_order <- c(visited_order, curr_one, curr_two)
      vis_one[[curr_one]] <- TRUE
      vis_two[[curr_two]] <- TRUE
      
      # Collision detection
      if (exists(curr_one, envir = vis_two)) {
        middle_node_id <- curr_one
        target_reached <- TRUE
        break
      }
      if (exists(curr_two, envir = vis_one)) {
        middle_node_id <- curr_two
        target_reached <- TRUE
        break
      }
      if (curr_one == curr_two) {
        middle_node_id <- curr_one
        target_reached <- TRUE
        break
      }
      
      # Update forward neighbors
      c1 <- r_id_to_coord(curr_one)
      d1 <- node_dist[[curr_one]]
      dir1 <- node_dir[[curr_one]]
      for (nbr_id in r_get_neighbors(c1[1], c1[2], rows, cols, walls_set)) {
        if (exists(nbr_id, envir = unvis_one)) {
          c_nbr <- r_id_to_coord(nbr_id)
          turn <- r_get_turn_distance(c1[1], c1[2], c_nbr[1], c_nbr[2], dir1)
          wt <- if (exists(nbr_id, envir = weights_set)) 15 else 0
          cand <- d1 + turn$cost + wt
          prev_cand <- if (exists(nbr_id, envir = node_dist)) node_dist[[nbr_id]] else Inf
          if (cand < prev_cand) {
            node_dist[[nbr_id]] <- cand
            node_prev[[nbr_id]] <- curr_one
            node_dir[[nbr_id]] <- turn$dir
          }
        }
      }
      
      # Update backward neighbors
      c2 <- r_id_to_coord(curr_two)
      d2 <- node_other_dist[[curr_two]]
      dir2 <- node_other_dir[[curr_two]]
      for (nbr_id in r_get_neighbors(c2[1], c2[2], rows, cols, walls_set)) {
        if (exists(nbr_id, envir = unvis_two)) {
          c_nbr <- r_id_to_coord(nbr_id)
          turn <- r_get_turn_distance(c2[1], c2[2], c_nbr[1], c_nbr[2], dir2)
          wt <- if (exists(nbr_id, envir = weights_set)) 15 else 0
          cand <- d2 + turn$cost + wt
          prev_cand <- if (exists(nbr_id, envir = node_other_dist)) node_other_dist[[nbr_id]] else Inf
          if (cand < prev_cand) {
            node_other_dist[[nbr_id]] <- cand
            node_other_prev[[nbr_id]] <- curr_two
            node_other_dir[[nbr_id]] <- turn$dir
          }
        }
      }
    }
  }
  
  # --------------------------------------------------------------------------
  # 5. DIJKSTRA, GREEDY, SWARM, CONVERGENT SWARM
  # --------------------------------------------------------------------------
  else {
    node_dist[[start_id]] <- 0
    node_dir[[start_id]] <- "right"
    
    unvisited <- new.env(hash = TRUE, parent = emptyenv())
    for (r in 0:(rows - 1)) {
      for (c in 0:(cols - 1)) {
        nid <- r_coord_to_id(r, c)
        if (!exists(nid, envir = walls_set)) {
          unvisited[[nid]] <- TRUE
        }
      }
    }
    
    while (length(ls(unvisited)) > 0) {
      unvisited_ids <- ls(unvisited)
      min_dist <- Inf
      curr_id <- NULL
      
      for (nid in unvisited_ids) {
        d <- if (exists(nid, envir = node_dist)) node_dist[[nid]] else Inf
        if (d < min_dist) {
          min_dist <- d
          curr_id <- nid
        }
      }
      
      if (is.null(curr_id) || min_dist == Inf) break
      
      rm(list = curr_id, envir = unvisited)
      visited_order <- c(visited_order, curr_id)
      
      if (curr_id == target_id) {
        target_reached <- TRUE
        break
      }
      
      curr_coords <- r_id_to_coord(curr_id)
      curr_d <- node_dist[[curr_id]]
      curr_dir <- node_dir[[curr_id]]
      
      nbrs <- r_get_neighbors(curr_coords[1], curr_coords[2], rows, cols, walls_set)
      for (nbr_id in nbrs) {
        if (exists(nbr_id, envir = unvisited)) {
          nbr_coords <- r_id_to_coord(nbr_id)
          turn <- r_get_turn_distance(curr_coords[1], curr_coords[2], nbr_coords[1], nbr_coords[2], curr_dir)
          wt <- if (exists(nbr_id, envir = weights_set)) 15 else 0
          h <- r_manhattan_distance(nbr_coords[1], nbr_coords[2], target_coords[1], target_coords[2])
          
          # Exact formula switch matching weightedSearchAlgorithm.js
          cand_dist <- if (algorithm == "dijkstra") {
            curr_d + wt + turn$cost
          } else if (algorithm == "greedy") {
            wt + turn$cost + h
          } else if (algorithm == "CLA" || algorithm == "swarm") {
            wt_factor <- if (wt == 15) 15 else 1
            if (heuristic == "poweredManhattanDistance" || algorithm == "convergent_swarm") {
              curr_d + wt + turn$cost + (h^2)
            } else if (heuristic == "extraPoweredManhattanDistance") {
              curr_d + (turn$cost + wt_factor) * (h^7)
            } else {
              curr_d + (turn$cost + wt_factor) * h
            }
          } else if (algorithm == "convergent_swarm") {
            curr_d + wt + turn$cost + (h^2)
          } else {
            curr_d + wt + turn$cost
          }
          
          prev_cand <- if (exists(nbr_id, envir = node_dist)) node_dist[[nbr_id]] else Inf
          if (cand_dist < prev_cand) {
            node_dist[[nbr_id]] <- cand_dist
            node_prev[[nbr_id]] <- curr_id
            node_dir[[nbr_id]] <- turn$dir
          }
        }
      }
    }
  }
  
  # Path reconstruction
  shortest_path <- character(0)
  if (target_reached) {
    if (algorithm == "bidirectional" && nzchar(middle_node_id)) {
      # Meeting node to start
      curr <- middle_node_id
      while (!is.null(curr) && curr != "") {
        shortest_path <- c(curr, shortest_path)
        curr <- if (exists(curr, envir = node_prev)) node_prev[[curr]] else NULL
      }
      # Meeting node to target
      curr <- if (exists(middle_node_id, envir = node_other_prev)) node_other_prev[[middle_node_id]] else NULL
      while (!is.null(curr) && curr != "") {
        shortest_path <- c(shortest_path, curr)
        curr <- if (exists(curr, envir = node_other_prev)) node_other_prev[[curr]] else NULL
      }
    } else {
      curr <- target_id
      while (!is.null(curr) && curr != "") {
        shortest_path <- c(curr, shortest_path)
        curr <- if (exists(curr, envir = node_prev)) node_prev[[curr]] else NULL
      }
    }
  }
  
  # Convert maps to parallel character vectors for fast JS serialization
  p_ids <- ls(node_prev)
  p_vals <- character(length(p_ids))
  for (i in seq_along(p_ids)) p_vals[i] <- node_prev[[p_ids[i]]]
  
  d_ids <- ls(node_dir)
  d_vals <- character(length(d_ids))
  for (i in seq_along(d_ids)) d_vals[i] <- node_dir[[d_ids[i]]]
  
  # Add other_prev and other_dir for bidirectional
  if (algorithm == "bidirectional") {
    o_p_ids <- ls(node_other_prev)
    o_p_vals <- character(length(o_p_ids))
    for (i in seq_along(o_p_ids)) o_p_vals[i] <- node_other_prev[[o_p_ids[i]]]
    
    o_d_ids <- ls(node_other_dir)
    o_d_vals <- character(length(o_d_ids))
    for (i in seq_along(o_d_ids)) o_d_vals[i] <- node_other_dir[[o_d_ids[i]]]
  } else {
    o_p_ids <- character(0)
    o_p_vals <- character(0)
    o_d_ids <- character(0)
    o_d_vals <- character(0)
  }
  
  t1 <- Sys.time()
  elapsed_ms <- round(as.numeric(difftime(t1, t0, units = "secs")) * 1000, 2)
  
  list(
    success = target_reached,
    visited_order = visited_order,
    shortest_path = shortest_path,
    prev_ids = p_ids,
    prev_vals = p_vals,
    dir_ids = d_ids,
    dir_vals = d_vals,
    other_prev_ids = o_p_ids,
    other_prev_vals = o_p_vals,
    other_dir_ids = o_d_ids,
    other_dir_vals = o_d_vals,
    middle_node = middle_node_id,
    nodes_visited_count = length(visited_order),
    path_length = length(shortest_path),
    elapsed_ms = elapsed_ms
  )
}
