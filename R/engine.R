# ==============================================================================
# Pathfinding Visualizer: Optimized Vectorized Core R Engine
# Active-frontier O(1) swap-delete indexing + exact authentic algorithm rules
# ==============================================================================

r_coord_to_id <- function(r, c) {
  paste0(r, "-", c)
}

r_id_to_coord <- function(id) {
  parts <- as.integer(strsplit(id, "-", fixed = TRUE)[[1]])
  c(row = parts[1], col = parts[2])
}

r_turn_cost_dir <- function(dr, dc, dir_code) {
  # Direction codes: 1=up, 2=right, 3=down, 4=left
  if (is.na(dir_code) || dir_code == 0L) dir_code <- 2L
  if (dr == -1L) {
    cost <- if (dir_code == 1L) 1 else if (dir_code == 3L) 3 else 2
    return(c(cost, 1L))
  }
  if (dr == 1L) {
    cost <- if (dir_code == 3L) 1 else if (dir_code == 1L) 3 else 2
    return(c(cost, 3L))
  }
  if (dc == -1L) {
    cost <- if (dir_code == 4L) 1 else if (dir_code == 2L) 3 else 2
    return(c(cost, 4L))
  }
  if (dc == 1L) {
    cost <- if (dir_code == 2L) 1 else if (dir_code == 4L) 3 else 2
    return(c(cost, 2L))
  }
  c(1, dir_code)
}

r_dir_name <- function(code) {
  if (is.na(code) || code < 1L || code > 4L) return("")
  c("up", "right", "down", "left")[code]
}

r_flip_dir <- function(code) {
  if (is.na(code) || code < 1L || code > 4L) return(0L)
  c(3L, 4L, 1L, 2L)[code]
}

#' Core Single-Phase Pathfinding Solver in R
r_pathfind <- function(algorithm, heuristic = "manhattanDistance",
                       rows, cols, start_id, target_id,
                       walls = character(0), weights = character(0)) {
  t0 <- proc.time()[3]
  rows <- as.integer(rows)
  cols <- as.integer(cols)
  n_cells <- rows * cols

  empty_result <- function(elapsed = 0) {
    list(
      success = FALSE,
      visited_order = character(0),
      shortest_path = character(0),
      path_ids = character(0),
      path_dirs = character(0),
      target_dir = "",
      middle_node = "",
      cost = NULL,
      nodes_visited_count = 0L,
      path_length = NULL,
      elapsed_ms = elapsed
    )
  }

  if (is.null(start_id) || is.null(target_id) || !nzchar(start_id) || !nzchar(target_id) ||
      start_id == target_id || rows <= 0L || cols <= 0L) {
    return(empty_result(0))
  }

  id_to_idx <- function(id) {
    p <- as.integer(strsplit(id, "-", fixed = TRUE)[[1]])
    if (length(p) != 2L || anyNA(p)) return(NA_integer_)
    if (p[1] < 0L || p[1] >= rows || p[2] < 0L || p[2] >= cols) return(NA_integer_)
    p[1] * cols + p[2] + 1L
  }

  ids_to_idx_vec <- function(id_vec) {
    if (length(id_vec) == 0L) return(integer(0))
    id_vec <- id_vec[nzchar(id_vec)]
    if (length(id_vec) == 0L) return(integer(0))
    parts <- strsplit(id_vec, "-", fixed = TRUE)
    r_vals <- as.integer(vapply(parts, `[`, character(1), 1L))
    c_vals <- as.integer(vapply(parts, `[`, character(1), 2L))
    valid <- !is.na(r_vals) & !is.na(c_vals) & r_vals >= 0L & r_vals < rows & c_vals >= 0L & c_vals < cols
    r_vals[valid] * cols + c_vals[valid] + 1L
  }

  start_idx <- id_to_idx(start_id)
  target_idx <- id_to_idx(target_id)
  if (is.na(start_idx) || is.na(target_idx)) return(empty_result(0))

  all_idx <- seq_len(n_cells)
  all_r <- (all_idx - 1L) %/% cols
  all_c <- (all_idx - 1L) %% cols
  all_ids <- paste0(all_r, "-", all_c)

  wall_mask <- logical(n_cells)
  w_idx <- ids_to_idx_vec(walls)
  if (length(w_idx) > 0L) wall_mask[w_idx] <- TRUE
  wall_mask[start_idx] <- FALSE
  wall_mask[target_idx] <- FALSE

  weight_val <- numeric(n_cells)
  if (length(weights) > 0L && !(algorithm %in% c("bfs", "dfs"))) {
    wt_idx <- ids_to_idx_vec(weights)
    if (length(wt_idx) > 0L) {
      wt_idx <- wt_idx[!wall_mask[wt_idx]]
      weight_val[wt_idx] <- 15
    }
  }

  tr <- all_r[target_idx]
  tc <- all_c[target_idx]
  sr <- all_r[start_idx]
  sc <- all_c[start_idx]

  h_to_target <- abs(all_r - tr) + abs(all_c - tc)
  h_to_start  <- abs(all_r - sr) + abs(all_c - sc)

  visited_idx <- integer(n_cells)
  v_len <- 0L
  prev_idx <- integer(n_cells)
  dir_code <- integer(n_cells)
  dist_vec <- rep(Inf, n_cells)
  target_reached <- FALSE
  middle_idx <- NA_integer_

  other_prev <- integer(n_cells)
  other_dir <- integer(n_cells)
  other_dist <- rep(Inf, n_cells)

  # Precomputed turn-cost matrix indexed by [neighbor_k, curr_dir] for dr=c(-1,1,0,0), dc=c(0,0,-1,1)
  # Direction codes: 1=up, 2=right, 3=down, 4=left
  m_dir <- c(1L, 3L, 4L, 2L)
  k_turn_cost <- matrix(c(
    1, 3, 2, 2, # cdir = 1 (up)
    2, 2, 3, 1, # cdir = 2 (right)
    3, 1, 2, 2, # cdir = 3 (down)
    2, 2, 1, 3  # cdir = 4 (left)
  ), nrow = 4L, ncol = 4L)

  # 1. Breadth-First Search (BFS)
  if (algorithm == "bfs") {
    queue <- integer(n_cells)
    q_head <- 1L
    q_tail <- 1L
    queue[1L] <- start_idx
    explored <- logical(n_cells)
    explored[start_idx] <- TRUE

    dr_vec <- c(-1L, 0L, 1L, 0L)
    dc_vec <- c(0L, 1L, 0L, -1L)

    while (q_head <= q_tail) {
      curr <- queue[q_head]
      q_head <- q_head + 1L
      v_len <- v_len + 1L
      visited_idx[v_len] <- curr
      if (curr == target_idx) {
        target_reached <- TRUE
        break
      }
      cr <- all_r[curr]
      cc <- all_c[curr]
      for (k in 1:4) {
        nr <- cr + dr_vec[k]
        nc <- cc + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr] && !explored[nbr]) {
            explored[nbr] <- TRUE
            prev_idx[nbr] <- curr
            q_tail <- q_tail + 1L
            queue[q_tail] <- nbr
          }
        }
      }
    }
  }
  # 2. Depth-First Search (DFS)
  else if (algorithm == "dfs") {
    stack <- integer(n_cells * 4L)
    sp <- 1L
    stack[1L] <- start_idx
    explored <- logical(n_cells)

    dr_vec <- c(0L, 1L, 0L, -1L)
    dc_vec <- c(-1L, 0L, 1L, 0L)

    while (sp > 0L) {
      curr <- stack[sp]
      sp <- sp - 1L
      if (explored[curr]) next
      explored[curr] <- TRUE
      v_len <- v_len + 1L
      visited_idx[v_len] <- curr
      if (curr == target_idx) {
        target_reached <- TRUE
        break
      }
      cr <- all_r[curr]
      cc <- all_c[curr]
      for (k in 1:4) {
        nr <- cr + dr_vec[k]
        nc <- cc + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr] && !explored[nbr]) {
            prev_idx[nbr] <- curr
            sp <- sp + 1L
            stack[sp] <- nbr
          }
        }
      }
    }
  }
  # 3. A* Search (Active Frontier Array)
  else if (algorithm == "astar") {
    dist_vec[start_idx] <- 0
    total_vec <- rep(Inf, n_cells)
    total_vec[start_idx] <- 0
    dir_code[start_idx] <- 1L # "up" matching astar.js

    open_vec <- integer(n_cells)
    open_pos <- integer(n_cells)
    closed_mask <- logical(n_cells)
    open_vec[1L] <- start_idx
    open_pos[start_idx] <- 1L
    open_len <- 1L

    dr_vec <- c(-1L, 1L, 0L, 0L)
    dc_vec <- c(0L, 0L, -1L, 1L)

    while (open_len > 0L) {
      active <- open_vec[seq_len(open_len)]
      t_vals <- total_vec[active]
      min_t <- min(t_vals)
      if (!is.finite(min_t)) break
      tied_slots <- which(t_vals == min_t)
      best_slot <- if (length(tied_slots) == 1L) {
        tied_slots
      } else {
        h_vals <- h_to_target[active[tied_slots]]
        min_h <- min(h_vals)
        h_tied <- tied_slots[h_vals == min_h]
        if (length(h_tied) == 1L) h_tied else h_tied[which.min(active[h_tied])]
      }
      curr <- active[best_slot]

      last_u <- open_vec[open_len]
      open_vec[best_slot] <- last_u
      open_pos[last_u] <- best_slot
      open_pos[curr] <- 0L
      open_len <- open_len - 1L

      closed_mask[curr] <- TRUE
      v_len <- v_len + 1L
      visited_idx[v_len] <- curr

      if (curr == target_idx) {
        target_reached <- TRUE
        break
      }

      cr <- all_r[curr]
      cc <- all_c[curr]
      cd <- dist_vec[curr]
      cdir <- dir_code[curr]

      for (k in 1:4) {
        nr <- cr + dr_vec[k]
        nc <- cc + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr] && !closed_mask[nbr]) {
            cand <- cd + weight_val[nbr] + k_turn_cost[k, cdir]
            if (cand < dist_vec[nbr]) {
              dist_vec[nbr] <- cand
              total_vec[nbr] <- cand + h_to_target[nbr]
              prev_idx[nbr] <- curr
              dir_code[nbr] <- m_dir[k]
              if (open_pos[nbr] == 0L) {
                open_len <- open_len + 1L
                open_vec[open_len] <- nbr
                open_pos[nbr] <- open_len
              }
            }
          }
        }
      }
    }
  }
  # 4. Bidirectional Swarm Search (Dual Active Frontier Arrays)
  else if (algorithm == "bidirectional") {
    dist_vec[start_idx] <- 0
    dir_code[start_idx] <- 2L # "right"
    other_dist[target_idx] <- 0
    other_dir[target_idx] <- 4L # "left"

    open1 <- integer(n_cells); pos1 <- integer(n_cells)
    open2 <- integer(n_cells); pos2 <- integer(n_cells)
    closed_one <- logical(n_cells)
    closed_two <- logical(n_cells)
    open1[1L] <- start_idx; pos1[start_idx] <- 1L; len1 <- 1L
    open2[1L] <- target_idx; pos2[target_idx] <- 1L; len2 <- 1L

    dr_vec <- c(-1L, 1L, 0L, 0L)
    dc_vec <- c(0L, 0L, -1L, 1L)

    while (len1 > 0L && len2 > 0L) {
      a1 <- open1[seq_len(len1)]
      d1_vals <- dist_vec[a1]
      min_d1 <- min(d1_vals)
      t1 <- which(d1_vals == min_d1)
      s1 <- if (length(t1) == 1L) t1 else t1[which.min(a1[t1])]
      c1 <- a1[s1]

      a2 <- open2[seq_len(len2)]
      d2_vals <- other_dist[a2]
      min_d2 <- min(d2_vals)
      t2 <- which(d2_vals == min_d2)
      s2 <- if (length(t2) == 1L) t2 else t2[which.min(a2[t2])]
      c2 <- a2[s2]

      if (!is.finite(min_d1) || !is.finite(min_d2)) break

      last1 <- open1[len1]; open1[s1] <- last1; pos1[last1] <- s1; pos1[c1] <- 0L; len1 <- len1 - 1L
      last2 <- open2[len2]; open2[s2] <- last2; pos2[last2] <- s2; pos2[c2] <- 0L; len2 <- len2 - 1L

      closed_one[c1] <- TRUE
      closed_two[c2] <- TRUE

      v_len <- v_len + 1L
      visited_idx[v_len] <- c1
      v_len <- v_len + 1L
      visited_idx[v_len] <- c2

      if (closed_two[c1]) {
        middle_idx <- c1
        target_reached <- TRUE
        break
      } else if (closed_one[c2]) {
        middle_idx <- c2
        target_reached <- TRUE
        break
      } else if (c1 == c2) {
        middle_idx <- c1
        target_reached <- TRUE
        break
      }

      # Forward expansion
      r1 <- all_r[c1]; col1 <- all_c[c1]; d1 <- dist_vec[c1]; dir1 <- dir_code[c1]
      for (k in 1:4) {
        nr <- r1 + dr_vec[k]; nc <- col1 + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr] && !closed_one[nbr]) {
            wf <- if (weight_val[nbr] == 15) 15 else 1
            cand <- d1 + (wf + k_turn_cost[k, dir1]) * h_to_target[nbr]
            if (cand < dist_vec[nbr]) {
              dist_vec[nbr] <- cand
              prev_idx[nbr] <- c1
              dir_code[nbr] <- m_dir[k]
              if (pos1[nbr] == 0L) {
                len1 <- len1 + 1L
                open1[len1] <- nbr
                pos1[nbr] <- len1
              }
            }
          }
        }
      }

      # Backward expansion
      r2 <- all_r[c2]; col2 <- all_c[c2]; d2 <- other_dist[c2]; dir2 <- other_dir[c2]
      for (k in 1:4) {
        nr <- r2 + dr_vec[k]; nc <- col2 + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr] && !closed_two[nbr]) {
            wf <- if (weight_val[nbr] == 15) 15 else 1
            cand <- d2 + (wf + k_turn_cost[k, dir2]) * h_to_start[nbr]
            if (cand < other_dist[nbr]) {
              other_dist[nbr] <- cand
              other_prev[nbr] <- c2
              other_dir[nbr] <- m_dir[k]
              if (pos2[nbr] == 0L) {
                len2 <- len2 + 1L
                open2[len2] <- nbr
                pos2[nbr] <- len2
              }
            }
          }
        }
      }
    }
  }
  # 5. Dijkstra, Greedy Best-First, Swarm, Convergent Swarm (Active Frontier Array)
  else {
    dist_vec[start_idx] <- 0
    dir_code[start_idx] <- 2L # "right"

    # Integer mode code outside inner loop:
    # 1=dijkstra, 2=greedy, 3=swarm_pow2, 4=convergent_swarm, 5=swarm
    algo_mode <- if (algorithm == "dijkstra") {
      1L
    } else if (algorithm == "greedy") {
      2L
    } else if (algorithm == "convergent_swarm" ||
               ((algorithm == "CLA" || algorithm == "swarm") && heuristic == "extraPoweredManhattanDistance")) {
      4L
    } else if ((algorithm == "CLA" || algorithm == "swarm") && heuristic == "poweredManhattanDistance") {
      3L
    } else if (algorithm == "CLA" || algorithm == "swarm") {
      5L
    } else {
      1L
    }

    open_vec <- integer(n_cells)
    open_pos <- integer(n_cells)
    closed_mask <- logical(n_cells)
    open_vec[1L] <- start_idx
    open_pos[start_idx] <- 1L
    open_len <- 1L

    dr_vec <- c(-1L, 1L, 0L, 0L)
    dc_vec <- c(0L, 0L, -1L, 1L)

    while (open_len > 0L) {
      active <- open_vec[seq_len(open_len)]
      d_vals <- dist_vec[active]
      min_d <- min(d_vals)
      if (!is.finite(min_d)) break
      tied <- which(d_vals == min_d)
      best_slot <- if (length(tied) == 1L) tied else tied[which.min(active[tied])]
      curr <- active[best_slot]

      last_u <- open_vec[open_len]
      open_vec[best_slot] <- last_u
      open_pos[last_u] <- best_slot
      open_pos[curr] <- 0L
      open_len <- open_len - 1L

      closed_mask[curr] <- TRUE
      v_len <- v_len + 1L
      visited_idx[v_len] <- curr

      if (curr == target_idx) {
        target_reached <- TRUE
        break
      }

      cr <- all_r[curr]
      cc <- all_c[curr]
      cd <- dist_vec[curr]
      cdir <- dir_code[curr]

      for (k in 1:4) {
        nr <- cr + dr_vec[k]
        nc <- cc + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr] && !closed_mask[nbr]) {
            t_cost <- k_turn_cost[k, cdir]
            wt <- weight_val[nbr]
            cand <- if (algo_mode == 1L) {
              cd + wt + t_cost
            } else if (algo_mode == 2L) {
              wt + t_cost + h_to_target[nbr]
            } else if (algo_mode == 4L) {
              wf <- if (wt == 15) 15 else 1
              cd + (t_cost + wf) * (h_to_target[nbr] ^ 7)
            } else if (algo_mode == 5L) {
              wf <- if (wt == 15) 15 else 1
              cd + (t_cost + wf) * h_to_target[nbr]
            } else {
              cd + wt + t_cost + (h_to_target[nbr] ^ 2)
            }

            if (cand < dist_vec[nbr]) {
              dist_vec[nbr] <- cand
              prev_idx[nbr] <- curr
              dir_code[nbr] <- m_dir[k]
              if (open_pos[nbr] == 0L) {
                open_len <- open_len + 1L
                open_vec[open_len] <- nbr
                open_pos[nbr] <- open_len
              }
            }
          }
        }
      }
    }
  }

  visited_order <- if (v_len > 0L) all_ids[visited_idx[seq_len(v_len)]] else character(0)

  # Reconstruct path nodes (intermediate cells) + full shortest_path
  path_ids <- character(0)
  path_dirs <- character(0)
  shortest_path <- character(0)
  target_dir <- ""
  cost_val <- NULL

  if (target_reached) {
    if (algorithm == "bidirectional" && !is.na(middle_idx)) {
      if (middle_idx == target_idx) {
        # Forward frontier reached target directly
        mid_nodes <- integer(0)
        mid_dirs <- integer(0)
        curr <- prev_idx[target_idx]
        guard <- 0L
        while (curr > 0L && curr != start_idx && guard < n_cells) {
          mid_nodes <- c(curr, mid_nodes)
          mid_dirs <- c(dir_code[curr], mid_dirs)
          curr <- prev_idx[curr]
          guard <- guard + 1L
        }
        path_ids <- all_ids[mid_nodes]
        path_dirs <- vapply(mid_dirs, r_dir_name, character(1))
        shortest_path <- c(start_id, path_ids, target_id)
        target_dir <- r_dir_name(dir_code[target_idx])
      } else if (middle_idx == start_idx) {
        # Backward frontier reached start directly
        bwd_nodes <- integer(0)
        bwd_dirs <- integer(0)
        prev_bwd <- start_idx
        curr2 <- other_prev[start_idx]
        if (curr2 == target_idx) {
          t_td <- r_turn_cost_dir(all_r[target_idx] - all_r[start_idx], all_c[target_idx] - all_c[start_idx], 2L)
          dir_code[target_idx] <- as.integer(t_td[2])
        }
        guard <- 0L
        while (curr2 > 0L && curr2 != target_idx && guard < n_cells) {
          step_td <- r_turn_cost_dir(all_r[curr2] - all_r[prev_bwd], all_c[curr2] - all_c[prev_bwd], 2L)
          bwd_nodes <- c(bwd_nodes, curr2)
          bwd_dirs <- c(bwd_dirs, as.integer(step_td[2]))
          if (other_prev[curr2] == target_idx) {
            t_td <- r_turn_cost_dir(all_r[target_idx] - all_r[curr2], all_c[target_idx] - all_c[curr2], 2L)
            dir_code[target_idx] <- as.integer(t_td[2])
          }
          prev_bwd <- curr2
          curr2 <- other_prev[curr2]
          guard <- guard + 1L
        }
        path_ids <- all_ids[bwd_nodes]
        path_dirs <- vapply(bwd_dirs, r_dir_name, character(1))
        shortest_path <- c(start_id, path_ids, target_id)
        target_dir <- r_dir_name(dir_code[target_idx])
      } else {
        # Standard middle meeting node
        m_prev <- prev_idx[middle_idx]
        if (m_prev > 0L) {
          m_td <- r_turn_cost_dir(all_r[middle_idx] - all_r[m_prev], all_c[middle_idx] - all_c[m_prev], dir_code[m_prev])
          dir_code[middle_idx] <- as.integer(m_td[2])
        }
        fwd_nodes <- integer(0)
        fwd_dirs <- integer(0)
        curr <- prev_idx[middle_idx]
        guard <- 0L
        while (curr > 0L && curr != start_idx && guard < n_cells) {
          fwd_nodes <- c(curr, fwd_nodes)
          fwd_dirs <- c(dir_code[curr], fwd_dirs)
          curr <- prev_idx[curr]
          guard <- guard + 1L
        }
        fwd_nodes <- c(fwd_nodes, middle_idx)
        fwd_dirs <- c(fwd_dirs, dir_code[middle_idx])

        bwd_nodes <- integer(0)
        bwd_dirs <- integer(0)
        prev_bwd <- middle_idx
        curr2 <- other_prev[middle_idx]
        if (curr2 == target_idx) {
          t_td <- r_turn_cost_dir(all_r[target_idx] - all_r[middle_idx], all_c[target_idx] - all_c[middle_idx], 2L)
          dir_code[target_idx] <- as.integer(t_td[2])
        }
        guard <- 0L
        while (curr2 > 0L && curr2 != target_idx && guard < n_cells) {
          step_td <- r_turn_cost_dir(all_r[curr2] - all_r[prev_bwd], all_c[curr2] - all_c[prev_bwd], 2L)
          bwd_nodes <- c(bwd_nodes, curr2)
          bwd_dirs <- c(bwd_dirs, as.integer(step_td[2]))
          if (other_prev[curr2] == target_idx) {
            t_td <- r_turn_cost_dir(all_r[target_idx] - all_r[curr2], all_c[target_idx] - all_c[curr2], 2L)
            dir_code[target_idx] <- as.integer(t_td[2])
          }
          prev_bwd <- curr2
          curr2 <- other_prev[curr2]
          guard <- guard + 1L
        }

        mid_all <- c(fwd_nodes, bwd_nodes)
        mid_dirs <- c(fwd_dirs, bwd_dirs)
        path_ids <- all_ids[mid_all]
        path_dirs <- vapply(mid_dirs, r_dir_name, character(1))
        shortest_path <- c(start_id, path_ids, target_id)
        target_dir <- r_dir_name(dir_code[target_idx])
      }
      total_bi <- dist_vec[middle_idx] + other_dist[middle_idx]
      if (is.finite(total_bi)) cost_val <- total_bi
    } else {
      mid_nodes <- integer(0)
      mid_dirs <- integer(0)
      curr <- prev_idx[target_idx]
      guard <- 0L
      while (curr > 0L && curr != start_idx && guard < n_cells) {
        mid_nodes <- c(curr, mid_nodes)
        mid_dirs <- c(dir_code[curr], mid_dirs)
        curr <- prev_idx[curr]
        guard <- guard + 1L
      }
      path_ids <- all_ids[mid_nodes]
      path_dirs <- vapply(mid_dirs, r_dir_name, character(1))
      shortest_path <- c(start_id, path_ids, target_id)
      target_dir <- r_dir_name(dir_code[target_idx])

      if (algorithm %in% c("dijkstra", "astar")) {
        if (is.finite(dist_vec[target_idx])) cost_val <- dist_vec[target_idx]
      }
    }
  }

  elapsed_ms <- round((proc.time()[3] - t0) * 1000, 2)
  steps_count <- if (target_reached) length(path_ids) + 1L else NULL

  list(
    success = target_reached,
    visited_order = visited_order,
    shortest_path = shortest_path,
    path_ids = path_ids,
    path_dirs = path_dirs,
    target_dir = target_dir,
    middle_node = if (!is.na(middle_idx)) all_ids[middle_idx] else "",
    cost = cost_val,
    nodes_visited_count = length(unique(visited_order)),
    path_length = steps_count,
    elapsed_ms = elapsed_ms
  )
}

#' Solve single or two-phase (Bomb/Object) pathfinding completely in R
r_solve_board <- function(algorithm, heuristic = "manhattanDistance",
                          rows, cols, start_id, target_id, object_id = NULL,
                          walls = character(0), weights = character(0)) {
  has_object <- !is.null(object_id) && nzchar(object_id) && algorithm != "bidirectional"
  is_unweighted <- algorithm %in% c("bfs", "dfs")
  search_type <- if (is_unweighted) "unweighted" else "weighted"

  if (!has_object) {
    res <- r_pathfind(algorithm, heuristic, rows, cols, start_id, target_id, walls, weights)
    return(list(
      has_object = FALSE,
      search_type = search_type,
      bidirectional = (algorithm == "bidirectional"),
      success = res$success,
      phase1 = list(
        visited = res$visited_order,
        path_ids = res$path_ids,
        path_dirs = res$path_dirs,
        target_dir = res$target_dir
      ),
      phase2 = NULL,
      nodes_visited = res$nodes_visited_count,
      path_steps = res$path_length,
      cost = res$cost,
      elapsed_ms = res$elapsed_ms
    ))
  }

  # Phase 1: Start -> Bomb (Object)
  p1 <- r_pathfind(algorithm, heuristic, rows, cols, start_id, object_id, walls, weights)
  if (!p1$success) {
    return(list(
      has_object = TRUE,
      search_type = search_type,
      bidirectional = FALSE,
      success = FALSE,
      phase1 = list(
        visited = p1$visited_order,
        path_ids = character(0),
        path_dirs = character(0),
        target_dir = ""
      ),
      phase2 = NULL,
      nodes_visited = p1$nodes_visited_count,
      path_steps = NULL,
      cost = NULL,
      elapsed_ms = p1$elapsed_ms
    ))
  }

  # Phase 2: Bomb (Object) -> Target
  p2 <- r_pathfind(algorithm, heuristic, rows, cols, object_id, target_id, walls, weights)
  total_ms <- round(p1$elapsed_ms + p2$elapsed_ms, 2)

  list(
    has_object = TRUE,
    search_type = search_type,
    bidirectional = FALSE,
    success = p2$success,
    phase1 = list(
      visited = p1$visited_order,
      path_ids = p1$path_ids,
      path_dirs = p1$path_dirs,
      target_dir = p1$target_dir
    ),
    phase2 = list(
      visited = p2$visited_order,
      path_ids = p2$path_ids,
      path_dirs = p2$path_dirs,
      target_dir = p2$target_dir
    ),
    nodes_visited = length(unique(c(p1$visited_order, p2$visited_order))),
    path_steps = if (p2$success) length(p1$path_ids) + 1L + length(p2$path_ids) + 1L else NULL,
    cost = NULL,
    elapsed_ms = total_ms
  )
}
