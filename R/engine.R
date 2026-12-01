# ==============================================================================
# Pathfinding Visualizer: Optimized Vectorized Core R Engine
# Authentic implementations with (cell, heading) state-space optimality for
# turn-cost Dijkstra/A*, unified telemetry, and exact traversal cost tracking.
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

r_path_step_dirs_and_cost <- function(path_cells, all_r, all_c,
                                      init_dir = 2L, weighted = TRUE) {
  n_p <- length(path_cells)
  if (n_p <= 1L) {
    return(list(
      path_dirs = character(0),
      target_dir = "",
      actual_cost = if (n_p == 1L) 0 else NULL
    ))
  }

  step_dirs <- character(n_p - 1L)
  cur_dir <- init_dir
  total_cost <- 0

  for (i in seq_len(n_p - 1L)) {
    u <- path_cells[i]
    v <- path_cells[i + 1L]
    dr <- all_r[v] - all_r[u]
    dc <- all_c[v] - all_c[u]
    td <- r_turn_cost_dir(dr, dc, cur_dir)
    step_dirs[i] <- r_dir_name(as.integer(td[2L]))
    if (weighted) {
      total_cost <- total_cost + td[1L]
      cur_dir <- as.integer(td[2L])
    } else {
      total_cost <- total_cost + 1
    }
  }

  list(
    path_dirs = if (n_p > 2L) step_dirs[seq_len(n_p - 2L)] else character(0),
    target_dir = step_dirs[n_p - 1L],
    actual_cost = total_cost
  )
}

#' Core Single-Phase Pathfinding Solver in R
r_pathfind <- function(algorithm, heuristic = "manhattanDistance",
                       rows, cols, start_id, target_id,
                       walls = character(0)) {
  t0 <- proc.time()[3]
  rows <- as.integer(rows)
  cols <- as.integer(cols)
  n_cells <- rows * cols
  is_unweighted <- algorithm %in% c("bfs", "dfs")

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
      actual_cost = NULL,
      nodes_discovered = 0L,
      nodes_visited_count = 0L,
      nodes_expanded = 0L,
      frontier_remaining = 0L,
      peak_frontier = 0L,
      path_length = NULL,
      elapsed_ms = elapsed
    )
  }

  if (is.null(start_id) || is.null(target_id) || !nzchar(start_id) || !nzchar(target_id) ||
      rows <= 0L || cols <= 0L) {
    return(empty_result(0))
  }

  id_to_idx <- function(id) {
    p <- suppressWarnings(as.integer(strsplit(id, "-", fixed = TRUE)[[1]]))
    if (length(p) != 2L || anyNA(p)) return(NA_integer_)
    if (p[1] < 0L || p[1] >= rows || p[2] < 0L || p[2] >= cols) return(NA_integer_)
    p[1] * cols + p[2] + 1L
  }

  ids_to_idx_vec <- function(id_vec) {
    if (length(id_vec) == 0L) return(integer(0))
    id_vec <- id_vec[nzchar(id_vec)]
    if (length(id_vec) == 0L) return(integer(0))
    parts <- strsplit(id_vec, "-", fixed = TRUE)
    r_vals <- suppressWarnings(as.integer(vapply(parts, `[`, character(1), 1L)))
    c_vals <- suppressWarnings(as.integer(vapply(parts, `[`, character(1), 2L)))
    valid <- !is.na(r_vals) & !is.na(c_vals) & r_vals >= 0L & r_vals < rows & c_vals >= 0L & c_vals < cols
    r_vals[valid] * cols + c_vals[valid] + 1L
  }

  start_idx <- id_to_idx(start_id)
  target_idx <- id_to_idx(target_id)
  if (is.na(start_idx) || is.na(target_idx)) return(empty_result(0))

  # Trivial zero-step case: start == target
  if (start_idx == target_idx) {
    elapsed_ms <- round((proc.time()[3] - t0) * 1000, 2)
    return(list(
      success = TRUE,
      visited_order = c(start_id),
      shortest_path = c(start_id),
      path_ids = character(0),
      path_dirs = character(0),
      target_dir = "",
      middle_node = if (algorithm == "bidirectional") start_id else "",
      cost = if (is_unweighted) NULL else 0,
      actual_cost = 0,
      nodes_discovered = 1L,
      nodes_visited_count = 1L,
      nodes_expanded = 0L,
      frontier_remaining = 0L,
      peak_frontier = 1L,
      path_length = 0L,
      elapsed_ms = elapsed_ms
    ))
  }

  all_idx <- seq_len(n_cells)
  all_r <- (all_idx - 1L) %/% cols
  all_c <- (all_idx - 1L) %% cols
  all_ids <- paste0(all_r, "-", all_c)

  wall_mask <- logical(n_cells)
  w_idx <- ids_to_idx_vec(walls)
  if (length(w_idx) > 0L) wall_mask[w_idx] <- TRUE
  wall_mask[start_idx] <- FALSE
  wall_mask[target_idx] <- FALSE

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

  discovered_count <- 1L
  expanded_count <- 0L
  frontier_remaining <- 0L
  peak_frontier <- 1L
  path_cells <- integer(0)

  # Precomputed turn-cost matrix indexed by [neighbor_k, curr_dir] for dr=c(-1,1,0,0), dc=c(0,0,-1,1)
  # Direction codes: 1=up, 2=right, 3=down, 4=left
  m_dir <- c(1L, 3L, 4L, 2L)
  k_turn_cost <- matrix(c(
    1, 3, 2, 2, # cdir = 1 (up)
    2, 2, 3, 1, # cdir = 2 (right)
    3, 1, 2, 2, # cdir = 3 (down)
    2, 2, 1, 3  # cdir = 4 (left)
  ), nrow = 4L, ncol = 4L)

  init_dir <- if (algorithm == "astar") 1L else 2L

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
      expanded_count <- expanded_count + 1L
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
            discovered_count <- discovered_count + 1L
            prev_idx[nbr] <- curr
            q_tail <- q_tail + 1L
            queue[q_tail] <- nbr
          }
        }
      }
      q_sz <- q_tail - q_head + 1L
      if (q_sz > peak_frontier) peak_frontier <- q_sz
    }
    frontier_remaining <- max(0L, q_tail - q_head + 1L)
  }
  # 2. Depth-First Search (DFS)
  else if (algorithm == "dfs") {
    stack <- integer(n_cells * 4L)
    sp <- 1L
    stack[1L] <- start_idx
    explored <- logical(n_cells)
    discovered_mask <- logical(n_cells)
    discovered_mask[start_idx] <- TRUE

    dr_vec <- c(0L, 1L, 0L, -1L)
    dc_vec <- c(-1L, 0L, 1L, 0L)

    while (sp > 0L) {
      curr <- stack[sp]
      sp <- sp - 1L
      if (explored[curr]) next
      explored[curr] <- TRUE
      v_len <- v_len + 1L
      visited_idx[v_len] <- curr
      expanded_count <- expanded_count + 1L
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
            if (!discovered_mask[nbr]) {
              discovered_mask[nbr] <- TRUE
              discovered_count <- discovered_count + 1L
            }
            prev_idx[nbr] <- curr
            sp <- sp + 1L
            stack[sp] <- nbr
          }
        }
      }
      if (sp > peak_frontier) peak_frontier <- sp
    }
    frontier_remaining <- sp
  }
  # 3. Optimal (cell, heading) state-space solvers: Dijkstra & A*
  else if (algorithm %in% c("dijkstra", "astar")) {
    use_h <- (algorithm == "astar")
    n_states <- n_cells * 4L
    dist_st <- rep(Inf, n_states)
    f_st <- if (use_h) rep(Inf, n_states) else NULL
    prev_st <- integer(n_states)
    closed_st <- logical(n_states)
    cell_visited <- logical(n_cells)
    cell_discovered <- logical(n_cells)
    cell_discovered[start_idx] <- TRUE

    open_vec <- integer(n_states)
    open_pos <- integer(n_states)
    st0 <- (start_idx - 1L) * 4L + init_dir
    dist_st[st0] <- 0
    if (use_h) f_st[st0] <- h_to_target[start_idx]
    open_vec[1L] <- st0
    open_pos[st0] <- 1L
    open_len <- 1L

    dr_vec <- c(-1L, 1L, 0L, 0L)
    dc_vec <- c(0L, 0L, -1L, 1L)
    target_st <- NA_integer_

    while (open_len > 0L) {
      active <- open_vec[seq_len(open_len)]
      if (use_h) {
        f_vals <- f_st[active]
        min_f <- min(f_vals)
        if (!is.finite(min_f)) break
        tied <- which(f_vals == min_f)
        best_slot <- if (length(tied) == 1L) {
          tied
        } else {
          cells_t <- ((active[tied] - 1L) %/% 4L) + 1L
          h_vals <- h_to_target[cells_t]
          min_h <- min(h_vals)
          h_tied <- tied[h_vals == min_h]
          if (length(h_tied) == 1L) h_tied else h_tied[which.min(active[h_tied])]
        }
      } else {
        d_vals <- dist_st[active]
        min_d <- min(d_vals)
        if (!is.finite(min_d)) break
        tied <- which(d_vals == min_d)
        best_slot <- if (length(tied) == 1L) tied else tied[which.min(active[tied])]
      }

      u_st <- active[best_slot]
      last_u <- open_vec[open_len]
      open_vec[best_slot] <- last_u
      open_pos[last_u] <- best_slot
      open_pos[u_st] <- 0L
      open_len <- open_len - 1L

      closed_st[u_st] <- TRUE
      expanded_count <- expanded_count + 1L

      curr <- ((u_st - 1L) %/% 4L) + 1L
      cdir <- ((u_st - 1L) %% 4L) + 1L
      if (!cell_visited[curr]) {
        cell_visited[curr] <- TRUE
        v_len <- v_len + 1L
        visited_idx[v_len] <- curr
      }

      if (curr == target_idx) {
        target_reached <- TRUE
        target_st <- u_st
        break
      }

      cr <- all_r[curr]
      cc <- all_c[curr]
      cd <- dist_st[u_st]

      for (k in 1:4) {
        nr <- cr + dr_vec[k]
        nc <- cc + dc_vec[k]
        if (nr >= 0L && nr < rows && nc >= 0L && nc < cols) {
          nbr <- nr * cols + nc + 1L
          if (!wall_mask[nbr]) {
            ndir <- m_dir[k]
            nst <- (nbr - 1L) * 4L + ndir
            if (!closed_st[nst]) {
              cand <- cd + k_turn_cost[k, cdir]
              if (cand < dist_st[nst]) {
                dist_st[nst] <- cand
                if (use_h) f_st[nst] <- cand + h_to_target[nbr]
                prev_st[nst] <- u_st
                if (!cell_discovered[nbr]) {
                  cell_discovered[nbr] <- TRUE
                  discovered_count <- discovered_count + 1L
                }
                if (open_pos[nst] == 0L) {
                  open_len <- open_len + 1L
                  open_vec[open_len] <- nst
                  open_pos[nst] <- open_len
                }
              }
            }
          }
        }
      }
      if (open_len > peak_frontier) peak_frontier <- open_len
    }

    frontier_remaining <- open_len
    if (target_reached && !is.na(target_st)) {
      rev_cells <- integer(0)
      cur_st <- target_st
      guard <- 0L
      while (cur_st > 0L && guard <= n_states) {
        rev_cells <- c(((cur_st - 1L) %/% 4L) + 1L, rev_cells)
        if (cur_st == st0) break
        cur_st <- prev_st[cur_st]
        guard <- guard + 1L
      }
      path_cells <- rev_cells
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
    discovered_mask <- logical(n_cells)
    discovered_mask[start_idx] <- TRUE
    discovered_mask[target_idx] <- TRUE
    discovered_count <- 2L

    open1[1L] <- start_idx; pos1[start_idx] <- 1L; len1 <- 1L
    open2[1L] <- target_idx; pos2[target_idx] <- 1L; len2 <- 1L
    peak_frontier <- 2L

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
      expanded_count <- expanded_count + if (c1 == c2) 1L else 2L

      v_len <- v_len + 1L
      visited_idx[v_len] <- c1
      if (c2 != c1) {
        v_len <- v_len + 1L
        visited_idx[v_len] <- c2
      }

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
            cand <- d1 + (1 + k_turn_cost[k, dir1]) * h_to_target[nbr]
            if (cand < dist_vec[nbr]) {
              dist_vec[nbr] <- cand
              prev_idx[nbr] <- c1
              dir_code[nbr] <- m_dir[k]
              if (!discovered_mask[nbr]) {
                discovered_mask[nbr] <- TRUE
                discovered_count <- discovered_count + 1L
              }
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
            cand <- d2 + (1 + k_turn_cost[k, dir2]) * h_to_start[nbr]
            if (cand < other_dist[nbr]) {
              other_dist[nbr] <- cand
              other_prev[nbr] <- c2
              other_dir[nbr] <- m_dir[k]
              if (!discovered_mask[nbr]) {
                discovered_mask[nbr] <- TRUE
                discovered_count <- discovered_count + 1L
              }
              if (pos2[nbr] == 0L) {
                len2 <- len2 + 1L
                open2[len2] <- nbr
                pos2[nbr] <- len2
              }
            }
          }
        }
      }

      tot_open <- len1 + len2
      if (tot_open > peak_frontier) peak_frontier <- tot_open
    }
    frontier_remaining <- len1 + len2
  }
  # 5. Greedy Best-First, Swarm, Swarm^2, Convergent Swarm
  else {
    dist_vec[start_idx] <- 0
    dir_code[start_idx] <- 2L # "right"

    # Integer mode code outside inner loop:
    # 2=greedy, 3=swarm_pow2, 4=convergent_swarm, 5=swarm
    algo_mode <- if (algorithm == "greedy") {
      2L
    } else if (algorithm == "convergent_swarm" ||
               ((algorithm == "CLA" || algorithm == "swarm") && heuristic == "extraPoweredManhattanDistance")) {
      4L
    } else if ((algorithm == "CLA" || algorithm == "swarm") && heuristic == "poweredManhattanDistance") {
      3L
    } else {
      5L
    }

    open_vec <- integer(n_cells)
    open_pos <- integer(n_cells)
    closed_mask <- logical(n_cells)
    discovered_mask <- logical(n_cells)
    discovered_mask[start_idx] <- TRUE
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
      expanded_count <- expanded_count + 1L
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
            cand <- if (algo_mode == 2L) {
              t_cost + 1 + h_to_target[nbr]
            } else if (algo_mode == 4L) {
              cd + (t_cost + 1) * (h_to_target[nbr] ^ 7)
            } else if (algo_mode == 5L) {
              cd + (t_cost + 1) * h_to_target[nbr]
            } else {
              cd + 1 + t_cost + (h_to_target[nbr] ^ 2)
            }

            if (cand < dist_vec[nbr]) {
              dist_vec[nbr] <- cand
              prev_idx[nbr] <- curr
              dir_code[nbr] <- m_dir[k]
              if (!discovered_mask[nbr]) {
                discovered_mask[nbr] <- TRUE
                discovered_count <- discovered_count + 1L
              }
              if (open_pos[nbr] == 0L) {
                open_len <- open_len + 1L
                open_vec[open_len] <- nbr
                open_pos[nbr] <- open_len
              }
            }
          }
        }
      }
      if (open_len > peak_frontier) peak_frontier <- open_len
    }
    frontier_remaining <- open_len
  }

  visited_order <- if (v_len > 0L) all_ids[visited_idx[seq_len(v_len)]] else character(0)

  # Reconstruct path cells when needed
  if (target_reached && length(path_cells) == 0L) {
    if (algorithm == "bidirectional" && !is.na(middle_idx)) {
      if (middle_idx == target_idx) {
        fwd <- integer(0)
        curr <- target_idx
        guard <- 0L
        while (curr > 0L && guard <= n_cells) {
          fwd <- c(curr, fwd)
          if (curr == start_idx) break
          curr <- prev_idx[curr]
          guard <- guard + 1L
        }
        path_cells <- fwd
      } else if (middle_idx == start_idx) {
        bwd <- c(start_idx)
        curr2 <- other_prev[start_idx]
        guard <- 0L
        while (curr2 > 0L && guard <= n_cells) {
          bwd <- c(bwd, curr2)
          if (curr2 == target_idx) break
          curr2 <- other_prev[curr2]
          guard <- guard + 1L
        }
        path_cells <- bwd
      } else {
        fwd <- integer(0)
        curr <- middle_idx
        guard <- 0L
        while (curr > 0L && guard <= n_cells) {
          fwd <- c(curr, fwd)
          if (curr == start_idx) break
          curr <- prev_idx[curr]
          guard <- guard + 1L
        }
        bwd <- integer(0)
        curr2 <- other_prev[middle_idx]
        guard <- 0L
        while (curr2 > 0L && guard <= n_cells) {
          bwd <- c(bwd, curr2)
          if (curr2 == target_idx) break
          curr2 <- other_prev[curr2]
          guard <- guard + 1L
        }
        path_cells <- c(fwd, bwd)
      }
    } else {
      rev_cells <- integer(0)
      curr <- target_idx
      guard <- 0L
      while (curr > 0L && guard <= n_cells) {
        rev_cells <- c(curr, rev_cells)
        if (curr == start_idx) break
        curr <- prev_idx[curr]
        guard <- guard + 1L
      }
      path_cells <- rev_cells
    }
  }

  path_ids <- character(0)
  path_dirs <- character(0)
  shortest_path <- character(0)
  target_dir <- ""
  cost_val <- NULL
  actual_cost <- NULL

  if (target_reached && length(path_cells) > 0L) {
    shortest_path <- all_ids[path_cells]
    if (length(path_cells) > 2L) {
      path_ids <- all_ids[path_cells[2:(length(path_cells) - 1L)]]
    }
    pm <- r_path_step_dirs_and_cost(path_cells, all_r, all_c,
                                    init_dir = init_dir, weighted = !is_unweighted)
    path_dirs <- pm$path_dirs
    target_dir <- pm$target_dir
    actual_cost <- pm$actual_cost
    if (!is_unweighted) {
      cost_val <- actual_cost
    }
  }

  elapsed_ms <- round((proc.time()[3] - t0) * 1000, 2)
  steps_count <- if (target_reached) length(path_cells) - 1L else NULL

  list(
    success = target_reached,
    visited_order = visited_order,
    shortest_path = shortest_path,
    path_ids = path_ids,
    path_dirs = path_dirs,
    target_dir = target_dir,
    middle_node = if (!is.na(middle_idx)) all_ids[middle_idx] else "",
    cost = cost_val,
    actual_cost = actual_cost,
    nodes_discovered = as.integer(discovered_count),
    nodes_visited_count = length(unique(visited_order)),
    nodes_expanded = as.integer(expanded_count),
    frontier_remaining = as.integer(frontier_remaining),
    peak_frontier = as.integer(peak_frontier),
    path_length = steps_count,
    elapsed_ms = elapsed_ms
  )
}
