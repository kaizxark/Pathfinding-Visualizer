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
  fmt_ids <- function(idxs) {
    if (length(idxs) == 0L) return(character(0))
    paste0(all_r[idxs], "-", all_c[idxs])
  }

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
    h_st <- if (use_h) rep(h_to_target, each = 4L) else numeric(0)

    while (open_len > 0L) {
      u_st <- open_vec[1L]
      if (use_h) {
        if (!is.finite(f_st[u_st])) break
      } else {
        if (!is.finite(dist_st[u_st])) break
      }
      open_pos[u_st] <- 0L
      if (open_len > 1L) {
        h_node <- open_vec[open_len]
        open_len <- open_len - 1L
        hp <- 1L
        if (use_h) {
          h_f <- f_st[h_node]
          h_h <- h_st[h_node]
          repeat {
            hl <- hp * 2L
            if (hl > open_len) break
            hb <- hl
            hbn <- open_vec[hl]
            hbf <- f_st[hbn]; hbh <- h_st[hbn]
            hr <- hl + 1L
            if (hr <= open_len) {
              hrn <- open_vec[hr]
              hrf <- f_st[hrn]; hrh <- h_st[hrn]
              if (hrf < hbf || (hrf == hbf && (hrh < hbh || (hrh == hbh && hrn < hbn)))) {
                hb <- hr; hbn <- hrn; hbf <- hrf; hbh <- hrh
              }
            }
            if (hbf < h_f || (hbf == h_f && (hbh < h_h || (hbh == h_h && hbn < h_node)))) {
              open_vec[hp] <- hbn
              open_pos[hbn] <- hp
              hp <- hb
            } else {
              break
            }
          }
        } else {
          h_d <- dist_st[h_node]
          repeat {
            hl <- hp * 2L
            if (hl > open_len) break
            hb <- hl
            hbn <- open_vec[hl]
            hbd <- dist_st[hbn]
            hr <- hl + 1L
            if (hr <= open_len) {
              hrn <- open_vec[hr]
              hrd <- dist_st[hrn]
              if (hrd < hbd || (hrd == hbd && hrn < hbn)) {
                hb <- hr; hbn <- hrn; hbd <- hrd
              }
            }
            if (hbd < h_d || (hbd == h_d && hbn < h_node)) {
              open_vec[hp] <- hbn
              open_pos[hbn] <- hp
              hp <- hb
            } else {
              break
            }
          }
        }
        open_vec[hp] <- h_node
        open_pos[h_node] <- hp
      } else {
        open_len <- 0L
      }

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
                hp <- open_pos[nst]
                if (hp == 0L) {
                  open_len <- open_len + 1L
                  hp <- open_len
                }
                if (use_h) {
                  nf <- f_st[nst]; nh <- h_st[nst]
                  while (hp > 1L) {
                    hpar <- hp %/% 2L
                    hpn <- open_vec[hpar]
                    hpf <- f_st[hpn]; hph <- h_st[hpn]
                    if (nf < hpf || (nf == hpf && (nh < hph || (nh == hph && nst < hpn)))) {
                      open_vec[hp] <- hpn
                      open_pos[hpn] <- hp
                      hp <- hpar
                    } else {
                      break
                    }
                  }
                } else {
                  while (hp > 1L) {
                    hpar <- hp %/% 2L
                    hpn <- open_vec[hpar]
                    hpd <- dist_st[hpn]
                    if (cand < hpd || (cand == hpd && nst < hpn)) {
                      open_vec[hp] <- hpn
                      open_pos[hpn] <- hp
                      hp <- hpar
                    } else {
                      break
                    }
                  }
                }
                open_vec[hp] <- nst
                open_pos[nst] <- hp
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
      c1 <- open1[1L]
      c2 <- open2[1L]
      if (!is.finite(dist_vec[c1]) || !is.finite(other_dist[c2])) break

      pos1[c1] <- 0L
      if (len1 > 1L) {
        h_node <- open1[len1]; len1 <- len1 - 1L; h_key <- dist_vec[h_node]; hp <- 1L
        repeat {
          hl <- hp * 2L; if (hl > len1) break
          hb <- hl; hbn <- open1[hl]; hbk <- dist_vec[hbn]; hr <- hl + 1L
          if (hr <= len1) {
            hrn <- open1[hr]; hrk <- dist_vec[hrn]
            if (hrk < hbk || (hrk == hbk && hrn < hbn)) { hb <- hr; hbn <- hrn; hbk <- hrk }
          }
          if (hbk < h_key || (hbk == h_key && hbn < h_node)) {
            open1[hp] <- hbn; pos1[hbn] <- hp; hp <- hb
          } else break
        }
        open1[hp] <- h_node; pos1[h_node] <- hp
      } else {
        len1 <- 0L
      }

      pos2[c2] <- 0L
      if (len2 > 1L) {
        h_node <- open2[len2]; len2 <- len2 - 1L; h_key <- other_dist[h_node]; hp <- 1L
        repeat {
          hl <- hp * 2L; if (hl > len2) break
          hb <- hl; hbn <- open2[hl]; hbk <- other_dist[hbn]; hr <- hl + 1L
          if (hr <= len2) {
            hrn <- open2[hr]; hrk <- other_dist[hrn]
            if (hrk < hbk || (hrk == hbk && hrn < hbn)) { hb <- hr; hbn <- hrn; hbk <- hrk }
          }
          if (hbk < h_key || (hbk == h_key && hbn < h_node)) {
            open2[hp] <- hbn; pos2[hbn] <- hp; hp <- hb
          } else break
        }
        open2[hp] <- h_node; pos2[h_node] <- hp
      } else {
        len2 <- 0L
      }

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
              hp1 <- pos1[nbr]
              if (hp1 == 0L) { len1 <- len1 + 1L; hp1 <- len1 }
              while (hp1 > 1L) {
                hpar <- hp1 %/% 2L; hpn <- open1[hpar]; hpk <- dist_vec[hpn]
                if (cand < hpk || (cand == hpk && nbr < hpn)) {
                  open1[hp1] <- hpn; pos1[hpn] <- hp1; hp1 <- hpar
                } else break
              }
              open1[hp1] <- nbr; pos1[nbr] <- hp1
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
              hp2 <- pos2[nbr]
              if (hp2 == 0L) { len2 <- len2 + 1L; hp2 <- len2 }
              while (hp2 > 1L) {
                hpar <- hp2 %/% 2L; hpn <- open2[hpar]; hpk <- other_dist[hpn]
                if (cand < hpk || (cand == hpk && nbr < hpn)) {
                  open2[hp2] <- hpn; pos2[hpn] <- hp2; hp2 <- hpar
                } else break
              }
              open2[hp2] <- nbr; pos2[nbr] <- hp2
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
      curr <- open_vec[1L]
      if (!is.finite(dist_vec[curr])) break
      open_pos[curr] <- 0L
      if (open_len > 1L) {
        h_node <- open_vec[open_len]
        open_len <- open_len - 1L
        h_key <- dist_vec[h_node]
        hp <- 1L
        repeat {
          hl <- hp * 2L
          if (hl > open_len) break
          hb <- hl
          hbn <- open_vec[hl]
          hbk <- dist_vec[hbn]
          hr <- hl + 1L
          if (hr <= open_len) {
            hrn <- open_vec[hr]
            hrk <- dist_vec[hrn]
            if (hrk < hbk || (hrk == hbk && hrn < hbn)) {
              hb <- hr
              hbn <- hrn
              hbk <- hrk
            }
          }
          if (hbk < h_key || (hbk == h_key && hbn < h_node)) {
            open_vec[hp] <- hbn
            open_pos[hbn] <- hp
            hp <- hb
          } else {
            break
          }
        }
        open_vec[hp] <- h_node
        open_pos[h_node] <- hp
      } else {
        open_len <- 0L
      }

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
              hp <- open_pos[nbr]
              if (hp == 0L) {
                open_len <- open_len + 1L
                hp <- open_len
              }
              while (hp > 1L) {
                hpar <- hp %/% 2L
                hpn <- open_vec[hpar]
                hpk <- dist_vec[hpn]
                if (cand < hpk || (cand == hpk && nbr < hpn)) {
                  open_vec[hp] <- hpn
                  open_pos[hpn] <- hp
                  hp <- hpar
                } else {
                  break
                }
              }
              open_vec[hp] <- nbr
              open_pos[nbr] <- hp
            }
          }
        }
      }
      if (open_len > peak_frontier) peak_frontier <- open_len
    }
    frontier_remaining <- open_len
  }

  visited_order <- if (v_len > 0L) fmt_ids(visited_idx[seq_len(v_len)]) else character(0)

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
    shortest_path <- fmt_ids(path_cells)
    if (length(path_cells) > 2L) {
      path_ids <- fmt_ids(path_cells[2:(length(path_cells) - 1L)])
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
    middle_node = if (!is.na(middle_idx)) fmt_ids(middle_idx) else "",
    cost = cost_val,
    actual_cost = actual_cost,
    nodes_discovered = as.integer(discovered_count),
    nodes_visited_count = if (v_len > 0L) length(unique(visited_idx[seq_len(v_len)])) else 0L,
    nodes_expanded = as.integer(expanded_count),
    frontier_remaining = as.integer(frontier_remaining),
    peak_frontier = as.integer(peak_frontier),
    path_length = steps_count,
    elapsed_ms = elapsed_ms
  )
}
