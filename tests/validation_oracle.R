# ==============================================================================
# Independent Pathfinding Validation Engine & Mathematical Oracles
# Completely decoupled from R/engine.R production solvers.
# ==============================================================================

pv_test_id_to_rc <- function(id, rows, cols) {
  if (is.null(id) || length(id) != 1L || !nzchar(id)) return(NULL)
  p <- suppressWarnings(as.integer(strsplit(id, "-", fixed = TRUE)[[1L]]))
  if (length(p) != 2L || anyNA(p)) return(NULL)
  if (p[1L] < 0L || p[1L] >= rows || p[2L] < 0L || p[2L] >= cols) return(NULL)
  p
}

pv_test_build_graph <- function(rows, cols, start_id, target_id,
                                walls = character(0), weights = character(0)) {
  rows <- as.integer(rows)
  cols <- as.integer(cols)
  n <- rows * cols
  wall_mask <- logical(n)
  for (w in walls) {
    rc <- pv_test_id_to_rc(w, rows, cols)
    if (!is.null(rc)) wall_mask[rc[1L] * cols + rc[2L] + 1L] <- TRUE
  }
  src <- pv_test_id_to_rc(start_id, rows, cols)
  trc <- pv_test_id_to_rc(target_id, rows, cols)
  s_idx <- if (!is.null(src)) src[1L] * cols + src[2L] + 1L else NA_integer_
  t_idx <- if (!is.null(trc)) trc[1L] * cols + trc[2L] + 1L else NA_integer_
  if (!is.na(s_idx)) wall_mask[s_idx] <- FALSE
  if (!is.na(t_idx)) wall_mask[t_idx] <- FALSE

  wt <- numeric(n)
  for (w in weights) {
    rc <- pv_test_id_to_rc(w, rows, cols)
    if (!is.null(rc)) {
      idx <- rc[1L] * cols + rc[2L] + 1L
      if (!wall_mask[idx]) wt[idx] <- 15
    }
  }
  if (!is.na(s_idx)) wt[s_idx] <- 0
  # Note: target node weight is included if target has weight in production
  list(rows = rows, cols = cols, n = n, s_idx = s_idx, t_idx = t_idx,
       wall_mask = wall_mask, weight = wt)
}

pv_oracle_step_turn <- function(dr, dc, cur_dir) {
  # 1=up, 2=right, 3=down, 4=left
  if (dr == -1L && dc == 0L) {
    c(if (cur_dir == 1L) 1 else if (cur_dir == 3L) 3 else 2, 1L)
  } else if (dr == 1L && dc == 0L) {
    c(if (cur_dir == 3L) 1 else if (cur_dir == 1L) 3 else 2, 3L)
  } else if (dr == 0L && dc == -1L) {
    c(if (cur_dir == 4L) 1 else if (cur_dir == 2L) 3 else 2, 4L)
  } else if (dr == 0L && dc == 1L) {
    c(if (cur_dir == 2L) 1 else if (cur_dir == 4L) 3 else 2, 2L)
  } else {
    c(Inf, cur_dir)
  }
}

# Independent BFS oracle for unweighted shortest paths
pv_oracle_bfs <- function(g) {
  if (is.na(g$s_idx) || is.na(g$t_idx)) {
    return(list(reachable = FALSE, opt_steps = Inf))
  }
  if (g$s_idx == g$t_idx) {
    return(list(reachable = TRUE, opt_steps = 0L))
  }
  dist <- rep(-1L, g$n)
  q <- integer(g$n)
  qh <- 1L; qt <- 1L
  q[1L] <- g$s_idx
  dist[g$s_idx] <- 0L
  dirs_r <- c(-1L, 0L, 1L, 0L)
  dirs_c <- c(0L, 1L, 0L, -1L)
  while (qh <= qt) {
    u <- q[qh]; qh <- qh + 1L
    if (u == g$t_idx) return(list(reachable = TRUE, opt_steps = dist[u]))
    ur <- (u - 1L) %/% g$cols
    uc <- (u - 1L) %% g$cols
    for (k in 1:4) {
      nr <- ur + dirs_r[k]; nc <- uc + dirs_c[k]
      if (nr >= 0L && nr < g$rows && nc >= 0L && nc < g$cols) {
        v <- nr * g$cols + nc + 1L
        if (!g$wall_mask[v] && dist[v] == -1L) {
          dist[v] <- dist[u] + 1L
          qt <- qt + 1L
          q[qt] <- v
        }
      }
    }
  }
  list(reachable = FALSE, opt_steps = Inf)
}

# Independent (cell, dir) state-space Dijkstra oracle for exact weighted + turn-cost optimality
pv_oracle_dijkstra_dir <- function(g, init_dir = 2L) {
  if (is.na(g$s_idx) || is.na(g$t_idx)) {
    return(list(reachable = FALSE, opt_cost = Inf))
  }
  if (g$s_idx == g$t_idx) {
    return(list(reachable = TRUE, opt_cost = 0))
  }
  n_st <- g$n * 4L
  dist <- rep(Inf, n_st)
  closed <- logical(n_st)
  st0 <- (g$s_idx - 1L) * 4L + init_dir
  dist[st0] <- 0

  # Min-heap / bucket-free exact active scan for independent oracle clarity
  open <- integer(n_st)
  in_open <- logical(n_st)
  open[1L] <- st0
  in_open[st0] <- TRUE
  olen <- 1L

  drs <- c(-1L, 1L, 0L, 0L)
  dcs <- c(0L, 0L, -1L, 1L)

  while (olen > 0L) {
    act <- open[seq_len(olen)]
    bi <- which.min(dist[act])
    u <- act[bi]
    if (!is.finite(dist[u])) break
    open[bi] <- open[olen]
    olen <- olen - 1L
    in_open[u] <- FALSE
    if (closed[u]) next
    closed[u] <- TRUE

    cell <- ((u - 1L) %/% 4L) + 1L
    cdir <- ((u - 1L) %% 4L) + 1L
    if (cell == g$t_idx) {
      return(list(reachable = TRUE, opt_cost = dist[u]))
    }
    cr <- (cell - 1L) %/% g$cols
    cc <- (cell - 1L) %% g$cols
    for (k in 1:4) {
      nr <- cr + drs[k]; nc <- cc + dcs[k]
      if (nr >= 0L && nr < g$rows && nc >= 0L && nc < g$cols) {
        nbr <- nr * g$cols + nc + 1L
        if (!g$wall_mask[nbr]) {
          td <- pv_oracle_step_turn(drs[k], dcs[k], cdir)
          nst <- (nbr - 1L) * 4L + as.integer(td[2L])
          if (!closed[nst]) {
            cand <- dist[u] + g$weight[nbr] + td[1L]
            if (cand < dist[nst]) {
              dist[nst] <- cand
              if (!in_open[nst]) {
                olen <- olen + 1L
                open[olen] <- nst
                in_open[nst] <- TRUE
              }
            }
          }
        }
      }
    }
  }
  list(reachable = FALSE, opt_cost = Inf)
}

# Independent Bellman-Ford on (cell, dir) state graph for small-grid cross-verification
pv_oracle_bellman_ford_dir <- function(g, init_dir = 2L) {
  if (is.na(g$s_idx) || is.na(g$t_idx)) return(list(reachable = FALSE, opt_cost = Inf))
  if (g$s_idx == g$t_idx) return(list(reachable = TRUE, opt_cost = 0))
  n_st <- g$n * 4L
  dist <- rep(Inf, n_st)
  st0 <- (g$s_idx - 1L) * 4L + init_dir
  dist[st0] <- 0

  # Build directed edge list once
  from_st <- integer(0)
  to_st <- integer(0)
  e_wt <- numeric(0)
  drs <- c(-1L, 1L, 0L, 0L)
  dcs <- c(0L, 0L, -1L, 1L)
  for (cell in seq_len(g$n)) {
    if (g$wall_mask[cell]) next
    cr <- (cell - 1L) %/% g$cols
    cc <- (cell - 1L) %% g$cols
    for (k in 1:4) {
      nr <- cr + drs[k]; nc <- cc + dcs[k]
      if (nr >= 0L && nr < g$rows && nc >= 0L && nc < g$cols) {
        nbr <- nr * g$cols + nc + 1L
        if (!g$wall_mask[nbr]) {
          for (cdir in 1:4) {
            td <- pv_oracle_step_turn(drs[k], dcs[k], cdir)
            from_st[length(from_st) + 1L] <- (cell - 1L) * 4L + cdir
            to_st[length(to_st) + 1L] <- (nbr - 1L) * 4L + as.integer(td[2L])
            e_wt[length(e_wt) + 1L] <- g$weight[nbr] + td[1L]
          }
        }
      }
    }
  }

  for (iter in seq_len(n_st - 1L)) {
    changed <- FALSE
    for (e in seq_along(from_st)) {
      u <- from_st[e]; v <- to_st[e]
      if (is.finite(dist[u])) {
        cand <- dist[u] + e_wt[e]
        if (cand < dist[v]) {
          dist[v] <- cand
          changed <- TRUE
        }
      }
    }
    if (!changed) break
  }

  t_sts <- (g$t_idx - 1L) * 4L + 1:4
  best <- min(dist[t_sts])
  list(reachable = is.finite(best), opt_cost = best)
}

# Independently evaluates legality & exact traversal cost of a returned shortest_path
pv_evaluate_path <- function(g, start_id, target_id, shortest_path,
                             init_dir = 2L, weighted = TRUE) {
  if (length(shortest_path) == 0L) {
    return(list(legal = FALSE, reason = "empty path", steps = NA_integer_, actual_cost = NA_real_))
  }
  if (!identical(shortest_path[1L], start_id)) {
    return(list(legal = FALSE, reason = "wrong start node", steps = NA_integer_, actual_cost = NA_real_))
  }
  if (!identical(shortest_path[length(shortest_path)], target_id)) {
    return(list(legal = FALSE, reason = "wrong target node", steps = NA_integer_, actual_cost = NA_real_))
  }

  rc0 <- pv_test_id_to_rc(shortest_path[1L], g$rows, g$cols)
  if (is.null(rc0)) {
    return(list(legal = FALSE, reason = "invalid start coords", steps = NA_integer_, actual_cost = NA_real_))
  }
  idx0 <- rc0[1L] * g$cols + rc0[2L] + 1L
  if (g$wall_mask[idx0]) {
    return(list(legal = FALSE, reason = "start on wall", steps = NA_integer_, actual_cost = NA_real_))
  }

  if (length(shortest_path) == 1L) {
    return(list(legal = TRUE, reason = "ok", steps = 0L, actual_cost = 0))
  }

  cur_dir <- init_dir
  total_cost <- 0
  prev_rc <- rc0
  for (i in 2:length(shortest_path)) {
    rc <- pv_test_id_to_rc(shortest_path[i], g$rows, g$cols)
    if (is.null(rc)) {
      return(list(legal = FALSE, reason = paste("out-of-bounds node at step", i), steps = NA_integer_, actual_cost = NA_real_))
    }
    idx <- rc[1L] * g$cols + rc[2L] + 1L
    if (g$wall_mask[idx]) {
      return(list(legal = FALSE, reason = paste("stepped on wall at", shortest_path[i]), steps = NA_integer_, actual_cost = NA_real_))
    }
    dr <- rc[1L] - prev_rc[1L]
    dc <- rc[2L] - prev_rc[2L]
    if (abs(dr) + abs(dc) != 1L) {
      return(list(legal = FALSE, reason = paste("illegal non-orthogonal transition at step", i), steps = NA_integer_, actual_cost = NA_real_))
    }
    if (weighted) {
      td <- pv_oracle_step_turn(dr, dc, cur_dir)
      total_cost <- total_cost + td[1L] + g$weight[idx]
      cur_dir <- as.integer(td[2L])
    } else {
      total_cost <- total_cost + 1
    }
    prev_rc <- rc
  }

  list(legal = TRUE, reason = "ok", steps = length(shortest_path) - 1L, actual_cost = total_cost)
}

# Validates one solver result against its algorithm-specific mathematical specification
pv_validate_solver_result <- function(algorithm, heuristic, rows, cols, start_id, target_id,
                                      walls, weights, sol, bfs_oracle = NULL, wt_oracle = NULL) {
  g <- pv_test_build_graph(rows, cols, start_id, target_id, walls, weights)
  if (is.null(bfs_oracle)) bfs_oracle <- pv_oracle_bfs(g)

  is_unweighted <- algorithm %in% c("bfs", "dfs")
  init_dir <- if (algorithm == "astar") 1L else 2L
  if (!is_unweighted && is.null(wt_oracle)) {
    wt_oracle <- pv_oracle_dijkstra_dir(g, init_dir = init_dir)
  }

  failures <- character(0)

  # 1. Completeness
  if (!identical(isTRUE(sol$success), isTRUE(bfs_oracle$reachable))) {
    failures <- c(failures, sprintf("completeness mismatch: solver=%s oracle=%s",
                                    isTRUE(sol$success), isTRUE(bfs_oracle$reachable)))
  }

  # 2. If unreachable, ensure no path returned
  if (!bfs_oracle$reachable && isTRUE(sol$success)) {
    failures <- c(failures, "false positive on unreachable target")
  }

  actual_cost <- NA_real_
  actual_steps <- NA_integer_

  if (isTRUE(sol$success)) {
    ev <- pv_evaluate_path(g, start_id, target_id, sol$shortest_path,
                           init_dir = init_dir, weighted = !is_unweighted)
    if (!ev$legal) {
      failures <- c(failures, paste("illegal path:", ev$reason))
    } else {
      actual_cost <- ev$actual_cost
      actual_steps <- ev$steps

      # Reported length check
      if (is.null(sol$path_length) || !identical(as.integer(sol$path_length), as.integer(actual_steps))) {
        failures <- c(failures, sprintf("path_length mismatch: reported=%s actual=%d",
                                        as.character(sol$path_length), actual_steps))
      }

      # Check path_ids vs shortest_path consistency
      expected_mid <- if (length(sol$shortest_path) > 2L) sol$shortest_path[2:(length(sol$shortest_path) - 1L)] else character(0)
      if (!identical(sol$path_ids, expected_mid)) {
        failures <- c(failures, "path_ids does not match interior of shortest_path")
      }

      # Check path_dirs + target_dir match path geometry when steps > 0
      if (actual_steps > 0L) {
        all_dirs <- c(sol$path_dirs, sol$target_dir)
        if (length(all_dirs) != actual_steps) {
          failures <- c(failures, sprintf("direction count mismatch: got=%d expected=%d",
                                          length(all_dirs), actual_steps))
        } else {
          for (i in seq_len(actual_steps)) {
            p1 <- pv_test_id_to_rc(sol$shortest_path[i], rows, cols)
            p2 <- pv_test_id_to_rc(sol$shortest_path[i + 1L], rows, cols)
            dr <- p2[1L] - p1[1L]; dc <- p2[2L] - p1[2L]
            exp_d <- if (dr == -1L) "up" else if (dr == 1L) "down" else if (dc == 1L) "right" else "left"
            if (!identical(all_dirs[i], exp_d)) {
              failures <- c(failures, sprintf("direction mismatch at step %d: got=%s expected=%s",
                                              i, all_dirs[i], exp_d))
              break
            }
          }
        }
      }

      # Algorithm-specific optimality & reported cost checks
      if (algorithm == "bfs") {
        if (actual_steps != bfs_oracle$opt_steps) {
          failures <- c(failures, sprintf("BFS suboptimal: got=%d oracle=%d", actual_steps, bfs_oracle$opt_steps))
        }
      } else if (algorithm %in% c("dijkstra", "astar")) {
        if (actual_cost > wt_oracle$opt_cost + 1e-9) {
          failures <- c(failures, sprintf("%s suboptimal: got_cost=%.1f oracle_opt=%.1f",
                                          algorithm, actual_cost, wt_oracle$opt_cost))
        }
        if (is.null(sol$cost) || abs(sol$cost - actual_cost) > 1e-9) {
          failures <- c(failures, sprintf("%s reported cost mismatch: reported=%s actual=%.1f",
                                          algorithm, as.character(sol$cost), actual_cost))
        }
      } else if (!is_unweighted) {
        if (actual_cost < wt_oracle$opt_cost - 1e-9) {
          failures <- c(failures, sprintf("impossible cost %.1f < oracle_opt %.1f", actual_cost, wt_oracle$opt_cost))
        }
        if (!is.null(sol$cost) && abs(sol$cost - actual_cost) > 1e-9) {
          failures <- c(failures, sprintf("%s reported cost mismatch: reported=%s actual=%.1f",
                                          algorithm, as.character(sol$cost), actual_cost))
        }
      }
    }
  } else {
    if (!is.null(sol$cost)) {
      failures <- c(failures, "non-null cost on failed search")
    }
  }

  list(
    passed = (length(failures) == 0L),
    failures = failures,
    actual_steps = actual_steps,
    actual_cost = actual_cost,
    reported_cost = if (is.null(sol$cost)) NA_real_ else sol$cost,
    oracle_reachable = bfs_oracle$reachable,
    oracle_opt_steps = bfs_oracle$opt_steps,
    oracle_opt_cost = if (!is_unweighted) wt_oracle$opt_cost else bfs_oracle$opt_steps
  )
}
