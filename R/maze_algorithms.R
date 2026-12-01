# ==============================================================================
# Pathfinding Visualizer: Procedural Maze & Pattern Generation in R
# Exact port of clementmihailescu/Pathfinding-Visualizer maze generators
# (recursiveDivisionMaze.js, otherMaze.js, otherOtherMaze.js,
#  stairDemonstration.js, and createMazeOne for random walls & weights)
# with guaranteed start -> (bomb ->) target reachability.
# ==============================================================================

r_pick_one <- function(v) {
  if (length(v) == 0L) return(integer(0))
  if (length(v) == 1L) return(v)
  v[sample.int(length(v), 1L)]
}

r_seq_by2 <- function(from_val, to_val) {
  if (from_val > to_val) return(integer(0))
  seq.int(from_val, to_val, by = 2L)
}

r_parse_rc_1based <- function(id, rows, cols) {
  if (is.null(id) || length(id) == 0L || !nzchar(id)) return(NULL)
  parts <- suppressWarnings(as.integer(strsplit(as.character(id), "-", fixed = TRUE)[[1L]]))
  if (length(parts) != 2L || anyNA(parts)) return(NULL)
  r1 <- parts[1L] + 1L
  c1 <- parts[2L] + 1L
  if (r1 < 1L || r1 > rows || c1 < 1L || c1 > cols) return(NULL)
  c(r1, c1)
}

# Ensures every anchor (start, target, optional bomb) is open and connected
# to anchor_rcs[[1]] through open (!blocked) cells using 0-1 BFS.
r_ensure_connected_grid <- function(blocked, anchor_rcs) {
  rows <- nrow(blocked)
  cols <- ncol(blocked)
  n_cells <- rows * cols

  for (rc in anchor_rcs) {
    blocked[rc[1L], rc[2L]] <- FALSE
  }
  if (length(anchor_rcs) <= 1L || n_cells == 0L) return(blocked)

  rc_to_idx <- function(r, c) (c - 1L) * rows + r
  start_rc <- anchor_rcs[[1L]]
  start_idx <- rc_to_idx(start_rc[1L], start_rc[2L])

  dist <- rep(Inf, n_cells)
  parent <- integer(n_cells)
  dist[start_idx] <- 0

  # Two-queue 0-1 BFS (q0 for cost-0 steps, q1 for cost-1 steps)
  q0 <- integer(n_cells * 2L)
  q1 <- integer(n_cells * 2L)
  h0 <- 1L; t0 <- 1L; q0[1L] <- start_idx
  h1 <- 1L; t1 <- 0L

  dr_vec <- c(-1L, 1L, 0L, 0L)
  dc_vec <- c(0L, 0L, -1L, 1L)

  while (h0 <= t0 || h1 <= t1) {
    if (h0 <= t0) {
      curr <- q0[h0]
      h0 <- h0 + 1L
    } else {
      curr <- q1[h1]
      h1 <- h1 + 1L
    }
    cd <- dist[curr]
    cr <- ((curr - 1L) %% rows) + 1L
    cc <- ((curr - 1L) %/% rows) + 1L

    for (k in 1:4) {
      nr <- cr + dr_vec[k]
      nc <- cc + dc_vec[k]
      if (nr >= 1L && nr <= rows && nc >= 1L && nc <= cols) {
        nbr <- rc_to_idx(nr, nc)
        step_cost <- if (blocked[nr, nc]) 1 else 0
        cand <- cd + step_cost
        if (cand < dist[nbr]) {
          dist[nbr] <- cand
          parent[nbr] <- curr
          if (step_cost == 0) {
            t0 <- t0 + 1L
            q0[t0] <- nbr
          } else {
            t1 <- t1 + 1L
            q1[t1] <- nbr
          }
        }
      }
    }
  }

  for (i in 2:length(anchor_rcs)) {
    arc <- anchor_rcs[[i]]
    aidx <- rc_to_idx(arc[1L], arc[2L])
    if (is.finite(dist[aidx]) && dist[aidx] > 0) {
      curr <- aidx
      guard <- 0L
      while (curr > 0L && curr != start_idx && guard < n_cells) {
        cr <- ((curr - 1L) %% rows) + 1L
        cc <- ((curr - 1L) %/% rows) + 1L
        blocked[cr, cc] <- FALSE
        curr <- parent[curr]
        guard <- guard + 1L
      }
    }
  }

  blocked
}

# Exact createMazeOne scatter density (0.25 walls / 0.35 weights)
# with guaranteed open connectivity between start, target, and optional bomb.
r_scatter_solvable_maze <- function(rows, cols, prob, anchor_rcs) {
  if (rows <= 0L || cols <= 0L) return(character(0))
  blocked <- matrix(runif(rows * cols) < prob, nrow = rows, ncol = cols)
  blocked <- r_ensure_connected_grid(blocked, anchor_rcs)

  rc_idx <- which(blocked, arr.ind = TRUE)
  if (nrow(rc_idx) == 0L) return(character(0))
  ord <- order(rc_idx[, 1L], rc_idx[, 2L])
  rc_idx <- rc_idx[ord, , drop = FALSE]
  paste0(rc_idx[, 1L] - 1L, "-", rc_idx[, 2L] - 1L)
}

r_generate_maze <- function(maze_type, rows, cols, start_id, target_id, object_id = NULL) {
  rows <- as.integer(rows)
  cols <- as.integer(cols)
  protected <- c(start_id, target_id)
  if (!is.null(object_id) && nzchar(object_id)) protected <- c(protected, object_id)

  anchor_rcs <- list()
  for (pid in protected) {
    rc <- r_parse_rc_1based(pid, rows, cols)
    if (!is.null(rc)) anchor_rcs[[length(anchor_rcs) + 1L]] <- rc
  }

  walls_anim <- character(0)
  added <- new.env(hash = TRUE, parent = emptyenv())

  push_cell <- function(r, c) {
    if (r < 0L || r >= rows || c < 0L || c >= cols) return()
    id <- paste0(r, "-", c)
    if (id %in% protected) return()
    if (!exists(id, envir = added)) {
      added[[id]] <- TRUE
      walls_anim[length(walls_anim) + 1L] <<- id
    }
  }

  add_outer_border <- function() {
    for (r in 0:(rows - 1L)) {
      for (c in 0:(cols - 1L)) {
        if (r == 0L || c == 0L || r == (rows - 1L) || c == (cols - 1L)) {
          push_cell(r, c)
        }
      }
    }
  }

  run_recursive <- function(r_start, r_end, c_start, c_end, orientation, mode = "standard") {
    if (r_end < r_start || c_end < c_start) return()

    if (orientation == "horizontal") {
      possible_rows <- r_seq_by2(r_start, r_end)
      possible_cols <- r_seq_by2(c_start - 1L, c_end + 1L)
      if (length(possible_rows) == 0L || length(possible_cols) == 0L) return()

      current_row <- r_pick_one(possible_rows)
      col_random  <- r_pick_one(possible_cols)

      for (c in (c_start - 1L):(c_end + 1L)) {
        if (c != col_random) push_cell(current_row, c)
      }

      if (mode == "vertical_skew") {
        top_ori <- if ((current_row - 2L - r_start) > (c_end - c_start)) orientation else "vertical"
        bot_ori <- "vertical"
      } else if (mode == "horizontal_skew") {
        top_ori <- if ((current_row - 2L - r_start) > (c_end - c_start)) orientation else "horizontal"
        bot_ori <- if ((r_end - (current_row + 2L)) > (c_end - c_start)) orientation else "vertical"
      } else {
        top_ori <- if ((current_row - 2L - r_start) > (c_end - c_start)) orientation else "vertical"
        bot_ori <- if ((r_end - (current_row + 2L)) > (c_end - c_start)) orientation else "vertical"
      }

      run_recursive(r_start, current_row - 2L, c_start, c_end, top_ori, mode)
      run_recursive(current_row + 2L, r_end, c_start, c_end, bot_ori, mode)
    } else {
      possible_cols <- r_seq_by2(c_start, c_end)
      possible_rows <- r_seq_by2(r_start - 1L, r_end + 1L)
      if (length(possible_cols) == 0L || length(possible_rows) == 0L) return()

      current_col <- r_pick_one(possible_cols)
      row_random  <- r_pick_one(possible_rows)

      for (r in (r_start - 1L):(r_end + 1L)) {
        if (r != row_random) push_cell(r, current_col)
      }

      if (mode == "vertical_skew") {
        left_ori  <- if ((r_end - r_start) > (current_col - 2L - c_start)) "vertical" else orientation
        right_ori <- if ((r_end - r_start) > (c_end - (current_col + 2L))) "horizontal" else orientation
      } else if (mode == "horizontal_skew") {
        left_ori  <- "horizontal"
        right_ori <- if ((r_end - r_start) > (c_end - (current_col + 2L))) "horizontal" else orientation
      } else {
        left_ori  <- if ((r_end - r_start) > (current_col - 2L - c_start)) "horizontal" else orientation
        right_ori <- if ((r_end - r_start) > (c_end - (current_col + 2L))) "horizontal" else orientation
      }

      run_recursive(r_start, r_end, c_start, current_col - 2L, left_ori, mode)
      run_recursive(r_start, r_end, current_col + 2L, c_end, right_ori, mode)
    }
  }

  cell_type <- "wall"
  animate <- TRUE

  if (maze_type == "recursive_division") {
    add_outer_border()
    run_recursive(2L, rows - 3L, 2L, cols - 3L, "horizontal", "standard")
  } else if (maze_type == "recursive_division_vertical") {
    add_outer_border()
    run_recursive(2L, rows - 3L, 2L, cols - 3L, "vertical", "vertical_skew")
  } else if (maze_type == "recursive_division_horizontal") {
    add_outer_border()
    run_recursive(2L, rows - 3L, 2L, cols - 3L, "horizontal", "horizontal_skew")
  } else if (maze_type == "random_wall") {
    animate <- FALSE
    walls_anim <- r_scatter_solvable_maze(rows, cols, 0.25, anchor_rcs)
    walls_anim <- walls_anim[!(walls_anim %in% protected)]
  } else if (maze_type == "random_weight") {
    animate <- FALSE
    cell_type <- "weight"
    walls_anim <- r_scatter_solvable_maze(rows, cols, 0.35, anchor_rcs)
    walls_anim <- walls_anim[!(walls_anim %in% protected)]
  } else if (maze_type == "stair") {
    x <- rows - 1L
    y <- 0L
    while (x > 0L && y < cols) {
      push_cell(x, y)
      x <- x - 1L
      y <- y + 1L
    }
    while (x < (rows - 2L) && y < cols) {
      push_cell(x, y)
      x <- x + 1L
      y <- y + 1L
    }
    while (x > 0L && y < (cols - 1L)) {
      push_cell(x, y)
      x <- x - 1L
      y <- y + 1L
    }
  }

  # Safety net for wall-based animated patterns if anchors sit on walls/borders
  if (cell_type == "wall" && length(walls_anim) > 0L && length(anchor_rcs) > 1L &&
      !(maze_type %in% c("random_wall", "random_weight"))) {
    blocked <- matrix(FALSE, nrow = rows, ncol = cols)
    for (id in walls_anim) {
      rc <- r_parse_rc_1based(id, rows, cols)
      if (!is.null(rc)) blocked[rc[1L], rc[2L]] <- TRUE
    }
    fixed <- r_ensure_connected_grid(blocked, anchor_rcs)
    keep <- vapply(walls_anim, function(id) {
      rc <- r_parse_rc_1based(id, rows, cols)
      !is.null(rc) && fixed[rc[1L], rc[2L]]
    }, logical(1L))
    walls_anim <- walls_anim[keep]
  }

  list(
    cells = walls_anim,
    cell_type = cell_type,
    animate = animate
  )
}
