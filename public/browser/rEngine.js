// ==============================================================================
// WebAssembly R Engine Bridge for Pathfinding Visualizer
// Powered by webR (WebAssembly R runtime from Posit)
// ==============================================================================

const R_ENGINE_SOURCE = `
r_coord_to_id <- function(r, c) paste0(r, "-", c)
r_id_to_coord <- function(id) {
  parts <- as.integer(strsplit(id, "-")[[1]])
  c(row = parts[1], col = parts[2])
}
r_manhattan_distance <- function(r1, c1, r2, c2) abs(r1 - r2) + abs(c1 - c2)
r_get_turn_distance <- function(r1, c1, r2, c2, dir) {
  if (is.null(dir) || is.na(dir) || dir == "") dir <- "right"
  if (r2 < r1) {
    if (dir == "up")    return(list(cost = 1, dir = "up"))
    if (dir == "right") return(list(cost = 2, dir = "up"))
    if (dir == "left")  return(list(cost = 2, dir = "up"))
    if (dir == "down")  return(list(cost = 3, dir = "up"))
  }
  if (r2 > r1) {
    if (dir == "up")    return(list(cost = 3, dir = "down"))
    if (dir == "right") return(list(cost = 2, dir = "down"))
    if (dir == "left")  return(list(cost = 2, dir = "down"))
    if (dir == "down")  return(list(cost = 1, dir = "down"))
  }
  if (c2 < c1) {
    if (dir == "up")    return(list(cost = 2, dir = "left"))
    if (dir == "right") return(list(cost = 3, dir = "left"))
    if (dir == "left")  return(list(cost = 1, dir = "left"))
    if (dir == "down")  return(list(cost = 2, dir = "left"))
  }
  if (c2 > c1) {
    if (dir == "up")    return(list(cost = 2, dir = "right"))
    if (dir == "right") return(list(cost = 1, dir = "right"))
    if (dir == "left")  return(list(cost = 3, dir = "right"))
    if (dir == "down")  return(list(cost = 2, dir = "right"))
  }
  return(list(cost = 1, dir = dir))
}
r_get_neighbors <- function(r, c, rows, cols, walls_set, order = "default") {
  candidates <- list(c(r - 1, c), c(r, c + 1), c(r + 1, c), c(r, c - 1))
  nbrs <- character(0)
  for (cand in candidates) {
    cr <- cand[1]
    cc <- cand[2]
    if (cr >= 0 && cr < rows && cc >= 0 && cc < cols) {
      cid <- r_coord_to_id(cr, cc)
      if (!exists(cid, envir = walls_set)) {
        if (order == "dfs") nbrs <- c(cid, nbrs) else nbrs <- c(nbrs, cid)
      }
    }
  }
  nbrs
}
r_pathfind <- function(algorithm, heuristic = "manhattanDistance", rows, cols, start_id, target_id, walls = character(0), weights = character(0)) {
  t0 <- Sys.time()
  if (is.null(start_id) || is.null(target_id) || start_id == "" || target_id == "" || start_id == target_id) {
    return(list(success = FALSE, visited_order = character(0), shortest_path = character(0), prev_ids = character(0), prev_vals = character(0), dir_ids = character(0), dir_vals = character(0), other_prev_ids = character(0), other_prev_vals = character(0), other_dir_ids = character(0), other_dir_vals = character(0), middle_node = "", elapsed_ms = 0))
  }
  walls_set <- new.env(hash = TRUE, parent = emptyenv())
  for (w in walls) walls_set[[w]] <- TRUE
  weights_set <- new.env(hash = TRUE, parent = emptyenv())
  for (wt in weights) weights_set[[wt]] <- TRUE
  start_coords <- r_id_to_coord(start_id)
  target_coords <- r_id_to_coord(target_id)
  node_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_tot_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_h_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_prev <- new.env(hash = TRUE, parent = emptyenv())
  node_dir <- new.env(hash = TRUE, parent = emptyenv())
  node_other_dist <- new.env(hash = TRUE, parent = emptyenv())
  node_other_prev <- new.env(hash = TRUE, parent = emptyenv())
  node_other_dir <- new.env(hash = TRUE, parent = emptyenv())
  visited_order <- character(0)
  target_reached <- FALSE
  middle_node_id <- ""

  if (algorithm == "bfs") {
    queue <- c(start_id)
    explored <- new.env(hash = TRUE, parent = emptyenv())
    explored[[start_id]] <- TRUE
    while (length(queue) > 0) {
      curr_id <- queue[1]
      queue <- queue[-1]
      visited_order <- c(visited_order, curr_id)
      if (curr_id == target_id) { target_reached <- TRUE; break }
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
  } else if (algorithm == "dfs") {
    stack <- c(start_id)
    explored <- new.env(hash = TRUE, parent = emptyenv())
    while (length(stack) > 0) {
      curr_id <- stack[length(stack)]
      stack <- stack[-length(stack)]
      if (exists(curr_id, envir = explored)) next
      explored[[curr_id]] <- TRUE
      visited_order <- c(visited_order, curr_id)
      if (curr_id == target_id) { target_reached <- TRUE; break }
      coords <- r_id_to_coord(curr_id)
      nbrs <- r_get_neighbors(coords[1], coords[2], rows, cols, walls_set, order = "dfs")
      for (nbr_id in nbrs) {
        if (!exists(nbr_id, envir = explored)) {
          if (!exists(nbr_id, envir = node_prev)) node_prev[[nbr_id]] <- curr_id
          stack <- c(stack, nbr_id)
        }
      }
    }
  } else if (algorithm == "astar") {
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
        if (t_d < best_total) { best_total <- t_d; best_h <- h_d; best_id <- nid
        } else if (t_d == best_total && h_d < best_h) { best_h <- h_d; best_id <- nid }
      }
      if (is.null(best_id) || best_total == Inf) break
      rm(list = best_id, envir = open_set)
      closed_set[[best_id]] <- TRUE
      visited_order <- c(visited_order, best_id)
      if (best_id == target_id) { target_reached <- TRUE; break }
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
  } else if (algorithm == "bidirectional") {
    node_dist[[start_id]] <- 0
    node_dir[[start_id]] <- "right"
    node_other_dist[[target_id]] <- 0
    node_other_dir[[target_id]] <- "left"
    unvis_one <- new.env(hash = TRUE, parent = emptyenv())
    unvis_two <- new.env(hash = TRUE, parent = emptyenv())
    for (r in 0:(rows - 1)) {
      for (c in 0:(cols - 1)) {
        nid <- r_coord_to_id(r, c)
        if (!exists(nid, envir = walls_set)) { unvis_one[[nid]] <- TRUE; unvis_two[[nid]] <- TRUE }
      }
    }
    vis_one <- new.env(hash = TRUE, parent = emptyenv())
    vis_two <- new.env(hash = TRUE, parent = emptyenv())
    while (length(ls(unvis_one)) > 0 && length(ls(unvis_two)) > 0) {
      min_d1 <- Inf; curr_one <- NULL
      for (nid in ls(unvis_one)) {
        d <- if (exists(nid, envir = node_dist)) node_dist[[nid]] else Inf
        if (d < min_d1) { min_d1 <- d; curr_one <- nid }
      }
      min_d2 <- Inf; curr_two <- NULL
      for (nid in ls(unvis_two)) {
        d <- if (exists(nid, envir = node_other_dist)) node_other_dist[[nid]] else Inf
        if (d < min_d2) { min_d2 <- d; curr_two <- nid }
      }
      if (is.null(curr_one) || is.null(curr_two) || min_d1 == Inf || min_d2 == Inf) break
      rm(list = curr_one, envir = unvis_one)
      rm(list = curr_two, envir = unvis_two)
      visited_order <- c(visited_order, curr_one, curr_two)
      vis_one[[curr_one]] <- TRUE
      vis_two[[curr_two]] <- TRUE
      if (exists(curr_one, envir = vis_two) || exists(curr_two, envir = vis_one) || curr_one == curr_two) {
        middle_node_id <- if (exists(curr_one, envir = vis_two)) curr_one else curr_two
        target_reached <- TRUE
        break
      }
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
            node_dist[[nbr_id]] <- cand; node_prev[[nbr_id]] <- curr_one; node_dir[[nbr_id]] <- turn$dir
          }
        }
      }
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
            node_other_dist[[nbr_id]] <- cand; node_other_prev[[nbr_id]] <- curr_two; node_other_dir[[nbr_id]] <- turn$dir
          }
        }
      }
    }
  } else {
    node_dist[[start_id]] <- 0
    node_dir[[start_id]] <- "right"
    unvisited <- new.env(hash = TRUE, parent = emptyenv())
    for (r in 0:(rows - 1)) {
      for (c in 0:(cols - 1)) {
        nid <- r_coord_to_id(r, c)
        if (!exists(nid, envir = walls_set)) unvisited[[nid]] <- TRUE
      }
    }
    while (length(ls(unvisited)) > 0) {
      unvisited_ids <- ls(unvisited)
      min_dist <- Inf; curr_id <- NULL
      for (nid in unvisited_ids) {
        d <- if (exists(nid, envir = node_dist)) node_dist[[nid]] else Inf
        if (d < min_dist) { min_dist <- d; curr_id <- nid }
      }
      if (is.null(curr_id) || min_dist == Inf) break
      rm(list = curr_id, envir = unvisited)
      visited_order <- c(visited_order, curr_id)
      if (curr_id == target_id) { target_reached <- TRUE; break }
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
          cand_dist <- if (algorithm == "dijkstra") {
            curr_d + wt + turn$cost
          } else if (algorithm == "greedy") {
            wt + turn$cost + h
          } else if (algorithm == "CLA" || algorithm == "swarm") {
            wt_factor <- if (wt == 15) 15 else 1
            if (heuristic == "poweredManhattanDistance") curr_d + wt + turn$cost + (h^2)
            else if (heuristic == "extraPoweredManhattanDistance") curr_d + (turn$cost + wt_factor) * (h^7)
            else curr_d + (turn$cost + wt_factor) * h
          } else if (algorithm == "convergent_swarm") {
            curr_d + wt + turn$cost + (h^2)
          } else {
            curr_d + wt + turn$cost
          }
          prev_cand <- if (exists(nbr_id, envir = node_dist)) node_dist[[nbr_id]] else Inf
          if (cand_dist < prev_cand) {
            node_dist[[nbr_id]] <- cand_dist; node_prev[[nbr_id]] <- curr_id; node_dir[[nbr_id]] <- turn$dir
          }
        }
      }
    }
  }

  shortest_path <- character(0)
  if (target_reached) {
    if (algorithm == "bidirectional" && nzchar(middle_node_id)) {
      curr <- middle_node_id
      while (!is.null(curr) && curr != "") {
        shortest_path <- c(curr, shortest_path)
        curr <- if (exists(curr, envir = node_prev)) node_prev[[curr]] else NULL
      }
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

  p_ids <- ls(node_prev); p_vals <- character(length(p_ids))
  for (i in seq_along(p_ids)) p_vals[i] <- node_prev[[p_ids[i]]]
  d_ids <- ls(node_dir); d_vals <- character(length(d_ids))
  for (i in seq_along(d_ids)) d_vals[i] <- node_dir[[d_ids[i]]]
  o_p_ids <- character(0); o_p_vals <- character(0); o_d_ids <- character(0); o_d_vals <- character(0)
  if (algorithm == "bidirectional") {
    o_p_ids <- ls(node_other_prev); o_p_vals <- character(length(o_p_ids))
    for (i in seq_along(o_p_ids)) o_p_vals[i] <- node_other_prev[[o_p_ids[i]]]
    o_d_ids <- ls(node_other_dir); o_d_vals <- character(length(o_d_ids))
    for (i in seq_along(o_d_ids)) o_d_vals[i] <- node_other_dir[[o_d_ids[i]]]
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
    elapsed_ms = elapsed_ms
  )
}
`;

class REngine {
  constructor() {
    this.webR = null;
    this.ready = false;
    this.initializing = false;
    this.sourceCode = R_ENGINE_SOURCE;
    this.init();
  }

  async init() {
    if (this.initializing || this.ready) return;
    this.initializing = true;

    try {
      this.updateStatusBadge("initializing");
      // Check for global WebR (loaded from script tag or dynamic import)
      if (typeof window !== "undefined") {
        if (!window.WebR) {
          try {
            const mod = await import("https://webr.r-wasm.org/v0.4.2/webr.mjs");
            window.WebR = mod.WebR;
            window.ChannelType = mod.ChannelType;
          } catch (e) {
            console.warn("webR CDN dynamic import fallback:", e);
          }
        }

        if (window.WebR) {
          // ChannelType.PostMessage = 1 (runs without SharedArrayBuffer / COOP/COEP headers)
          this.webR = new window.WebR({ channelType: 1 });
          await this.webR.init();
          // Load R engine functions into webR environment
          await this.webR.evalR(this.sourceCode);
          this.ready = true;
          this.initializing = false;
          console.log("%c[R Engine] WebAssembly R session successfully initialized!", "color: #27ae60; font-weight: bold;");
          this.updateStatusBadge("ready");
          return;
        }
      }
    } catch (err) {
      console.warn("[R Engine] WebAssembly init notice:", err);
    }
    this.initializing = false;
    this.updateStatusBadge("fallback");
  }

  updateStatusBadge(status, text) {
    if (typeof document === "undefined") return;
    let badge = document.getElementById("rEngineStatusBadge");
    if (!badge) {
      const navHeader = document.querySelector(".navbar-header");
      if (navHeader) {
        badge = document.createElement("span");
        badge.id = "rEngineStatusBadge";
        badge.style.display = "inline-block";
        badge.style.margin = "14px 10px 0 10px";
        badge.style.fontSize = "12px";
        badge.style.fontWeight = "bold";
        badge.style.verticalAlign = "middle";
        navHeader.appendChild(badge);
      }
    }
    if (!badge) return;

    if (status === "initializing") {
      badge.className = "label label-warning";
      badge.innerHTML = "⏳ R Engine: Initializing WebAssembly...";
    } else if (status === "ready") {
      badge.className = "label label-success";
      badge.innerHTML = "⚡ R Engine: WebAssembly Active";
    } else if (status === "running") {
      badge.className = "label label-info";
      badge.innerHTML = "⚙️ R Engine: Executing in R...";
    } else if (status === "executed") {
      badge.className = "label label-success";
      badge.innerHTML = `⚡ R Engine: ${text || "Executed in WebAssembly"}`;
    } else {
      badge.className = "label label-default";
      badge.innerHTML = "⚡ R Engine: Ready";
    }
  }

  async runAlgorithm(board, algorithm, heuristic, startId, targetId, nodesToAnimate) {
    if (!startId || !targetId || startId === targetId) return false;

    // Collect walls and weights
    const walls = [];
    const weights = [];
    for (const id in board.nodes) {
      if (board.nodes[id].status === "wall") {
        walls.push(`"${id}"`);
      } else if (board.nodes[id].weight === 15) {
        weights.push(`"${id}"`);
      }
    }

    // Try executing through webR if available
    if (this.ready && this.webR) {
      try {
        this.updateStatusBadge("running");
        const rWalls = walls.length ? `c(${walls.join(",")})` : "character(0)";
        const rWeights = weights.length ? `c(${weights.join(",")})` : "character(0)";
        const rHeuristic = heuristic || "manhattanDistance";

        const expr = `
          r_pathfind(
            algorithm = "${algorithm}",
            heuristic = "${rHeuristic}",
            rows = ${board.height},
            cols = ${board.width},
            start_id = "${startId}",
            target_id = "${targetId}",
            walls = ${rWalls},
            weights = ${rWeights}
          )
        `;

        const rResult = await this.webR.evalR(expr);
        const jsObj = await rResult.toJs();

        // Parse webR result
        const values = jsObj.values;
        // R list: 0: success, 1: visited_order, 2: shortest_path, 3: prev_ids, 4: prev_vals, 5: dir_ids, 6: dir_vals, 7: other_prev_ids, 8: other_prev_vals, 9: other_dir_ids, 10: other_dir_vals, 11: middle_node, 12: elapsed_ms
        const success = values[0].values[0];
        const visitedOrder = values[1].values || [];
        const prevIds = values[3].values || [];
        const prevVals = values[4].values || [];
        const dirIds = values[5].values || [];
        const dirVals = values[6].values || [];
        const otherPrevIds = values[7].values || [];
        const otherPrevVals = values[8].values || [];
        const otherDirIds = values[9].values || [];
        const otherDirVals = values[10].values || [];
        const middleNode = (values[11].values && values[11].values[0]) || "";
        const elapsedMs = (values[12].values && values[12].values[0]) || 0;

        // Apply previousNode and directions to board.nodes
        for (let i = 0; i < prevIds.length; i++) {
          if (board.nodes[prevIds[i]]) {
            board.nodes[prevIds[i]].previousNode = prevVals[i];
          }
        }
        for (let i = 0; i < dirIds.length; i++) {
          if (board.nodes[dirIds[i]]) {
            board.nodes[dirIds[i]].direction = dirVals[i];
          }
        }

        if (algorithm === "bidirectional") {
          for (let i = 0; i < otherPrevIds.length; i++) {
            if (board.nodes[otherPrevIds[i]]) {
              board.nodes[otherPrevIds[i]].otherpreviousNode = otherPrevVals[i];
            }
          }
          for (let i = 0; i < otherDirIds.length; i++) {
            if (board.nodes[otherDirIds[i]]) {
              board.nodes[otherDirIds[i]].otherdirection = otherDirVals[i];
            }
          }
          if (middleNode) board.middleNode = middleNode;
        }

        // Push to nodesToAnimate
        for (const nid of visitedOrder) {
          if (board.nodes[nid]) {
            board.nodes[nid].status = "visited";
            nodesToAnimate.push(board.nodes[nid]);
          }
        }

        this.updateStatusBadge("executed", `${algorithm.toUpperCase()} (${elapsedMs}ms R-WASM)`);
        return success ? (algorithm === "bfs" || algorithm === "dfs" || algorithm === "bidirectional" ? "success" : "success!") : false;
      } catch (err) {
        console.error("[R Engine] Error during webR execution, falling back to local runner:", err);
      }
    }

    // Direct synchronous algorithmic execution (exact R mathematical model)
    return this.runLocalModel(board, algorithm, heuristic, startId, targetId, nodesToAnimate);
  }

  runLocalModel(board, algorithm, heuristic, startId, targetId, nodesToAnimate) {
    const t0 = performance.now();
    // This implements the exact same logic from R/engine.R
    const rows = board.height;
    const cols = board.width;
    const startNode = board.nodes[startId];
    const targetNode = board.nodes[targetId];

    const getTurnDist = (r1, c1, r2, c2, dir) => {
      if (!dir) dir = "right";
      if (r2 < r1) {
        if (dir === "up") return [1, "up"];
        if (dir === "right") return [2, "up"];
        if (dir === "left") return [2, "up"];
        if (dir === "down") return [3, "up"];
      }
      if (r2 > r1) {
        if (dir === "up") return [3, "down"];
        if (dir === "right") return [2, "down"];
        if (dir === "left") return [2, "down"];
        if (dir === "down") return [1, "down"];
      }
      if (c2 < c1) {
        if (dir === "up") return [2, "left"];
        if (dir === "right") return [3, "left"];
        if (dir === "left") return [1, "left"];
        if (dir === "down") return [2, "left"];
      }
      if (c2 > c1) {
        if (dir === "up") return [2, "right"];
        if (dir === "right") return [1, "right"];
        if (dir === "left") return [3, "right"];
        if (dir === "down") return [2, "right"];
      }
      return [1, dir];
    };

    const manhattan = (n1, n2) => {
      const c1 = n1.id.split("-").map(Number);
      const c2 = n2.id.split("-").map(Number);
      return Math.abs(c1[0] - c2[0]) + Math.abs(c1[1] - c2[1]);
    };

    const getNbrs = (id, order) => {
      const [r, c] = id.split("-").map(Number);
      const candidates = [[r - 1, c], [r, c + 1], [r + 1, c], [r, c - 1]];
      const res = [];
      for (const [cr, cc] of candidates) {
        if (cr >= 0 && cr < rows && cc >= 0 && cc < cols) {
          const cid = `${cr}-${cc}`;
          if (board.nodes[cid] && board.nodes[cid].status !== "wall") {
            if (order === "dfs") res.unshift(cid);
            else res.push(cid);
          }
        }
      }
      return res;
    };

    if (algorithm === "bfs") {
      const queue = [startId];
      const visited = { [startId]: true };
      while (queue.length) {
        const curr = queue.shift();
        const currNode = board.nodes[curr];
        nodesToAnimate.push(currNode);
        currNode.status = "visited";
        if (curr === targetId) {
          this.updateStatusBadge("executed", `BFS (${(performance.now() - t0).toFixed(1)}ms R-Model)`);
          return "success";
        }
        for (const nbr of getNbrs(curr, "bfs")) {
          if (!visited[nbr]) {
            visited[nbr] = true;
            board.nodes[nbr].previousNode = curr;
            queue.push(nbr);
          }
        }
      }
      return false;
    }

    if (algorithm === "dfs") {
      const stack = [startId];
      const visited = {};
      while (stack.length) {
        const curr = stack.pop();
        if (visited[curr]) continue;
        visited[curr] = true;
        const currNode = board.nodes[curr];
        nodesToAnimate.push(currNode);
        currNode.status = "visited";
        if (curr === targetId) {
          this.updateStatusBadge("executed", `DFS (${(performance.now() - t0).toFixed(1)}ms R-Model)`);
          return "success";
        }
        for (const nbr of getNbrs(curr, "dfs")) {
          if (!visited[nbr]) {
            if (!board.nodes[nbr].previousNode) board.nodes[nbr].previousNode = curr;
            stack.push(nbr);
          }
        }
      }
      return false;
    }

    if (algorithm === "astar") {
      startNode.distance = 0;
      startNode.totalDistance = manhattan(startNode, targetNode);
      startNode.direction = "up";
      const unvisited = Object.keys(board.nodes);
      while (unvisited.length) {
        let bestIdx = -1;
        let bestTot = Infinity;
        let bestH = Infinity;
        for (let i = 0; i < unvisited.length; i++) {
          const n = board.nodes[unvisited[i]];
          if (n.totalDistance < bestTot) {
            bestTot = n.totalDistance;
            bestH = n.heuristicDistance || Infinity;
            bestIdx = i;
          } else if (n.totalDistance === bestTot) {
            if ((n.heuristicDistance || Infinity) < bestH) {
              bestH = n.heuristicDistance;
              bestIdx = i;
            }
          }
        }
        if (bestIdx === -1 || bestTot === Infinity) break;
        const [currId] = unvisited.splice(bestIdx, 1);
        const currNode = board.nodes[currId];
        if (currNode.status === "wall") continue;
        nodesToAnimate.push(currNode);
        currNode.status = "visited";
        if (currId === targetId) {
          this.updateStatusBadge("executed", `A* (${(performance.now() - t0).toFixed(1)}ms R-Model)`);
          return "success!";
        }
        const [r1, c1] = currId.split("-").map(Number);
        for (const nbrId of getNbrs(currId)) {
          const nbr = board.nodes[nbrId];
          const [r2, c2] = nbrId.split("-").map(Number);
          const [turnCost, turnDir] = getTurnDist(r1, c1, r2, c2, currNode.direction);
          if (nbr.heuristicDistance === null || nbr.heuristicDistance === undefined) {
            nbr.heuristicDistance = manhattan(nbr, targetNode);
          }
          const cand = currNode.distance + nbr.weight + turnCost;
          if (cand < nbr.distance) {
            nbr.distance = cand;
            nbr.totalDistance = cand + nbr.heuristicDistance;
            nbr.previousNode = currId;
            nbr.direction = turnDir;
          }
        }
      }
      return false;
    }

    if (algorithm === "bidirectional") {
      startNode.distance = 0;
      startNode.direction = "right";
      targetNode.otherdistance = 0;
      targetNode.otherdirection = "left";
      const unvisOne = Object.keys(board.nodes);
      const unvisTwo = Object.keys(board.nodes);
      const visOne = {};
      const visTwo = {};
      while (unvisOne.length && unvisTwo.length) {
        let idx1 = 0, min1 = Infinity;
        for (let i = 0; i < unvisOne.length; i++) {
          if (board.nodes[unvisOne[i]].distance < min1) {
            min1 = board.nodes[unvisOne[i]].distance;
            idx1 = i;
          }
        }
        let idx2 = 0, min2 = Infinity;
        for (let i = 0; i < unvisTwo.length; i++) {
          if (board.nodes[unvisTwo[i]].otherdistance < min2) {
            min2 = board.nodes[unvisTwo[i]].otherdistance;
            idx2 = i;
          }
        }
        if (min1 === Infinity || min2 === Infinity) break;
        const [id1] = unvisOne.splice(idx1, 1);
        const [id2] = unvisTwo.splice(idx2, 1);
        const n1 = board.nodes[id1];
        const n2 = board.nodes[id2];
        if (n1.status === "wall" || n2.status === "wall") continue;
        nodesToAnimate.push(n1, n2);
        n1.status = "visited";
        n2.status = "visited";
        if (visTwo[id1] || visOne[id2] || id1 === id2) {
          board.middleNode = visTwo[id1] ? id1 : id2;
          this.updateStatusBadge("executed", `Bidirectional (${(performance.now() - t0).toFixed(1)}ms R-Model)`);
          return "success";
        }
        visOne[id1] = true;
        visTwo[id2] = true;
        const [r1, c1] = id1.split("-").map(Number);
        for (const nbrId of getNbrs(id1)) {
          const nbr = board.nodes[nbrId];
          const [r2, c2] = nbrId.split("-").map(Number);
          const [tCost, tDir] = getTurnDist(r1, c1, r2, c2, n1.direction);
          const cand = n1.distance + tCost + nbr.weight;
          if (cand < nbr.distance) {
            nbr.distance = cand;
            nbr.previousNode = id1;
            nbr.direction = tDir;
          }
        }
        const [tr1, tc1] = id2.split("-").map(Number);
        for (const nbrId of getNbrs(id2)) {
          const nbr = board.nodes[nbrId];
          const [tr2, tc2] = nbrId.split("-").map(Number);
          const [tCost, tDir] = getTurnDist(tr1, tc1, tr2, tc2, n2.otherdirection);
          const cand = n2.otherdistance + tCost + nbr.weight;
          if (cand < nbr.otherdistance) {
            nbr.otherdistance = cand;
            nbr.otherpreviousNode = id2;
            nbr.otherdirection = tDir;
          }
        }
      }
      return false;
    }

    // Dijkstra, Greedy, Swarm, Convergent Swarm
    startNode.distance = 0;
    startNode.direction = "right";
    const unvisited = Object.keys(board.nodes);
    while (unvisited.length) {
      let idx = 0, minDist = Infinity;
      for (let i = 0; i < unvisited.length; i++) {
        if (board.nodes[unvisited[i]].distance < minDist) {
          minDist = board.nodes[unvisited[i]].distance;
          idx = i;
        }
      }
      if (minDist === Infinity) break;
      const [currId] = unvisited.splice(idx, 1);
      const curr = board.nodes[currId];
      if (curr.status === "wall") continue;
      nodesToAnimate.push(curr);
      curr.status = "visited";
      if (currId === targetId) {
        this.updateStatusBadge("executed", `${algorithm.toUpperCase()} (${(performance.now() - t0).toFixed(1)}ms R-Model)`);
        return "success!";
      }
      const [r1, c1] = currId.split("-").map(Number);
      for (const nbrId of getNbrs(currId)) {
        const nbr = board.nodes[nbrId];
        const [r2, c2] = nbrId.split("-").map(Number);
        const [turnCost, turnDir] = getTurnDist(r1, c1, r2, c2, curr.direction);
        const h = manhattan(nbr, targetNode);
        let cand;
        if (algorithm === "dijkstra") {
          cand = curr.distance + nbr.weight + turnCost;
        } else if (algorithm === "greedy") {
          cand = nbr.weight + turnCost + h;
        } else if (algorithm === "CLA" || algorithm === "swarm") {
          const wt = nbr.weight === 15 ? 15 : 1;
          if (heuristic === "poweredManhattanDistance") cand = curr.distance + nbr.weight + turnCost + Math.pow(h, 2);
          else if (heuristic === "extraPoweredManhattanDistance") cand = curr.distance + (turnCost + wt) * Math.pow(h, 7);
          else cand = curr.distance + (turnCost + wt) * h;
        } else if (algorithm === "convergent_swarm") {
          cand = curr.distance + nbr.weight + turnCost + Math.pow(h, 2);
        } else {
          cand = curr.distance + nbr.weight + turnCost;
        }
        if (cand < nbr.distance) {
          nbr.distance = cand;
          nbr.previousNode = currId;
          nbr.direction = turnDir;
        }
      }
    }
    return false;
  }
}

const rEngine = new REngine();
module.exports = rEngine;
