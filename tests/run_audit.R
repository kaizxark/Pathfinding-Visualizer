# ==============================================================================
# Comprehensive Automated Pathfinding Integrity Audit Runner
# Runs deterministic edge cases + 1,000+ randomized test cases across ALL
# implemented algorithms and saves any failing seeds/cases to tests/failures.json
# ==============================================================================

source("R/engine.R")
source("R/maze_algorithms.R")
source("tests/validation_oracle.R")

ALGORITHMS <- list(
  list(name = "Breadth-first Search",          algo = "bfs",           heur = "manhattanDistance"),
  list(name = "Depth-first Search",            algo = "dfs",           heur = "manhattanDistance"),
  list(name = "Dijkstra's Algorithm",          algo = "dijkstra",      heur = "manhattanDistance"),
  list(name = "A* Search",                     algo = "astar",         heur = "poweredManhattanDistance"),
  list(name = "Greedy Best-first Search",      algo = "greedy",        heur = "manhattanDistance"),
  list(name = "Swarm Algorithm",               algo = "CLA",           heur = "manhattanDistance"),
  list(name = "Swarm (Powered Manhattan)",     algo = "CLA",           heur = "poweredManhattanDistance"),
  list(name = "Convergent Swarm Algorithm",    algo = "CLA",           heur = "extraPoweredManhattanDistance"),
  list(name = "Bidirectional Swarm Algorithm", algo = "bidirectional", heur = "manhattanDistance")
)

# 0. Cross-verify Dijkstra (cell, dir) oracle against independent Bellman-Ford oracle on small grids
cat("=== Cross-verifying independent oracles (Dijkstra-dir vs Bellman-Ford-dir) ===\n")
set.seed(9001)
bf_mismatches <- 0L
for (t in 1:40) {
  R <- 6L; C <- 8L
  pts <- sample.int(R * C, 2L) - 1L
  sid <- paste0(pts[1] %/% C, "-", pts[1] %% C)
  tid <- paste0(pts[2] %/% C, "-", pts[2] %% C)
  all_id <- paste0(rep(0:(R - 1L), each = C), "-", rep(0:(C - 1L), R))
  cand <- setdiff(all_id, c(sid, tid))
  walls <- cand[runif(length(cand)) < 0.25]
  g <- pv_test_build_graph(R, C, sid, tid, walls, character(0))
  for (d0 in c(1L, 2L)) {
    od <- pv_oracle_dijkstra_dir(g, d0)
    ob <- pv_oracle_bellman_ford_dir(g, d0)
    if (!identical(od$reachable, ob$reachable) ||
        (od$reachable && abs(od$opt_cost - ob$opt_cost) > 1e-9)) {
      bf_mismatches <- bf_mismatches + 1L
    }
  }
}
cat("Oracle cross-check mismatches:", bf_mismatches, "/ 80\n\n")
stopifnot(bf_mismatches == 0L)

# Build scenario generator
build_scenarios <- function(n_random = 150L, seed = 20261201L) {
  set.seed(seed)
  cases <- list()
  add_case <- function(cat_name, rows, cols, sid, tid, walls, weights, cseed) {
    cases[[length(cases) + 1L]] <<- list(
      category = cat_name, rows = rows, cols = cols,
      start_id = sid, target_id = tid,
      walls = walls, weights = weights, seed = cseed
    )
  }

  # Deterministic structural & edge cases
  # 1. Straight line
  add_case("straight_line", 11L, 21L, "5-2", "5-18", character(0), character(0), 1L)
  # 2. Multiple equally optimal paths (open diamond)
  add_case("equal_optimal_paths", 11L, 11L, "2-2", "8-8", character(0), character(0), 2L)
  # 3. Start == Destination
  add_case("start_equals_target", 11L, 15L, "5-7", "5-7", character(0), character(0), 3L)
  # 4. Start adjacent to Target
  add_case("start_adjacent_target", 9L, 11L, "4-5", "4-6", character(0), character(0), 4L)
  # 5. Unreachable destination (walled box around target)
  add_case("unreachable_walled", 11L, 15L, "5-2", "5-12",
           c("4-11","4-12","4-13","5-11","5-13","6-11","6-12","6-13"), character(0), 5L)
  # 6. Narrow corridor + dead end trap
  trap_walls <- c(paste0(2:8, "-7"), paste0("2-", 3:7), paste0("8-", 3:7), "5-6", "4-5", "6-5")
  add_case("narrow_corridor_deadend", 11L, 17L, "5-4", "5-13", trap_walls, character(0), 6L)
  # 8. Turn-cost state-space trap (two equal-cost arrivals at a junction with different headings)
  tc_walls <- c("0-0","0-1","0-2","0-3","0-4","0-5","0-6",
                "2-0","2-1","2-3","2-4","2-5","2-6",
                "4-0","4-1","4-2","4-3","4-4","4-5","4-6")
  add_case("turn_cost_junction", 5L, 7L, "1-0", "3-2", tc_walls, character(0), 8L)
  # 9. Maze layouts (Recursive Division + Random Wall + Stair)
  for (mt in c("recursive_division", "recursive_division_vertical", "recursive_division_horizontal",
               "random_wall", "stair")) {
    m <- r_generate_maze(mt, 17L, 31L, "8-7", "8-23")
    add_case(paste0("maze_", mt), 17L, 31L, "8-7", "8-23", m$cells, character(0), 100L)
  }

  # 10. Randomized grids across varied dimensions and wall densities
  dim_pool <- list(c(7L, 11L), c(12L, 18L), c(15L, 25L), c(20L, 35L))
  for (i in seq_len(n_random)) {
    d <- dim_pool[[((i - 1L) %% length(dim_pool)) + 1L]]
    R <- d[1L]; C <- d[2L]
    pts <- sample.int(R * C, 2L) - 1L
    sid <- paste0(pts[1] %/% C, "-", pts[1] %% C)
    tid <- paste0(pts[2] %/% C, "-", pts[2] %% C)
    all_id <- paste0(rep(0:(R - 1L), each = C), "-", rep(0:(C - 1L), R))
    cand <- setdiff(all_id, c(sid, tid))
    mode <- (i - 1L) %% 4L
    if (mode == 0L) {
      # Sparse walls
      walls <- cand[runif(length(cand)) < 0.15]
      cat_lbl <- "rand_sparse_walls"
    } else if (mode == 1L) {
      # Dense walls (includes unreachable cases)
      walls <- cand[runif(length(cand)) < 0.38]
      cat_lbl <- "rand_dense_walls"
    } else if (mode == 2L) {
      # Medium walls
      walls <- cand[runif(length(cand)) < 0.25]
      cat_lbl <- "rand_medium_walls"
    } else {
      # Very dense walls
      walls <- cand[runif(length(cand)) < 0.45]
      cat_lbl <- "rand_very_dense_walls"
    }
    add_case(cat_lbl, R, C, sid, tid, walls, character(0), seed + i)
  }
  cases
}

scenarios <- build_scenarios(n_random = 160L)
cat(sprintf("=== Running audit over %d scenarios x %d algorithms = %d runs ===\n",
            length(scenarios), length(ALGORITHMS), length(scenarios) * length(ALGORITHMS)))

summary_stats <- list()
for (a in ALGORITHMS) {
  summary_stats[[paste0(a$algo, "|", a$heur)]] <- list(
    name = a$name, algo = a$algo, heur = a$heur,
    total = 0L, passed = 0L, failed = 0L,
    times_ms = numeric(0),
    failure_reasons = list()
  )
}
failing_records <- list()

for (idx in seq_along(scenarios)) {
  sc <- scenarios[[idx]]
  g <- pv_test_build_graph(sc$rows, sc$cols, sc$start_id, sc$target_id, sc$walls, sc$weights)
  bfs_orc <- pv_oracle_bfs(g)
  wt_orc_right <- pv_oracle_dijkstra_dir(g, init_dir = 2L)
  wt_orc_up    <- pv_oracle_dijkstra_dir(g, init_dir = 1L)

  for (a in ALGORITHMS) {
    key <- paste0(a$algo, "|", a$heur)
    wt_orc <- if (a$algo == "astar") wt_orc_up else wt_orc_right

    sol <- r_pathfind(a$algo, a$heur, sc$rows, sc$cols,
                      sc$start_id, sc$target_id, sc$walls)
    val <- pv_validate_solver_result(a$algo, a$heur, sc$rows, sc$cols,
                                     sc$start_id, sc$target_id, sc$walls, sc$weights,
                                     sol, bfs_oracle = bfs_orc, wt_oracle = wt_orc)

    st <- summary_stats[[key]]
    st$total <- st$total + 1L
    st$times_ms <- c(st$times_ms, sol$elapsed_ms)
    if (val$passed) {
      st$passed <- st$passed + 1L
    } else {
      st$failed <- st$failed + 1L
      for (fr in val$failures) {
        tag <- strsplit(fr, ":", fixed = TRUE)[[1L]][1L]
        st$failure_reasons[[tag]] <- (if (is.null(st$failure_reasons[[tag]])) 0L else st$failure_reasons[[tag]]) + 1L
      }
      if (length(failing_records) < 200L) {
        failing_records[[length(failing_records) + 1L]] <- list(
          scenario_idx = idx,
          category = sc$category,
          seed = sc$seed,
          algorithm = a$algo,
          heuristic = a$heur,
          rows = sc$rows, cols = sc$cols,
          start_id = sc$start_id, target_id = sc$target_id,
          walls = sc$walls, weights = sc$weights,
          failures = val$failures,
          reported_cost = val$reported_cost,
          actual_cost = val$actual_cost,
          oracle_opt_cost = val$oracle_opt_cost,
          reported_steps = sol$path_length,
          actual_steps = val$actual_steps,
          oracle_opt_steps = val$oracle_opt_steps
        )
      }
    }
    summary_stats[[key]] <- st
  }
}

cat("\n=== AUDIT SUMMARY ===\n")
for (key in names(summary_stats)) {
  st <- summary_stats[[key]]
  cat(sprintf("%-34s | %4d/%4d passed | %3d failed | mean=%.2fms med=%.2fms sd=%.2fms\n",
              st$name, st$passed, st$total, st$failed,
              mean(st$times_ms), median(st$times_ms), sd(st$times_ms)))
  if (length(st$failure_reasons) > 0L) {
    for (tag in names(st$failure_reasons)) {
      cat(sprintf("    - %-35s : %d\n", tag, st$failure_reasons[[tag]]))
    }
  }
}

if (length(failing_records) > 0L) {
  writeLines(jsonlite::toJSON(failing_records, auto_unbox = TRUE, pretty = TRUE), "tests/failures.json")
  cat("\nSaved", length(failing_records), "failing test records to tests/failures.json\n")
} else {
  if (file.exists("tests/failures.json")) unlink("tests/failures.json")
  cat("\nALL VALIDATIONS PASSED (0 failures)!\n")
}
