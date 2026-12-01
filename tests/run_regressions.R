# ==============================================================================
# Regression Suite for All Confirmed Pathfinding & Maze Defects
# ==============================================================================

source("R/algorithm_metadata.R")
source("R/engine.R")
source("R/maze_algorithms.R")
source("R/run_stats.R")
source("R/ui_client.R")
source("tests/validation_oracle.R")

cat("=== Running Regression Tests ===\n")

# 1. Start == Target trivial path across all 9 algorithm variants
algos <- list(
  c("bfs", ""), c("dfs", ""), c("dijkstra", ""), c("astar", "poweredManhattanDistance"),
  c("greedy", ""), c("CLA", "manhattanDistance"), c("CLA", "poweredManhattanDistance"),
  c("CLA", "extraPoweredManhattanDistance"), c("bidirectional", "manhattanDistance")
)
for (a in algos) {
  res <- r_pathfind(a[1], a[2], 11L, 15L, "5-7", "5-7")
  stopifnot(isTRUE(res$success), res$path_length == 0L, identical(res$shortest_path, "5-7"),
            res$nodes_visited_count == 1L, identical(res$actual_cost, 0))
  if (!(a[1] %in% c("bfs", "dfs"))) stopifnot(identical(res$cost, 0))
}
cat("[PASS] 1. start == target returns valid 0-step path across all 9 variants\n")

# 2. Turn-cost state-space junction optimality (Dijkstra & A*)
tc_walls <- c("0-0","0-1","0-2","0-3","0-4","0-5","0-6",
              "2-0","2-1","2-3","2-4","2-5","2-6",
              "4-0","4-1","4-2","4-3","4-4","4-5","4-6")
g_tc <- pv_test_build_graph(5L, 7L, "1-0", "3-2", tc_walls, character(0))
orc_d <- pv_oracle_dijkstra_dir(g_tc, init_dir = 2L)
orc_a <- pv_oracle_dijkstra_dir(g_tc, init_dir = 1L)
rd <- r_pathfind("dijkstra", "", 5L, 7L, "1-0", "3-2", tc_walls)
ra <- r_pathfind("astar", "poweredManhattanDistance", 5L, 7L, "1-0", "3-2", tc_walls)
stopifnot(rd$success, abs(rd$cost - orc_d$opt_cost) < 1e-9,
          ra$success, abs(ra$cost - orc_a$opt_cost) < 1e-9)
cat("[PASS] 2. Turn-cost junction optimality for Dijkstra & A*\n")

# 3. Saved failing A* scenario (seed 20261241 from pre-fix audit: 81 vs optimal 80)
set.seed(20261241)
R <- 20L; C <- 35L
pts <- sample.int(R * C, 2L) - 1L
sid <- paste0(pts[1] %/% C, "-", pts[1] %% C)
tid <- paste0(pts[2] %/% C, "-", pts[2] %% C)
all_id <- paste0(rep(0:(R - 1L), each = C), "-", rep(0:(C - 1L), R))
cand <- setdiff(all_id, c(sid, tid))
w_s <- cand[runif(length(cand)) < 0.22]
g_s <- pv_test_build_graph(R, C, sid, tid, w_s, character(0))
orc_s <- pv_oracle_dijkstra_dir(g_s, init_dir = 1L)
ra_s <- r_pathfind("astar", "poweredManhattanDistance", R, C, sid, tid, w_s)
rd_s <- r_pathfind("dijkstra", "", R, C, sid, tid, w_s)
orc_sd <- pv_oracle_dijkstra_dir(g_s, init_dir = 2L)
if (orc_s$reachable) {
  stopifnot(ra_s$success, abs(ra_s$cost - orc_s$opt_cost) < 1e-9)
}
if (orc_sd$reachable) {
  stopifnot(rd_s$success, abs(rd_s$cost - orc_sd$opt_cost) < 1e-9)
}
cat("[PASS] 3. Saved A* / Dijkstra turn-cost regression scenario\n")

# 4. Bidirectional reported cost equals actual traversal cost & directions match geometry
rb <- r_pathfind("bidirectional", "manhattanDistance", 11L, 21L, "5-2", "5-18")
stopifnot(rb$success, identical(rb$cost, 16), identical(rb$actual_cost, 16),
          length(rb$path_dirs) == 15L, all(rb$path_dirs == "right"), identical(rb$target_dir, "right"))
cat("[PASS] 4. Bidirectional Swarm reports exact actual traversal cost & valid directions\n")

# 5. BFS & DFS emit valid step directions matching path transitions
for (ua in c("bfs", "dfs")) {
  ru <- r_pathfind(ua, "", 11L, 21L, "5-2", "5-18", c("4-10", "5-10", "6-10"))
  val <- pv_validate_solver_result(ua, "", 11L, 21L, "5-2", "5-18", c("4-10", "5-10", "6-10"), character(0), ru)
  stopifnot(val$passed, is.null(ru$cost))
}
cat("[PASS] 5. BFS & DFS step directions & unweighted contract\n")

# 6. Maze generators never block the start -> target path across 50 trials
set.seed(777)
for (mt in c("random_wall", "recursive_division",
             "recursive_division_vertical", "recursive_division_horizontal", "stair")) {
  for (i in 1:10) {
    m <- r_generate_maze(mt, 17L, 31L, "8-7", "8-23")
    sol <- r_pathfind("astar", "poweredManhattanDistance", 17L, 31L, "8-7", "8-23", m$cells)
    stopifnot(sol$success)
  }
}
cat("[PASS] 6. All 5 maze/pattern generators preserve start -> target reachability\n")

# 7. Client JS syntax & metadata registry integrity
writeLines(pv_build_client_script(), "/tmp/pv_reg_client.js")
rc_js <- system2("node", c("--check", "/tmp/pv_reg_client.js"))
unlink("/tmp/pv_reg_client.js")
stopifnot(rc_js == 0L, length(pv_algorithm_registry()) == 9L)
cat("[PASS] 7. Client JS syntax & 9-entry algorithm metadata registry\n")

cat("\nALL REGRESSION TESTS PASSED!\n")
