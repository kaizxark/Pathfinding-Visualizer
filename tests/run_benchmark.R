# ==============================================================================
# Reproducible Multi-Trial Benchmark Runner
# Evaluates all 9 algorithm variants across identical standardized grids.
# ==============================================================================

source("R/algorithm_metadata.R")
source("R/engine.R")
source("R/maze_algorithms.R")
source("R/benchmark.R")

set.seed(20261202)
R <- 21L
C <- 45L
sid <- "10-11"
tid <- "10-33"

m_wall <- r_generate_maze("recursive_division", R, C, sid, tid)
m_rand <- r_generate_maze("random_wall", R, C, sid, tid)

scenarios <- list(
  list(rows = R, cols = C, start_id = sid, target_id = tid, walls = character(0)),
  list(rows = R, cols = C, start_id = sid, target_id = tid, walls = m_wall$cells),
  list(rows = R, cols = C, start_id = sid, target_id = tid, walls = m_rand$cells)
)

cat(sprintf("=== Running Benchmark (%d grids x 5 trials = 15 runs/algorithm, %dx%d) ===\n",
            length(scenarios), R, C))
df <- pv_benchmark_algorithms(scenarios, trials = 5L)
print(df, row.names = FALSE)
