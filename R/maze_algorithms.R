# ==============================================================================
# Pathfinding Visualizer in R: Maze & Pattern Generation Algorithms
# ==============================================================================

#' Recursive Division Maze Generation
#'
#' Replicates recursiveDivisionMaze.js.
#' Builds a maze by recursively dividing chambers with walls that have a random passage.
#'
#' @param grid The grid environment
#' @param row_start Start row index
#' @param row_end End row index
#' @param col_start Start col index
#' @param col_end End col index
#' @param orientation "horizontal" or "vertical"
#' @param surrounding_walls logical, whether boundary walls are added
#' @param type "wall" or "weight"
recursive_division_maze <- function(grid, row_start = 1, row_end = grid$rows - 2,
                                    col_start = 1, col_end = grid$cols - 2,
                                    orientation = "horizontal", surrounding_walls = FALSE,
                                    type = "wall") {
  # Build outer surrounding boundary if not done yet
  if (!surrounding_walls) {
    for (r in 0:(grid$rows - 1)) {
      add_wall(grid, r, 0)
      add_wall(grid, r, grid$cols - 1)
    }
    for (c in 0:(grid$cols - 1)) {
      add_wall(grid, 0, c)
      add_wall(grid, grid$rows - 1, c)
    }
    surrounding_walls <- TRUE
  }
  
  if (row_end < row_start || col_end < col_start) return()
  
  if (orientation == "horizontal") {
    possible_rows <- seq(row_start, row_end, by = 2)
    possible_cols <- seq(col_start - 1, col_end + 1, by = 2)
    
    if (length(possible_rows) == 0 || length(possible_cols) == 0) return()
    
    current_row <- sample(possible_rows, 1)
    col_random  <- sample(possible_cols, 1)
    
    for (c in (col_start - 1):(col_end + 1)) {
      if (c != col_random && c >= 0 && c < grid$cols) {
        if (type == "wall") {
          add_wall(grid, current_row, c)
        } else {
          add_weight(grid, current_row, c, 15)
        }
      }
    }
    
    # Subdivide top
    if ((current_row - 2 - row_start) > (col_end - col_start)) {
      recursive_division_maze(grid, row_start, current_row - 2, col_start, col_end, orientation, TRUE, type)
    } else {
      recursive_division_maze(grid, row_start, current_row - 2, col_start, col_end, "vertical", TRUE, type)
    }
    
    # Subdivide bottom
    if ((row_end - (current_row + 2)) > (col_end - col_start)) {
      recursive_division_maze(grid, current_row + 2, row_end, col_start, col_end, orientation, TRUE, type)
    } else {
      recursive_division_maze(grid, current_row + 2, row_end, col_start, col_end, "vertical", TRUE, type)
    }
    
  } else {
    possible_cols <- seq(col_start, col_end, by = 2)
    possible_rows <- seq(row_start - 1, row_end + 1, by = 2)
    
    if (length(possible_cols) == 0 || length(possible_rows) == 0) return()
    
    current_col <- sample(possible_cols, 1)
    row_random  <- sample(possible_rows, 1)
    
    for (r in (row_start - 1):(row_end + 1)) {
      if (r != row_random && r >= 0 && r < grid$rows) {
        if (type == "wall") {
          add_wall(grid, r, current_col)
        } else {
          add_weight(grid, r, current_col, 15)
        }
      }
    }
    
    # Subdivide left
    if ((row_end - row_start) > (current_col - 2 - col_start)) {
      recursive_division_maze(grid, row_start, row_end, col_start, current_col - 2, "horizontal", TRUE, type)
    } else {
      recursive_division_maze(grid, row_start, row_end, col_start, current_col - 2, orientation, TRUE, type)
    }
    
    # Subdivide right
    if ((row_end - row_start) > (col_end - (current_col + 2))) {
      recursive_division_maze(grid, row_start, row_end, current_col + 2, col_end, "horizontal", TRUE, type)
    } else {
      recursive_division_maze(grid, row_start, row_end, current_col + 2, col_end, orientation, TRUE, type)
    }
  }
}

#' Generate a random maze with walls and weights
random_maze <- function(grid, wall_density = 0.25, weight_density = 0.05) {
  for (r in 0:(grid$rows - 1)) {
    for (c in 0:(grid$cols - 1)) {
      id <- coord_to_id(r, c)
      if (id != grid$start && id != grid$target) {
        rand <- runif(1)
        if (rand < wall_density) {
          add_wall(grid, r, c)
        } else if (rand < wall_density + weight_density) {
          add_weight(grid, r, c, 15)
        }
      }
    }
  }
}

#' Generate a simple stair pattern
stair_pattern <- function(grid) {
  r <- grid$rows - 2
  c <- 1
  while (r > 0 && c < grid$cols - 1) {
    add_wall(grid, r, c)
    add_wall(grid, r, c + 1)
    r <- r - 1
    c <- c + 1
  }
  while (r < grid$rows - 2 && c < grid$cols - 1) {
    add_wall(grid, r, c)
    add_wall(grid, r, c + 1)
    r <- r + 1
    c <- c + 1
  }
}
