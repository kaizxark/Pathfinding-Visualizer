# ==============================================================================
# Pathfinding Visualizer in R: Visualization & Plotting Functions
# ==============================================================================

#' Print Grid as ASCII Art in the R Console
#'
#' @param grid The grid environment
#' @param path Character vector of node IDs in the shortest path
#' @param visited Character vector of visited node IDs
print_ascii_grid <- function(grid, path = character(0), visited = character(0)) {
  path_set <- as.list(rep(TRUE, length(path)))
  names(path_set) <- path
  
  visited_set <- as.list(rep(TRUE, length(visited)))
  names(visited_set) <- visited
  
  cat("+", rep("-", grid$cols), "+\n", sep = "")
  for (r in 0:(grid$rows - 1)) {
    cat("|")
    line <- character(grid$cols)
    for (c in 0:(grid$cols - 1)) {
      id <- coord_to_id(r, c)
      node <- grid$nodes[[id]]
      char <- " "
      
      if (id == grid$start) {
        char <- "S"
      } else if (id == grid$target) {
        char <- "T"
      } else if (!is.null(path_set[[id]])) {
        char <- "*"
      } else if (node$status == "wall") {
        char <- "#"
      } else if (node$weight > 0) {
        char <- "W"
      } else if (!is.null(visited_set[[id]])) {
        char <- "."
      }
      line[c + 1] <- char
    }
    cat(paste(line, collapse = ""), "|\n", sep = "")
  }
  cat("+", rep("-", grid$cols), "+\n", sep = "")
}

#' Plot the Grid using Base R Graphics
#'
#' @param grid The grid environment
#' @param path Character vector of shortest path IDs
#' @param visited Character vector of visited IDs
#' @param title Title of the plot
#' @param file_path Optional output image filename (e.g. "path_plot.png")
plot_grid <- function(grid, path = character(0), visited = character(0),
                      title = "Pathfinding Visualizer", file_path = NULL) {
  # Value mapping:
  # 0: unvisited, 1: visited, 2: wall, 3: weight, 4: shortest path, 5: start, 6: target
  mat <- matrix(0, nrow = grid$rows, ncol = grid$cols)
  
  # Visited
  for (id in visited) {
    coords <- id_to_coord(id)
    mat[coords["row"] + 1, coords["col"] + 1] <- 1
  }
  
  # Walls and weights
  for (id in ls(grid$nodes)) {
    node <- grid$nodes[[id]]
    coords <- id_to_coord(id)
    if (node$status == "wall") {
      mat[coords["row"] + 1, coords["col"] + 1] <- 2
    } else if (node$weight > 0) {
      mat[coords["row"] + 1, coords["col"] + 1] <- 3
    }
  }
  
  # Path
  for (id in path) {
    coords <- id_to_coord(id)
    mat[coords["row"] + 1, coords["col"] + 1] <- 4
  }
  
  # Start and Target
  s_coord <- id_to_coord(grid$start)
  t_coord <- id_to_coord(grid$target)
  mat[s_coord["row"] + 1, s_coord["col"] + 1] <- 5
  mat[t_coord["row"] + 1, t_coord["col"] + 1] <- 6
  
  # Orient matrix for image()
  mat_t <- t(mat[nrow(mat):1, ])
  
  colors <- c(
    "#FFFFFF", # 0: unvisited (white)
    "#66d9ef", # 1: visited (light cyan)
    "#22252a", # 2: wall (dark slate)
    "#fd971f", # 3: weight (orange)
    "#ffff33", # 4: path (yellow)
    "#a6e22e", # 5: start (green)
    "#f92672"  # 6: target (pink/red)
  )
  
  if (!is.null(file_path)) {
    png(file_path, width = 1000, height = 600, res = 120)
  }
  
  par(mar = c(2, 2, 3, 2))
  image(
    1:grid$cols, 1:grid$rows, mat_t,
    col = colors,
    axes = FALSE, xlab = "", ylab = "",
    main = title, zlim = c(0, 6)
  )
  box()
  
  legend(
    "bottom",
    legend = c("Start", "Target", "Wall", "Weight", "Visited", "Shortest Path"),
    fill = c("#a6e22e", "#f92672", "#22252a", "#fd971f", "#66d9ef", "#ffff33"),
    horiz = TRUE, bty = "n", inset = c(0, -0.05), xpd = TRUE, cex = 0.8
  )
  
  if (!is.null(file_path)) {
    dev.off()
    cat("Plot saved to:", file_path, "\n")
  }
}
