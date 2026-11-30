# ==============================================================================
# Pathfinding Visualizer in R: Interactive Shiny Web Application
# ==============================================================================

# To run this Shiny app in R:
#   install.packages("shiny")
#   shiny::runApp("R/app.R")

if (requireNamespace("shiny", quietly = TRUE)) {
  library(shiny)
  
  # Source modules
  source("grid.R")
  source("unweighted_search.R")
  source("dijkstra.R")
  source("astar.R")
  source("greedy_and_swarm.R")
  source("bidirectional.R")
  source("maze_algorithms.R")
  source("visualize.R")
  
  ui <- fluidPage(
    titlePanel("Pathfinding Visualizer (R Shiny Edition)"),
    sidebarLayout(
      sidebarPanel(
        selectInput("algo", "Choose Algorithm:", choices = c(
          "Dijkstra's Algorithm" = "dijkstra",
          "A* Search" = "astar",
          "Breadth-First Search (BFS)" = "bfs",
          "Depth-First Search (DFS)" = "dfs",
          "Greedy Best-First Search" = "greedy",
          "Swarm Algorithm" = "swarm",
          "Convergent Swarm Algorithm" = "convergent_swarm",
          "Bidirectional Search" = "bidirectional"
        )),
        selectInput("maze", "Generate Maze / Pattern:", choices = c(
          "None" = "none",
          "Recursive Division Maze" = "recursive_division",
          "Random Walls & Weights" = "random",
          "Stair Pattern" = "stair"
        )),
        numericInput("rows", "Grid Rows:", value = 18, min = 10, max = 35),
        numericInput("cols", "Grid Columns:", value = 35, min = 15, max = 60),
        actionButton("run_btn", "Visualize Path!", class = "btn-success"),
        actionButton("reset_btn", "Reset Board", class = "btn-default"),
        hr(),
        h4("Algorithm Performance"),
        tableOutput("metrics_table"),
        hr(),
        p(em("Ported from Clement Mihailescu's Pathfinding Visualizer to R."))
      ),
      mainPanel(
        plotOutput("grid_plot", height = "550px")
      )
    )
  )
  
  server <- function(input, output, session) {
    board_state <- reactiveVal(NULL)
    result_state <- reactiveVal(NULL)
    
    init_board <- function() {
      r <- input$rows
      c <- input$cols
      g <- create_grid(rows = r, cols = c, start_coord = c(round(r/2), 2), target_coord = c(round(r/2), c - 3))
      
      if (input$maze == "recursive_division") {
        recursive_division_maze(g)
      } else if (input$maze == "random") {
        random_maze(g, wall_density = 0.22, weight_density = 0.05)
      } else if (input$maze == "stair") {
        stair_pattern(g)
      }
      
      board_state(g)
      result_state(NULL)
    }
    
    observeEvent(input$maze, { init_board() })
    observeEvent(input$reset_btn, { init_board() })
    
    observeEvent(input$run_btn, {
      if (is.null(board_state())) init_board()
      g <- board_state()
      
      t_start <- Sys.time()
      res <- switch(input$algo,
        "dijkstra" = dijkstra(g),
        "astar" = astar(g),
        "bfs" = bfs(g),
        "dfs" = dfs(g),
        "greedy" = greedy_best_first_search(g),
        "swarm" = swarm_algorithm(g),
        "convergent_swarm" = convergent_swarm(g),
        "bidirectional" = bidirectional_search(g)
      )
      t_end <- Sys.time()
      res$elapsed_ms <- round(as.numeric(difftime(t_end, t_start, units = "secs")) * 1000, 2)
      result_state(res)
    })
    
    output$grid_plot <- renderPlot({
      g <- board_state()
      if (is.null(g)) {
        init_board()
        g <- board_state()
      }
      res <- result_state()
      
      path <- if (!is.null(res)) res$shortest_path else character(0)
      visited <- if (!is.null(res)) res$visited_order else character(0)
      title <- if (!is.null(res)) paste(res$algorithm, "- Visited:", res$nodes_visited_count, "| Path:", res$path_length) else "Pick an algorithm and click 'Visualize Path!'"
      
      plot_grid(g, path, visited, title = title)
    })
    
    output$metrics_table <- renderTable({
      res <- result_state()
      if (is.null(res)) return(data.frame(Status = "Not run yet"))
      data.frame(
        Metric = c("Algorithm", "Path Found", "Nodes Visited", "Shortest Path Length", "Execution Time (ms)"),
        Value = c(res$algorithm, as.character(res$found), res$nodes_visited_count, res$path_length, res$elapsed_ms)
      )
    })
  }
  
  # shinyApp(ui = ui, server = server)
}
