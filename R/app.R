# Pathfinding Visualizer in R
# Canonical interactive interface for the R implementation.
# Run with: shiny::runApp("R")

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("The Shiny package is required. Install it with install.packages('shiny').")
}

library(shiny)

app_dir <- tryCatch(
  normalizePath(dirname(sys.frame(1)$ofile), mustWork = FALSE),
  error = function(e) normalizePath("R", mustWork = FALSE)
)
if (!dir.exists(app_dir)) app_dir <- normalizePath("R", mustWork = FALSE)

module_files <- c(
  "grid.R", "unweighted_search.R", "dijkstra.R", "astar.R",
  "greedy_and_swarm.R", "bidirectional.R", "maze_algorithms.R", "visualize.R"
)
for (module in module_files) source(file.path(app_dir, module), local = TRUE)

algorithm_choices <- c(
  "Dijkstra's Algorithm" = "dijkstra",
  "A* Search" = "astar",
  "Breadth-First Search (BFS)" = "bfs",
  "Depth-First Search (DFS)" = "dfs",
  "Greedy Best-First Search" = "greedy",
  "Swarm Algorithm" = "swarm",
  "Convergent Swarm Algorithm" = "convergent_swarm",
  "Bidirectional Search" = "bidirectional"
)

maze_choices <- c(
  "None" = "none",
  "Recursive Division Maze" = "recursive_division",
  "Random Walls and Weights" = "random",
  "Stair Pattern" = "stair"
)

app_css <- "
  :root { --ink:#172033; --muted:#667085; --line:#e5e7eb; --blue:#2563eb; --panel:#ffffff; --bg:#f6f8fc; }
  body { background:var(--bg); color:var(--ink); font-family:Inter,system-ui,-apple-system,BlinkMacSystemFont,'Segoe UI',sans-serif; }
  .navbar { background:#111827; border:0; border-radius:0; margin-bottom:0; }
  .navbar-brand { color:#fff !important; font-weight:700; letter-spacing:-.02em; }
  .app-shell { max-width:1400px; margin:0 auto; padding:28px 22px 42px; }
  .hero { margin-bottom:22px; }
  .hero h1 { font-size:32px; margin:0 0 7px; letter-spacing:-.04em; }
  .hero p { color:var(--muted); margin:0; }
  .control-card, .visual-card { background:var(--panel); border:1px solid var(--line); border-radius:16px; box-shadow:0 8px 30px rgba(15,23,42,.05); }
  .control-card { padding:20px 20px 14px; }
  .visual-card { padding:18px; min-height:620px; }
  .control-card h3 { font-size:16px; margin:0 0 16px; }
  .form-group { margin-bottom:15px; }
  .control-label { font-weight:600; font-size:13px; }
  .form-control { border-color:#d9dee8; border-radius:9px; box-shadow:none; }
  .btn { border-radius:9px; font-weight:600; }
  .btn-primary { background:var(--blue); border-color:var(--blue); }
  .btn-default { border-color:#d9dee8; }
  .action-row { display:flex; gap:9px; flex-wrap:wrap; margin-top:18px; }
  .section-label { color:var(--muted); font-size:12px; font-weight:700; letter-spacing:.08em; text-transform:uppercase; margin:20px 0 9px; }
  .metric-table { font-size:13px; }
  .metric-table th { color:var(--muted); font-weight:600; }
  .metric-table td, .metric-table th { padding:7px 5px !important; border-top:1px solid #eef0f4 !important; }
  .plot-wrap { overflow:auto; }
  .shiny-plot-output { width:100% !important; }
  .footer-note { color:var(--muted); font-size:12px; margin-top:20px; }
"

ui <- fluidPage(
  tags$head(tags$style(HTML(app_css))),
  div(class = "app-shell",
    div(class = "hero",
      h1("Pathfinding Visualizer"),
      p("Explore grid-search algorithms and maze patterns with an R/Shiny interface.")
    ),
    fluidRow(
      column(3,
        div(class = "control-card",
          h3("Visualizer controls"),
          selectInput("algo", "Algorithm", choices = algorithm_choices),
          selectInput("maze", "Board pattern", choices = maze_choices),
          fluidRow(
            column(6, numericInput("rows", "Rows", value = 18, min = 10, max = 35, step = 1)),
            column(6, numericInput("cols", "Columns", value = 35, min = 15, max = 60, step = 1))
          ),
          div(class = "action-row",
            actionButton("run_btn", "Visualize path", class = "btn-primary"),
            actionButton("reset_btn", "Reset board", class = "btn-default")
          ),
          div(class = "section-label", "Run statistics"),
          tableOutput("metrics_table"),
          p(class = "footer-note", "Algorithms and rendering are implemented in R. The app is designed to run with a Shiny server.")
        )
      ),
      column(9,
        div(class = "visual-card",
          div(class = "section-label", "Board"),
          div(class = "plot-wrap", plotOutput("grid_plot", height = "570px"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  board_state <- reactiveVal(NULL)
  result_state <- reactiveVal(NULL)

  build_board <- function() {
    rows <- as.integer(input$rows)
    cols <- as.integer(input$cols)
    board <- create_grid(
      rows = rows,
      cols = cols,
      start_coord = c(round(rows / 2), 2),
      target_coord = c(round(rows / 2), cols - 3)
    )
    board <- switch(input$maze,
      recursive_division = recursive_division_maze(board),
      random = random_maze(board, wall_density = 0.22, weight_density = 0.05),
      stair = stair_pattern(board),
      board
    )
    board_state(board)
    result_state(NULL)
  }

  observeEvent(list(input$rows, input$cols, input$maze), build_board, ignoreInit = FALSE)
  observeEvent(input$reset_btn, build_board)

  observeEvent(input$run_btn, {
    if (is.null(board_state())) build_board()
    board <- board_state()
    started <- Sys.time()
    result <- switch(input$algo,
      dijkstra = dijkstra(board),
      astar = astar(board),
      bfs = bfs(board),
      dfs = dfs(board),
      greedy = greedy_best_first_search(board),
      swarm = swarm_algorithm(board),
      convergent_swarm = convergent_swarm(board),
      bidirectional = bidirectional_search(board)
    )
    result$elapsed_ms <- round(as.numeric(difftime(Sys.time(), started, units = "secs")) * 1000, 2)
    result_state(result)
  })

  output$grid_plot <- renderPlot({
    board <- board_state()
    validate(need(!is.null(board), "Preparing the board..."))
    result <- result_state()
    path <- if (!is.null(result)) result$shortest_path else character(0)
    visited <- if (!is.null(result)) result$visited_order else character(0)
    caption <- if (is.null(result)) {
      "Choose an algorithm and click Visualize path"
    } else {
      paste(result$algorithm, "| Visited:", result$nodes_visited_count, "| Path:", result$path_length)
    }
    plot_grid(board, path, visited, title = caption)
  })

  output$metrics_table <- renderTable({
    result <- result_state()
    if (is.null(result)) return(data.frame(Status = "Not run yet", check.names = FALSE))
    data.frame(
      Metric = c("Algorithm", "Path found", "Nodes visited", "Shortest path", "Execution time (ms)"),
      Value = c(result$algorithm, as.character(result$found), result$nodes_visited_count, result$path_length, result$elapsed_ms),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, hover = TRUE)
}

shinyApp(ui = ui, server = server)
