# ==============================================================================
# Pathfinding Visualizer (100% R Shiny Application)
# Complete frontend & algorithmic engine converted into R/Shiny.
# ==============================================================================

library(shiny)

if (!exists("r_solve_board")) {
  source("R/engine.R")
  source("R/maze_algorithms.R")
  source("R/run_stats.R")
  source("R/ui_assets.R")
  source("R/ui_styles.R")
  source("R/ui_client.R")
}

pv_assets <- pv_get_assets()

ui <- bootstrapPage(
  title = "Pathfinding Visualizer",
  tags$head(
    tags$link(rel = "shortcut icon", type = "image/svg+xml", href = pv_assets$circle),
    tags$style(HTML(pv_build_css(pv_assets)))
  ),
  tags$div(
    id = "navbarDiv",
    tags$nav(
      class = "navbar navbar-inverse",
      tags$div(
        class = "container-fluid",
        tags$div(
          class = "navbar-header",
          tags$a(id = "refreshButton", class = "navbar-brand", href = "#", "Pathfinding Visualizer")
        ),
        tags$ul(
          class = "nav navbar-nav",
          tags$li(
            class = "dropdown",
            tags$a(
              class = "dropdown-toggle",
              `data-toggle` = "dropdown",
              href = "#",
              "Algorithms ",
              tags$span(class = "caret")
            ),
            tags$ul(
              class = "dropdown-menu",
              tags$li(id = "startButtonDijkstra", tags$a(href = "#", "Dijkstra's Algorithm")),
              tags$li(id = "startButtonAStar2", tags$a(href = "#", "A* Search")),
              tags$li(id = "startButtonGreedy", tags$a(href = "#", "Greedy Best-first Search")),
              tags$li(id = "startButtonAStar", tags$a(href = "#", "Swarm Algorithm")),
              tags$li(id = "startButtonAStar3", tags$a(href = "#", "Convergent Swarm Algorithm")),
              tags$li(id = "startButtonBidirectional", tags$a(href = "#", "Bidirectional Swarm Algorithm")),
              tags$li(id = "startButtonBFS", tags$a(href = "#", "Breadth-first Search")),
              tags$li(id = "startButtonDFS", tags$a(href = "#", "Depth-first Search"))
            )
          ),
          tags$li(
            class = "dropdown",
            tags$a(
              class = "dropdown-toggle",
              `data-toggle` = "dropdown",
              href = "#",
              "Mazes & Patterns ",
              tags$span(class = "caret")
            ),
            tags$ul(
              class = "dropdown-menu",
              tags$li(id = "startButtonCreateMazeTwo", tags$a(href = "#", "Recursive Division")),
              tags$li(id = "startButtonCreateMazeThree", tags$a(href = "#", "Recursive Division (vertical skew)")),
              tags$li(id = "startButtonCreateMazeFour", tags$a(href = "#", "Recursive Division (horizontal skew)")),
              tags$li(id = "startButtonCreateMazeOne", tags$a(href = "#", "Basic Random Maze")),
              tags$li(id = "startButtonCreateMazeWeights", tags$a(href = "#", "Basic Weight Maze")),
              tags$li(id = "startStairDemonstration", tags$a(href = "#", "Simple Stair Pattern"))
            )
          ),
          tags$li(id = "startButtonAddObject", tags$a(href = "#", "Add Bomb")),
          tags$li(
            id = "startButtonStart",
            tags$button(id = "actualStartButton", class = "btn btn-default navbar-btn", type = "button", "Visualize!")
          ),
          tags$li(id = "startButtonClearBoard", tags$a(href = "#", "Clear Board")),
          tags$li(id = "startButtonClearWalls", tags$a(href = "#", "Clear Walls & Weights")),
          tags$li(id = "startButtonClearPath", tags$a(href = "#", "Clear Path")),
          tags$li(
            class = "dropdown",
            tags$a(
              id = "adjustSpeed",
              class = "dropdown-toggle",
              `data-toggle` = "dropdown",
              href = "#",
              "Speed: Fast ",
              tags$span(class = "caret")
            ),
            tags$ul(
              class = "dropdown-menu",
              tags$li(id = "adjustFast", tags$a(href = "#", "Fast")),
              tags$li(id = "adjustAverage", tags$a(href = "#", "Average")),
              tags$li(id = "adjustSlow", tags$a(href = "#", "Slow"))
            )
          )
        )
      )
    )
  ),
  tags$div(
    id = "mainGrid",
    tags$div(
      id = "mainText",
      tags$ul(
        tags$li(tags$div(class = "start"), "Start Node"),
        tags$li(tags$div(class = "target"), "Target Node"),
        tags$li(id = "bombLegend", tags$div(class = "object"), "Bomb Node"),
        tags$li(id = "weightLegend", tags$div(class = "borderlessWeight"), "Weight Node"),
        tags$li(tags$div(class = "unvisited"), "Unvisited Node"),
        tags$li(tags$div(class = "visited"), tags$div(class = "visitedobject"), "Visited Nodes"),
        tags$li(tags$div(class = "shortest-path"), "Shortest-path Node"),
        tags$li(tags$div(class = "wall"), "Wall Node")
      )
    ),
    tags$div(
      id = "statusBar",
      tags$div(id = "algorithmDescriptor", "Pick an algorithm and visualize it!"),
      tags$div(
        id = "runStats",
        class = "runStats",
        tags$button(
          id = "runStatsToggle",
          type = "button",
          class = "runStats-summary is-empty",
          `aria-haspopup` = "true",
          `aria-expanded` = "false",
          title = "Show run comparison",
          tags$span(id = "runStatsCurrent", class = "runStats-current", `aria-live` = "polite", "No runs yet"),
          tags$span(class = "runStats-caret", `aria-hidden` = "true", HTML("&#9662;"))
        ),
        tags$div(
          id = "runStatsMenu",
          class = "runStats-menu",
          hidden = NA,
          tags$div(
            class = "runStats-menu-head",
            tags$span(
              class = "runStats-menu-title",
              "Run comparison ",
              tags$span(class = "runStats-menu-note", HTML("latest per algorithm &middot; same board"))
            ),
            tags$button(id = "runStatsReset", type = "button", title = "Reset run stats", "Reset")
          ),
          tags$div(
            id = "runStatsBody",
            class = "runStats-body",
            tags$div(class = "runStats-empty", "Run an algorithm to compare its stats.")
          )
        )
      )
    ),
    tags$table(id = "board")
  ),
  tags$script(HTML(pv_build_client_script()))
)

server <- function(input, output, session) {
  stats_store <- reactiveValues(rows = list(), last_key = NULL, layout = NULL)

  reset_stats_store <- function() {
    stats_store$rows <- list()
    stats_store$last_key <- NULL
    stats_store$layout <- NULL
    session$sendCustomMessage("pv_stats", pv_build_stats_payload(list(rows = list(), last_key = NULL)))
  }

  observeEvent(input$pv_stats_reset, {
    reset_stats_store()
  }, ignoreInit = TRUE)

  observeEvent(input$pv_stats_invalidate, {
    if (length(stats_store$rows) > 0L || !is.null(stats_store$layout)) {
      reset_stats_store()
    }
  }, ignoreInit = TRUE)

  observeEvent(input$pv_maze_req, {
    req <- input$pv_maze_req
    if (is.null(req$maze_type)) return()
    reset_stats_store()

    mres <- r_generate_maze(
      maze_type = as.character(req$maze_type),
      rows = as.integer(req$rows),
      cols = as.integer(req$cols),
      start_id = as.character(req$start),
      target_id = as.character(req$target),
      object_id = if (!is.null(req$object)) as.character(req$object) else ""
    )

    session$sendCustomMessage("pv_maze_res", list(
      cells = I(mres$cells),
      cell_type = mres$cell_type,
      animate = isTRUE(mres$animate)
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$pv_solve_req, {
    req <- input$pv_solve_req
    if (is.null(req$algorithm) || !nzchar(as.character(req$algorithm))) return()

    algo <- as.character(req$algorithm)
    heur <- if (!is.null(req$heuristic) && nzchar(as.character(req$heuristic))) {
      as.character(req$heuristic)
    } else {
      "manhattanDistance"
    }
    walls <- pv_parse_id_list(req$walls, req$walls_str)
    weights <- pv_parse_id_list(req$weights, req$weights_str)
    obj_id <- if (!is.null(req$object)) as.character(req$object) else ""

    sol <- r_solve_board(
      algorithm = algo,
      heuristic = heur,
      rows = as.integer(req$rows),
      cols = as.integer(req$cols),
      start_id = as.character(req$start),
      target_id = as.character(req$target),
      object_id = obj_id,
      walls = walls,
      weights = weights
    )

    # Record stats in R when no Bomb object is active
    if (!isTRUE(sol$has_object)) {
      key <- paste(algo, if (!is.null(req$heuristic)) as.character(req$heuristic) else "", sep = "|")
      sig <- pv_layout_signature(req, walls = walls, weights = weights)
      if (!identical(stats_store$layout, sig)) {
        stats_store$rows <- list()
        stats_store$layout <- sig
      }
      prev <- stats_store$rows[[key]]
      lbl <- pv_algo_labels(algo, heur)
      rows_copy <- stats_store$rows
      rows_copy[[key]] <- list(
        key = key,
        label = lbl$label,
        short = lbl$short,
        success = isTRUE(sol$success),
        nodes = as.integer(sol$nodes_visited),
        path = if (is.null(sol$path_steps)) NULL else as.integer(sol$path_steps),
        cost = sol$cost,
        time = sol$elapsed_ms,
        runs = if (is.null(prev)) 1L else prev$runs + 1L
      )
      stats_store$rows <- rows_copy
      stats_store$last_key <- key
      session$sendCustomMessage("pv_stats", pv_build_stats_payload(list(
        rows = rows_copy,
        last_key = key
      )))
    }

    format_phase <- function(ph) {
      if (is.null(ph)) return(NULL)
      list(
        visited = I(ph$visited),
        path_ids = I(ph$path_ids),
        path_dirs = I(ph$path_dirs),
        target_dir = as.character(ph$target_dir)
      )
    }

    session$sendCustomMessage("pv_solve_res", list(
      instant = isTRUE(req$instant),
      has_object = isTRUE(sol$has_object),
      search_type = sol$search_type,
      bidirectional = isTRUE(sol$bidirectional),
      success = isTRUE(sol$success),
      phase1 = format_phase(sol$phase1),
      phase2 = format_phase(sol$phase2)
    ))
  }, ignoreInit = TRUE)
}

shinyApp(ui = ui, server = server)
