# Pathfinding Visualizer (R Implementation)

This directory contains the pathfinding algorithms, maze generators, visualization helpers, and the canonical interactive interface for the project, implemented in R.

## Directory structure

```text
R/
├── grid.R                 # Grid and node data structures
├── unweighted_search.R    # Breadth-first and depth-first search
├── dijkstra.R             # Dijkstra's algorithm
├── astar.R                # A* search
├── greedy_and_swarm.R     # Greedy, Swarm, and Convergent Swarm
├── bidirectional.R        # Bidirectional search
├── maze_algorithms.R      # Maze and board-pattern generators
├── visualize.R            # Base R grid rendering
├── demo.R                 # Standalone benchmark/demo
├── app.R                  # Canonical R/Shiny interface
├── api.R                  # Plumber API endpoints
└── README.md              # This guide
```

## Algorithms

The implementation includes Dijkstra, A*, breadth-first search, depth-first search, Greedy Best-First, Swarm, Convergent Swarm, Bidirectional Search, Recursive Division, random walls and weights, and the Stair Pattern.

## Run the Shiny interface

From the repository root:

```r
install.packages("shiny")
shiny::runApp("R")
```

The app is intentionally self-contained: `R/app.R` resolves and sources its sibling modules, so it can be launched either with `shiny::runApp("R")` or by sourcing the file from the repository root.

## Run the demo

```bash
Rscript R/demo.R
```

## Run the Plumber API

```r
install.packages("plumber")
pr <- plumber::plumb("R/api.R")
pr$run(port = 8000)
```

The API exposes `POST /pathfind`, `POST /maze`, and `GET /health`.

## Vercel deployment constraint

A genuine Shiny deployment needs a long-running R process and a session-capable connection for each browser client. Vercel's supported project runtimes do not include R/Shiny, so Vercel can host static files from this repository but cannot run this Shiny app as a real interactive Shiny server. This repository therefore keeps `R/app.R` as the canonical all-R interface and does not claim that a static Vercel deployment is a Shiny deployment. To run the interface, use an R/Shiny-capable host or local R installation.
