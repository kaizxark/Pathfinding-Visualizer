# Pathfinding Visualizer (R Implementation)

This directory contains a complete, faithful, and idiomatic port of the **Pathfinding Visualizer** algorithms into the **R programming language**.

All algorithm mechanics, directional turn penalties, heuristics, tie-breaking criteria, and maze generation patterns from the original JavaScript project by Clement Mihailescu have been preserved.

---

## 📁 Directory Structure

```
R/
├── grid.R                 # Node and Grid data structures, neighbor queries, turn mechanics
├── unweighted_search.R    # Breadth-First Search (BFS) & Depth-First Search (DFS)
├── dijkstra.R             # Dijkstra's Algorithm (weighted with directional costs)
├── astar.R                # A* Search (Manhattan heuristic, turn penalties, tie-breaking)
├── greedy_and_swarm.R     # Greedy Best-First, Swarm Algorithm, Convergent Swarm
├── bidirectional.R        # Bidirectional Swarm Search (two simultaneous frontiers)
├── maze_algorithms.R      # Recursive Division Maze, Random Maze, Stair Pattern
├── visualize.R            # Base R image plotting and terminal ASCII grid visualization
├── demo.R                 # Standalone benchmark and comparison demo across all algorithms
├── app.R                  # Full interactive R Shiny web application
├── api.R                  # Plumber REST API endpoints for external integration
└── README.md              # Documentation and usage guide
```

---

## 🧠 Algorithms Implemented

| Algorithm | Category | Guarantees Shortest Path? | Description |
| :--- | :--- | :---: | :--- |
| **Dijkstra's Algorithm** | Weighted | **Yes** | Optimal pathfinder for weighted graphs; explores equidistant nodes radially. |
| **A* Search** | Weighted | **Yes** | Evaluates $f(n) = g(n) + h(n)$ using Manhattan distance; faster than Dijkstra. |
| **Breadth-First Search** | Unweighted | **Yes** | FIFO queue exploration; ideal for unweighted grids. |
| **Depth-First Search** | Unweighted | **No** | LIFO stack exploration; dives deep before backtracking. Poor for pathfinding. |
| **Greedy Best-First** | Weighted | **No** | Evaluates solely by heuristic $h(n)$ to target; very fast but non-optimal. |
| **Swarm Algorithm** | Weighted | **No** | Mixture of Dijkstra and A* co-developed by Clement & Hussein. |
| **Convergent Swarm** | Weighted | **No** | Faster, exponential heuristic-heavy variant of the Swarm Algorithm. |
| **Bidirectional Search** | Weighted | **No** | Simultaneous search frontiers expanding from start and target. |
| **Recursive Division** | Maze Gen | — | Recursively divides chambers with walls and random passages. |

---

## ⚙️ Key Technical Details & R Mapping

1. **Grid & Node Representation**:
   - Nodes are encapsulated in R environments (`new.env(hash = TRUE)`), providing $O(1)$ mutable reference semantics identical to JavaScript object references.
   - Coordinates use 0-indexed `"row-col"` strings (e.g. `"10-15"`) to match the visualizer's coordinate space.

2. **Directional Turning Cost (`get_turn_distance`)**:
   - Replicates the turn-aware movement costs from `getDistance.js`:
     - Straight move forward: cost = 1
     - 90-degree turn + forward: cost = 2
     - 180-degree turn + forward: cost = 3

3. **Heuristics & Tie-Breaking**:
   - A* uses Manhattan distance $h = |\Delta x| + |\Delta y|$ and performs secondary tie-breaking on the smaller $h(n)$ when $f(n)$ values are equal.
   - Swarm algorithm incorporates $(cost + weight) \times h(n)$ balancing distance from start with estimated distance to target.

---

## 🚀 How to Run

### 1. Run the Standalone Benchmark Demo
```bash
Rscript R/demo.R
```
This runs a benchmark comparing all 8 algorithms on an identical grid with walls and weights, prints execution times, nodes visited, and renders an ASCII visualization of the shortest path.

### 2. Run the Interactive Shiny Web App
If you have R and `shiny` installed:
```r
install.packages("shiny")
shiny::runApp("R/app.R")
```
This opens an interactive browser UI where you can choose algorithms, generate mazes, and visualize the paths in real-time.

### 3. Run the Plumber REST API
If you have R and `plumber` installed:
```r
install.packages("plumber")
pr <- plumber::plumb("R/api.R")
pr$run(port = 8000)
```
- `POST /pathfind`: Returns visited nodes and shortest path.
- `POST /maze`: Returns generated maze walls and weights.
- `GET /health`: Healthcheck.

---

## 📊 Example Demo Output

```
================================================================
      PATHFINDING VISUALIZER (R IMPLEMENTATION DEMO)           
================================================================

Algorithm            | Found   | Nodes Visited   | Path Length  | Time (ms) 
---------------------------------------------------------------------------
BFS                  | TRUE    | 248             | 35           | 3.42      
DFS                  | TRUE    | 182             | 79           | 2.85      
Dijkstra             | TRUE    | 274             | 35           | 6.12      
A* Search            | TRUE    | 116             | 35           | 2.94      
Greedy Best-First    | TRUE    | 42              | 39           | 1.18      
Swarm                | TRUE    | 168             | 35           | 4.20      
Convergent Swarm     | TRUE    | 88              | 37           | 2.31      
Bidirectional        | TRUE    | 134             | 36           | 3.88      
---------------------------------------------------------------------------
```
