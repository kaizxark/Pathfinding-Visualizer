/*
 * Run statistics for the pathfinding visualizer.
 *
 * Keeps the latest run per algorithm (for the current board layout) so the
 * user can compare how different algorithms behave on the exact same board.
 * The current run is shown inline on the right of the descriptor row; the
 * full comparison opens in a dropdown on demand, so it never steals board
 * space. Everything lives in memory: changing the board (walls, weights,
 * start, target, maze, clear) throws the collected numbers away.
 */

const state = {
  rows: {},
  lastKey: null,
  layout: null
};

function labelFor(board) {
  const algorithm = board.currentAlgorithm;
  if (algorithm === "bfs") return "Breadth-first Search";
  if (algorithm === "dfs") return "Depth-first Search";
  if (algorithm === "dijkstra") return "Dijkstra's Algorithm";
  if (algorithm === "astar") return "A* Search";
  if (algorithm === "greedy") return "Greedy Best-first Search";
  if (algorithm === "CLA") {
    return board.currentHeuristic === "extraPoweredManhattanDistance" ?
      "Convergent Swarm" : "Swarm Algorithm";
  }
  if (algorithm === "bidirectional") return "Bidirectional Swarm";
  return algorithm || "Algorithm";
}

function shortLabelFor(board) {
  const algorithm = board.currentAlgorithm;
  if (algorithm === "bfs") return "BFS";
  if (algorithm === "dfs") return "DFS";
  if (algorithm === "dijkstra") return "Dijkstra";
  if (algorithm === "astar") return "A*";
  if (algorithm === "greedy") return "Greedy";
  if (algorithm === "CLA") {
    return board.currentHeuristic === "extraPoweredManhattanDistance" ?
      "Convergent Swarm" : "Swarm";
  }
  if (algorithm === "bidirectional") return "Bidirectional";
  return algorithm || "Algorithm";
}

function keyFor(board) {
  if (!board.currentAlgorithm) return null;
  return `${board.currentAlgorithm}|${board.currentHeuristic || ""}`;
}

// A cheap fingerprint of everything that changes the result of a search.
function layoutSignature(board) {
  const walls = [];
  const weights = [];
  for (const id in board.nodes) {
    const node = board.nodes[id];
    if (node.status === "wall") walls.push(id);
    else if (node.weight === 15) weights.push(id);
  }
  return [
    board.start,
    board.target,
    board.numberOfObjects ? board.object : "-",
    walls.join(","),
    weights.join(",")
  ].join("|");
}

function countVisited(nodesToAnimate) {
  const seen = new Set();
  if (nodesToAnimate) {
    for (let i = 0; i < nodesToAnimate.length; i++) {
      const node = nodesToAnimate[i];
      if (node && node.id) seen.add(node.id);
    }
  }
  return seen.size;
}

// Number of grid steps along the path that was found (start excluded).
function pathLength(board, success) {
  if (!success) return null;
  const nodes = board.nodes;

  if (board.currentAlgorithm === "bidirectional") {
    let middle = board.middleNode;
    if (middle === undefined || middle === null) return null;
    let steps = 0;
    let id = middle;

    while (id !== board.start) {
      const node = nodes[id];
      if (!node || !node.previousNode) return null;
      id = node.previousNode;
      steps++;
    }

    id = middle;
    while (id !== board.target) {
      const node = nodes[id];
      if (!node || !node.otherpreviousNode) return null;
      id = node.otherpreviousNode;
      steps++;
    }

    return steps;
  }

  let steps = 0;
  let id = board.target;
  while (id !== board.start) {
    const node = nodes[id];
    if (!node || !node.previousNode) return null;
    id = node.previousNode;
    steps++;
  }
  return steps;
}

// True weighted path cost (node weights + turn costs). Only algorithms that
// track a real cost expose it; greedy/CLA store heuristic-contaminated values
// and BFS/DFS have no weighted cost at all, so they show a dash instead.
function pathCost(board, success) {
  if (!success) return null;
  const algorithm = board.currentAlgorithm;
  if (algorithm !== "dijkstra" && algorithm !== "astar" && algorithm !== "bidirectional") {
    return null;
  }

  if (algorithm === "bidirectional") {
    const middle = board.middleNode;
    if (middle === undefined || middle === null) return null;
    const node = board.nodes[middle];
    if (!node) return null;
    const total = node.distance + node.otherdistance;
    return Number.isFinite(total) ? total : null;
  }

  const target = board.nodes[board.target];
  if (!target || !Number.isFinite(target.distance)) return null;
  return target.distance;
}

function formatNumber(value) {
  if (value === null || value === undefined || !Number.isFinite(value)) return "&mdash;";
  return Number.isInteger(value) ? String(value) : value.toFixed(1);
}

function formatTime(ms) {
  if (ms === null || ms === undefined || !Number.isFinite(ms)) return "&mdash;";
  if (ms >= 100) return `${ms.toFixed(0)} ms`;
  if (ms >= 10) return `${ms.toFixed(1)} ms`;
  return `${ms.toFixed(2)} ms`;
}

function metric(label, value) {
  return `<span class="runStats-metric">${label} <b>${value}</b></span>`;
}

function renderSummary() {
  const current = document.getElementById("runStatsCurrent");
  const toggle = document.getElementById("runStatsToggle");
  if (!current || !toggle) return;

  const row = state.lastKey ? state.rows[state.lastKey] : null;
  if (!row) {
    current.textContent = "No runs yet";
    toggle.classList.add("is-empty");
    toggle.classList.remove("is-failed");
    return;
  }

  toggle.classList.remove("is-empty");
  toggle.classList.toggle("is-failed", !row.success);

  const parts = [
    `<span class="runStats-name">${row.shortLabel}</span>`,
    metric("Nodes", row.nodes),
    metric("Path", row.path === null ? "&mdash;" : row.path),
    metric("Cost", formatNumber(row.cost)),
    metric("Time", formatTime(row.time))
  ];
  current.innerHTML = parts.join('<span class="runStats-sep">&middot;</span>');
}

function renderMenu() {
  const body = document.getElementById("runStatsBody");
  if (!body) return;

  const rows = Object.keys(state.rows).map(key => state.rows[key]);
  if (!rows.length) {
    body.innerHTML = '<div class="runStats-empty">Run an algorithm to compare its stats.</div>';
    return;
  }

  rows.sort((a, b) => {
    if (a.success !== b.success) return a.success ? -1 : 1;
    if (a.nodes !== b.nodes) return a.nodes - b.nodes;
    return a.label.localeCompare(b.label);
  });

  const successful = rows.filter(row => row.success);
  const bestNodes = successful.length ?
    Math.min(...successful.map(row => row.nodes)) : null;

  let html = '<table class="runStats-table"><thead><tr>' +
    '<th>Algorithm</th>' +
    '<th title="Unique nodes visited">Nodes</th>' +
    '<th title="Steps along the path that was found">Path</th>' +
    '<th title="Weighted path cost (weights + turns), shown when the algorithm tracks one">Cost</th>' +
    '<th title="Algorithm execution time, animation excluded">Time</th>' +
    '</tr></thead><tbody>';

  rows.forEach(row => {
    const classes = [];
    if (row.key === state.lastKey) classes.push("is-current");
    if (row.success && row.nodes === bestNodes) classes.push("is-best");
    if (!row.success) classes.push("is-failed");
    const runs = row.runs > 1 ? `<span class="runStats-runs">&times;${row.runs}</span>` : "";
    html += `<tr class="${classes.join(" ")}">` +
      `<td class="runStats-algo" title="${row.label}">${row.label}${runs}</td>` +
      `<td>${row.nodes}</td>` +
      `<td>${row.path === null ? "&mdash;" : row.path}</td>` +
      `<td>${formatNumber(row.cost)}</td>` +
      `<td>${formatTime(row.time)}</td>` +
      `</tr>`;
  });

  html += '</tbody></table>';
  body.innerHTML = html;
}

function render() {
  renderSummary();
  renderMenu();
}

function isOpen() {
  const menu = document.getElementById("runStatsMenu");
  return Boolean(menu && !menu.hidden);
}

function setOpen(open) {
  const menu = document.getElementById("runStatsMenu");
  const toggle = document.getElementById("runStatsToggle");
  if (menu) menu.hidden = !open;
  if (toggle) {
    toggle.setAttribute("aria-expanded", open ? "true" : "false");
    toggle.title = open ? "Hide run comparison" : "Show run comparison";
  }
  if (open) renderMenu();
}

function reset() {
  state.rows = {};
  state.lastKey = null;
  state.layout = null;
  setOpen(false);
  render();
}

function invalidate() {
  if (!Object.keys(state.rows).length && state.layout === null) return;
  reset();
}

function record(board, success, elapsedMs, nodesToAnimate) {
  const key = keyFor(board);
  if (!key) return;

  const layout = layoutSignature(board);
  if (state.layout !== layout) {
    state.rows = {};
    state.layout = layout;
  }

  const previous = state.rows[key];
  state.rows[key] = {
    key: key,
    label: labelFor(board),
    shortLabel: shortLabelFor(board),
    success: Boolean(success),
    nodes: countVisited(nodesToAnimate),
    path: pathLength(board, success),
    cost: pathCost(board, success),
    time: elapsedMs,
    runs: previous ? previous.runs + 1 : 1
  };
  state.lastKey = key;
  render();
}

if (typeof document !== "undefined") {
  const toggle = document.getElementById("runStatsToggle");
  const resetButton = document.getElementById("runStatsReset");

  if (toggle) {
    toggle.addEventListener("click", () => setOpen(!isOpen()));
  }
  if (resetButton) {
    resetButton.addEventListener("click", reset);
  }
  document.addEventListener("click", event => {
    if (!isOpen()) return;
    const root = document.getElementById("runStats");
    if (root && !root.contains(event.target)) setOpen(false);
  });
  document.addEventListener("keydown", event => {
    if (event.key === "Escape") setOpen(false);
  });

  render();
}

module.exports = {
  record: record,
  invalidate: invalidate,
  reset: reset,
  render: render
};
