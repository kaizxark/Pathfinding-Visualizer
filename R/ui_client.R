# ==============================================================================
# Pathfinding Visualizer (Pure R Shiny): Optimized Client Bridge & Animator
# Zero drag flood, single-bind dropdown handlers, fast-drag special nodes,
# compact string payloads, viewport-aware grid fill, and rAF wave batching.
# ==============================================================================

pv_build_client_script <- function() {
  paste0("
(function() {
  function BoardClient() {
    this.height = 0;
    this.width = 0;
    this.start = null;
    this.target = null;
    this.nodes = {};
    this.nodeEls = {};
    this.mouseDown = false;
    this.dragSpecial = null;
    this.keyDown = false;
    this.algoDone = false;
    this.currentAlgorithm = null;
    this.currentHeuristic = null;
    this.buttonsOn = true;
    this.speed = 'fast';
    this.animTimer = null;
    this.animRaf = null;
    this.redoPending = false;
    this.redoQueued = false;
    this.redoRaf = null;
    this.statsActive = false;
  }

  var board = new BoardClient();

  function setNodeClass(id, cls) {
    var el = board.nodeEls[id] || document.getElementById(id);
    if (el && el.className !== cls) el.className = cls;
  }

  function invalidateStats() {
    if (!board.statsActive) return;
    board.statsActive = false;
    var cur = document.getElementById('runStatsCurrent');
    var toggle = document.getElementById('runStatsToggle');
    var body = document.getElementById('runStatsBody');
    if (cur) cur.textContent = 'No runs yet';
    if (toggle) {
      toggle.classList.add('is-empty');
      toggle.classList.remove('is-failed');
    }
    if (body) body.innerHTML = '<div class=\"runStats-empty\">Run an algorithm to compare its stats.</div>';
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue('pv_stats_invalidate', Date.now(), { priority: 'event' });
    }
  }

  function clearAllTimers() {
    if (board.animTimer) {
      clearTimeout(board.animTimer);
      board.animTimer = null;
    }
    if (board.animRaf) {
      cancelAnimationFrame(board.animRaf);
      board.animRaf = null;
    }
  }

  BoardClient.prototype.computeDimensions = function() {
    var statusEl = document.getElementById('statusBar');
    var boardTop = statusEl ? Math.ceil(statusEl.getBoundingClientRect().bottom) : 0;
    if (boardTop < 80) {
      var navbarHeight = $('#navbarDiv').outerHeight(true) || 83;
      var textHeight = ($('#mainText').outerHeight(true) || 45) + ($('#statusBar').outerHeight(true) || 60);
      boardTop = navbarHeight + textHeight;
    }
    var winH = window.innerHeight || $(window).height();
    var winW = window.innerWidth || $(window).width();
    var availH = Math.max(250, winH - boardTop - 2);
    var availW = Math.max(450, winW - 10);
    var h = Math.max(10, Math.floor(availH / 25));
    var w = Math.max(18, Math.floor(availW / 25));
    this.height = h;
    this.width = w;
    document.documentElement.style.setProperty('--pv-cell-h', (availH / h).toFixed(2) + 'px');
    document.documentElement.style.setProperty('--pv-cell-w', (availW / w).toFixed(2) + 'px');
  };

  BoardClient.prototype.syncGridToWindow = function() {
    var oldH = this.height;
    var oldW = this.width;
    this.computeDimensions();
    if (this.height !== oldH || this.width !== oldW) {
      clearAllTimers();
      this.createGrid();
    }
  };

  BoardClient.prototype.createGrid = function() {
    this.computeDimensions();
    this.nodes = {};
    this.nodeEls = {};
    this.algoDone = false;

    var startRow = Math.floor(this.height / 2);
    var startCol = Math.floor(this.width / 4);
    var targetCol = Math.floor(3 * this.width / 4);
    var tableHTML = '';

    for (var r = 0; r < this.height; r++) {
      var rowHTML = '<tr id=\"row ' + r + '\">';
      for (var c = 0; c < this.width; c++) {
        var id = r + '-' + c;
        var cls = 'unvisited';
        if (r === startRow && c === startCol) {
          cls = 'start';
          this.start = id;
        } else if (r === startRow && c === targetCol) {
          cls = 'target';
          this.target = id;
        }
        this.nodes[id] = { id: id, status: cls };
        rowHTML += '<td id=\"' + id + '\" class=\"' + cls + '\"></td>';
      }
      tableHTML += rowHTML + '</tr>';
    }

    var el = document.getElementById('board');
    if (el) el.innerHTML = tableHTML;
    this.attachGridListeners();
  };

  BoardClient.prototype.attachGridListeners = function() {
    var self = this;
    var table = document.getElementById('board');
    if (!table) return;

    var tds = table.getElementsByTagName('td');
    for (var i = 0; i < tds.length; i++) {
      self.nodeEls[tds[i].id] = tds[i];
    }

    table.onmousedown = function(e) {
      var td = e.target;
      if (!td || td.tagName !== 'TD') return;
      var node = self.nodes[td.id];
      if (!node) return;
      e.preventDefault();
      if (!self.buttonsOn) return;
      self.mouseDown = true;
      if (node.status === 'start' || node.status === 'target') {
        self.dragSpecial = {
          kind: node.status,
          currentId: td.id,
          underStatus: 'unvisited'
        };
      } else {
        self.dragSpecial = null;
        self.changeNormalNode(node);
      }
    };

    table.onmouseup = function() {
      if (!self.buttonsOn) return;
      self.mouseDown = false;
      self.dragSpecial = null;
    };

    table.onmouseover = function(e) {
      if (!self.buttonsOn || !self.mouseDown) return;
      var td = e.target;
      if (!td || td.tagName !== 'TD') return;
      var node = self.nodes[td.id];
      if (!node) return;
      if (self.dragSpecial) {
        self.moveSpecialNode(node);
      } else {
        self.changeNormalNode(node);
      }
    };
  };

  BoardClient.prototype.moveSpecialNode = function(targetNode) {
    if (!this.dragSpecial) return;
    if (targetNode.id === this.dragSpecial.currentId) return;
    if (targetNode.status === 'start' || targetNode.status === 'target') return;

    invalidateStats();

    var prevId = this.dragSpecial.currentId;
    var prevNode = this.nodes[prevId];
    if (prevNode) {
      var restoredStatus = this.dragSpecial.underStatus || 'unvisited';
      prevNode.status = restoredStatus;
      setNodeClass(prevId, restoredStatus);
    }

    this.dragSpecial.underStatus = targetNode.status;
    this.dragSpecial.currentId = targetNode.id;

    var kind = this.dragSpecial.kind;
    targetNode.status = kind;
    setNodeClass(targetNode.id, kind);

    if (kind === 'start') this.start = targetNode.id;
    else if (kind === 'target') this.target = targetNode.id;

    if (this.algoDone) {
      this.requestRedo();
    }
  };

  BoardClient.prototype.changeNormalNode = function(currentNode) {
    invalidateStats();
    var el = this.nodeEls[currentNode.id] || document.getElementById(currentNode.id);
    var relevant = ['start', 'target'];
    if (!this.keyDown) {
      if (relevant.indexOf(currentNode.status) === -1) {
        el.className = currentNode.status !== 'wall' ? 'wall' : 'unvisited';
        currentNode.status = el.className !== 'wall' ? 'unvisited' : 'wall';
      }
    }
  };

  BoardClient.prototype.clearPath = function(clickedButton) {
    clearAllTimers();
    if (clickedButton) {
      if (this.start && this.nodes[this.start]) {
        this.nodes[this.start].status = 'start';
        setNodeClass(this.start, 'start');
      }
      if (this.target && this.nodes[this.target]) {
        this.nodes[this.target].status = 'target';
        setNodeClass(this.target, 'target');
      }
    }
    if (clickedButton) this.algoDone = false;
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var node = self.nodes[id];
      var keep = ['wall', 'start', 'target'];
      if (keep.indexOf(node.status) === -1) {
        node.status = 'unvisited';
        setNodeClass(id, 'unvisited');
      }
    });
  };

  BoardClient.prototype.clearWalls = function() {
    invalidateStats();
    this.clearPath(true);
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var node = self.nodes[id];
      if (node.status === 'wall') {
        node.status = 'unvisited';
        setNodeClass(id, 'unvisited');
      }
    });
  };

  BoardClient.prototype.clearBoard = function() {
    invalidateStats();
    clearAllTimers();
    var oldH = this.height;
    var oldW = this.width;
    this.computeDimensions();
    if (this.height !== oldH || this.width !== oldW) {
      this.createGrid();
      return;
    }
    var startRow = Math.floor(this.height / 2);
    var startId = startRow + '-' + Math.floor(this.width / 4);
    var targetId = startRow + '-' + Math.floor(3 * this.width / 4);
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var node = self.nodes[id];
      if (id === startId) {
        node.status = 'start';
        setNodeClass(id, 'start');
      } else if (id === targetId) {
        node.status = 'target';
        setNodeClass(id, 'target');
      } else {
        node.status = 'unvisited';
        setNodeClass(id, 'unvisited');
      }
    });
    this.start = startId;
    this.target = targetId;
    this.algoDone = false;
    this.mouseDown = false;
    this.dragSpecial = null;
  };

  BoardClient.prototype.setButtonsEnabled = function(enabled) {
    this.buttonsOn = enabled;
    var ids = [
      'adjustFast', 'adjustAverage', 'adjustSlow',
      'startButtonClearPath', 'startButtonClearWalls', 'startButtonClearBoard',
      'startButtonCreateMazeOne', 'startButtonCreateMazeTwo',
      'startButtonCreateMazeThree', 'startButtonCreateMazeFour',
      'startStairDemonstration', 'startButtonDFS', 'startButtonBFS', 'startButtonDijkstra',
      'startButtonAStar', 'startButtonGreedy', 'startButtonAStar2', 'startButtonAStar3',
      'startButtonBidirectional'
    ];
    ids.forEach(function(id) {
      var el = document.getElementById(id);
      if (!el) return;
      el.className = enabled ? 'navbar-inverse navbar-nav' : 'navbar-inverse navbar-nav disabledA';
    });
    var btn = document.getElementById('actualStartButton');
    if (btn) {
      btn.style.backgroundColor = enabled ? '' : 'rgb(185, 15, 15)';
    }
  };

  BoardClient.prototype.snapshotPayload = function(extra) {
    var walls = [];
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var n = self.nodes[id];
      if (n.status === 'wall') walls.push(id);
    });
    var payload = {
      algorithm: this.currentAlgorithm,
      heuristic: this.currentHeuristic || 'manhattanDistance',
      rows: this.height,
      cols: this.width,
      start: this.start,
      target: this.target,
      walls_str: walls.join(','),
      nonce: Date.now() + Math.random()
    };
    if (extra) {
      Object.keys(extra).forEach(function(k) { payload[k] = extra[k]; });
    }
    return payload;
  };

  BoardClient.prototype.requestRedo = function() {
    if (!this.currentAlgorithm) return;
    if (this.redoPending) {
      this.redoQueued = true;
      return;
    }
    if (this.redoRaf) return;
    var self = this;
    this.redoRaf = requestAnimationFrame(function() {
      self.redoRaf = null;
      self.redoPending = true;
      self.redoQueued = false;
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('pv_solve_req', self.snapshotPayload({ instant: true }), { priority: 'event' });
      }
    });
  };

  BoardClient.prototype.updateAlgorithmUI = function(algo, heuristic, btnText, descHtml, metaTitle) {
    this.currentAlgorithm = algo;
    this.currentHeuristic = heuristic || null;
    $('#startButtonStart').html('<button id=\"actualStartButton\" class=\"btn btn-default navbar-btn\" type=\"button\">' + btnText + '</button>');
    $('#algorithmDescriptor').html(descHtml).attr('title', metaTitle || '');

    if (algo === 'bfs' || algo === 'dfs') {
      $('#mainGrid').addClass('pv-unweighted');
    } else {
      $('#mainGrid').removeClass('pv-unweighted');
    }

    if (algo === 'bidirectional') {
      this.clearPath(true);
    }
  };

  function asArr(x) {
    if (x === null || x === undefined) return [];
    return Array.isArray(x) ? x : [x];
  }

  function dirClass(dir, searchType, instant) {
    if (searchType === 'unweighted') return 'shortest-path-unweighted';
    var prefix = instant ? 'instantshortest-path-' : 'shortest-path-';
    if (dir === 'up' || dir === 'down' || dir === 'right' || dir === 'left') {
      return prefix + dir;
    }
    return instant ? 'instantshortest-path' : 'shortest-path';
  }

  function animateResult(res) {
    clearAllTimers();
    var speedMs = board.speed === 'fast' ? 0 : (board.speed === 'average' ? 100 : 500);
    var relevant = ['start', 'target', 'visitedStartNodeBlue', 'visitedStartNodePurple', 'visitedTargetNodeBlue', 'visitedTargetNodePurple'];
    var searchType = res.search_type || 'weighted';
    var isBidir = !!res.bidirectional;
    var vis = asArr(res.visited);
    var path = asArr(res.path_ids);
    var dirs = asArr(res.path_dirs);

    function runShortestPath(pathItems, targetDir, doneCb) {
      var list = pathItems || [];
      if (list.length === 0) {
        if (board.start) setNodeClass(board.start, 'startTransparent');
        if (board.target) setNodeClass(board.target, dirClass(targetDir, searchType, false));
        doneCb();
        return;
      }
      var isFast = board.speed === 'fast';
      var stepDelay = isFast ? 16 : 40;
      var pathBatch = isFast ? Math.max(1, Math.ceil(list.length / 45)) : 1;
      var idx = 0;
      function stepPath() {
        if (idx === 0) setNodeClass(board.start, 'startTransparent');
        if (idx > 0 && idx <= list.length) {
          var prevItem = list[idx - 1];
          if (prevItem.id !== board.start && prevItem.id !== board.target) {
            setNodeClass(prevItem.id, 'shortest-path');
          }
        }
        if (idx < list.length) {
          var endIdx = Math.min(idx + pathBatch, list.length);
          for (var p = idx; p < endIdx; p++) {
            var cur = list[p];
            if (cur.id !== board.start && cur.id !== board.target) {
              var cls = (p === endIdx - 1) ? dirClass(cur.dir, searchType, false) : 'shortest-path';
              setNodeClass(cur.id, cls);
            }
          }
          idx = endIdx;
          if (isFast) {
            board.animRaf = requestAnimationFrame(stepPath);
          } else {
            board.animTimer = setTimeout(stepPath, stepDelay);
          }
        } else {
          setNodeClass(board.target, dirClass(targetDir, searchType, false));
          doneCb();
        }
      }
      if (isFast) {
        board.animRaf = requestAnimationFrame(stepPath);
      } else {
        board.animTimer = setTimeout(stepPath, stepDelay);
      }
    }

    function paintVisitedSlice(v, startIdx, endIdx) {
      for (var j = startIdx; j < endIdx; j++) {
        if (j === 0) {
          var sEl = board.nodeEls[board.start] || document.getElementById(board.start);
          if (!sEl || sEl.className !== 'visitedStartNodePurple') {
            setNodeClass(board.start, 'visitedStartNodeBlue');
          }
          if (isBidir) setNodeClass(board.target, 'visitedTargetNodeBlue');
        }
        var prevIdx = j - 1;
        if (prevIdx >= 0) {
          var prevId = v[prevIdx];
          var prevEl = board.nodeEls[prevId] || document.getElementById(prevId);
          if (prevEl && relevant.indexOf(prevEl.className) === -1) {
            prevEl.className = 'visited';
          }
        }
        var curId = v[j];
        var curEl = board.nodeEls[curId] || document.getElementById(curId);
        var isLast = (j === endIdx - 1) && !(isBidir && j === v.length - 1);
        if (curEl && relevant.indexOf(curEl.className) === -1) {
          curEl.className = isLast ? 'current' : 'visited';
        }
      }
    }

    function runVisited(visList, onComplete) {
      var v = visList || [];
      if (v.length === 0) {
        onComplete();
        return;
      }
      var i = 0;
      var isFast = board.speed === 'fast';
      var batch = isFast ? Math.max(4, Math.ceil(v.length / 70)) : 1;
      function step() {
        if (i >= v.length) {
          var tailId = v[v.length - 1];
          var tailEl = board.nodeEls[tailId] || document.getElementById(tailId);
          if (tailEl && relevant.indexOf(tailEl.className) === -1 && tailEl.className === 'current') {
            tailEl.className = 'visited';
          }
          onComplete();
          return;
        }
        var nextI = Math.min(i + batch, v.length);
        paintVisitedSlice(v, i, nextI);
        i = nextI;
        if (isFast) {
          board.animRaf = requestAnimationFrame(step);
        } else {
          board.animTimer = setTimeout(step, speedMs);
        }
      }
      if (isFast) {
        board.animRaf = requestAnimationFrame(step);
      } else {
        board.animTimer = setTimeout(step, speedMs);
      }
    }

    runVisited(vis, function() {
      if (!res.success) {
        setNodeClass(board.start, 'startTransparent');
        board.setButtonsEnabled(true);
        return;
      }
      var tEl = board.nodeEls[board.target] || document.getElementById(board.target);
      if (!tEl || tEl.className !== 'visitedTargetNodeBlue') {
        setNodeClass(board.target, 'visitedTargetNodeBlue');
      }
      var items = [];
      for (var k = 0; k < path.length; k++) {
        items.push({ id: path[k], dir: dirs[k] || '' });
      }
      runShortestPath(items, res.target_dir || '', function() {
        board.setButtonsEnabled(true);
      });
    });
  }

  function renderInstantResult(res) {
    clearAllTimers();
    board.clearPath(false);
    var searchType = res.search_type || 'weighted';
    var vis = asArr(res.visited);
    var path = asArr(res.path_ids);
    var skipSet = {};
    skipSet[board.start] = true;
    skipSet[board.target] = true;

    for (var i = 0; i < vis.length; i++) {
      var id = vis[i];
      if (skipSet[id]) continue;
      setNodeClass(id, 'instantvisited');
    }
    if (res.success) {
      for (var j = 0; j < path.length; j++) {
        var pid = path[j];
        if (skipSet[pid]) continue;
        setNodeClass(pid, 'instantshortest-path');
      }
      setNodeClass(board.target, dirClass(res.target_dir || '', searchType, true));
    }
    setNodeClass(board.start, 'instantStartTransparent');
  }

  function renderMazeResult(res) {
    clearAllTimers();
    var cells = asArr(res.cells);

    function place(id) {
      if (!board.nodes[id]) return;
      board.nodes[id].status = 'wall';
      setNodeClass(id, 'wall');
    }

    if (!res.animate || cells.length === 0) {
      for (var i = 0; i < cells.length; i++) place(cells[i]);
      return;
    }

    board.setButtonsEnabled(false);
    var isFast = board.speed === 'fast';
    var delay = isFast ? 5 : (board.speed === 'average' ? 25 : 75);
    var batch = isFast ? Math.max(3, Math.ceil(cells.length / 55)) : 1;
    var idx = 0;
    function stepMaze() {
      if (idx >= cells.length) {
        board.setButtonsEnabled(true);
        return;
      }
      var nextIdx = Math.min(idx + batch, cells.length);
      for (var k = idx; k < nextIdx; k++) {
        place(cells[k]);
      }
      idx = nextIdx;
      if (isFast) {
        board.animRaf = requestAnimationFrame(stepMaze);
      } else {
        board.animTimer = setTimeout(stepMaze, delay);
      }
    }
    if (isFast) {
      board.animRaf = requestAnimationFrame(stepMaze);
    } else {
      board.animTimer = setTimeout(stepMaze, delay);
    }
  }

  function updateRunStatsDOM(data) {
    var cur = document.getElementById('runStatsCurrent');
    var toggle = document.getElementById('runStatsToggle');
    var body = document.getElementById('runStatsBody');
    if (!cur || !toggle || !body) return;

    if (!data || !data.has_current) {
      board.statsActive = false;
      cur.textContent = 'No runs yet';
      toggle.classList.add('is-empty');
      toggle.classList.remove('is-failed');
      body.innerHTML = '<div class=\"runStats-empty\">Run an algorithm to compare its stats.</div>';
      return;
    }

    board.statsActive = true;
    toggle.classList.remove('is-empty');
    toggle.classList.toggle('is-failed', !data.current_success);
    cur.innerHTML = data.summary_html;
    body.innerHTML = data.table_html;
  }

  function setRunStatsMenuOpen(open) {
    var menu = document.getElementById('runStatsMenu');
    var toggle = document.getElementById('runStatsToggle');
    if (menu) menu.hidden = !open;
    if (toggle) {
      toggle.setAttribute('aria-expanded', open ? 'true' : 'false');
      toggle.title = open ? 'Hide run comparison' : 'Show run comparison';
    }
  }

  $(document).ready(function() {
    board.createGrid();

    // Re-fit the grid once layout settles (fonts/CSS/Shiny) and on resize,
    // so the board always fills the space below the status bar.
    var resizeTimer = null;
    $(window).on('resize', function() {
      if (resizeTimer) clearTimeout(resizeTimer);
      resizeTimer = setTimeout(function() { board.syncGridToWindow(); }, 150);
    });
    $(window).on('load', function() { board.syncGridToWindow(); });
    setTimeout(function() { board.syncGridToWindow(); }, 250);

    window.onkeydown = function(e) {
      board.keyDown = e.keyCode;
      if (e.key === 'Escape') setRunStatsMenuOpen(false);
    };
    window.onkeyup = function() {
      board.keyDown = false;
    };
    window.onmouseup = function() {
      board.mouseDown = false;
      board.dragSpecial = null;
    };

    $('#refreshButton').on('click', function(e) {
      e.preventDefault();
      window.location.reload();
    });

    // Algorithms (single binding on <li> to prevent double firing)
    $('#startButtonDijkstra').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'dijkstra', null, \"Visualize Dijkstra's!\",
        \"Dijkstra's Algorithm is <i><b>uninformed</b></i>, <i><b>weighted</b></i>, and <i><b>guarantees</b></i> the shortest path for non-negative weights!\",
        'Complete (finite grid) | Optimal (non-negative turn costs) | 4-way orthogonal | Time: O((4V)^2) frontier scan | Space: O(4V)'
      );
    });
    $('#startButtonAStar2').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'astar', 'poweredManhattanDistance', 'Visualize A*!',
        'A* Search is <i><b>informed</b></i>, <i><b>weighted</b></i>, and <i><b>guarantees</b></i> the shortest path under admissible Manhattan heuristic!',
        'Complete (finite grid) | Optimal (admissible Manhattan h, non-negative turn costs) | 4-way orthogonal | Time: O((4V)^2) worst-case | Space: O(4V)'
      );
    });
    $('#startButtonGreedy').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'greedy', null, 'Visualize Greedy!',
        'Greedy Best-first Search is <i><b>informed</b></i>, <i><b>weighted</b></i>, and <i><b>does not guarantee</b></i> the shortest path!',
        'Complete (finite grid with closed set) | Not optimal | 4-way orthogonal | Time: O(V^2) worst-case | Space: O(V)'
      );
    });
    $('#startButtonAStar').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'CLA', 'manhattanDistance', 'Visualize Swarm!',
        'Swarm Algorithm is <i><b>informed</b></i>, <i><b>weighted</b></i>, and <i><b>does not guarantee</b></i> the shortest path!',
        'Complete (finite grid with closed set) | Not optimal (inadmissible heuristic multiplier) | 4-way orthogonal | Time: O(V^2) worst-case | Space: O(V)'
      );
    });
    $('#startButtonAStar3').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'CLA', 'extraPoweredManhattanDistance', 'Visualize Convergent Swarm!',
        'Convergent Swarm Algorithm is <i><b>informed</b></i>, <i><b>weighted</b></i>, and <i><b>does not guarantee</b></i> the shortest path!',
        'Complete (finite grid with closed set) | Not optimal (h^7 bias) | 4-way orthogonal | Time: O(V^2) worst-case | Space: O(V)'
      );
    });
    $('#startButtonBidirectional').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'bidirectional', 'manhattanDistance', 'Visualize Bidirectional Swarm!',
        'Bidirectional Swarm Algorithm is <i><b>informed</b></i>, <i><b>weighted</b></i>, and <i><b>does not guarantee</b></i> the shortest path!',
        'Complete (finite connected grid) | Not optimal (dual Swarm frontiers) | 4-way orthogonal | Time: O(V^2) worst-case | Space: O(V)'
      );
    });
    $('#startButtonBFS').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'bfs', null, 'Visualize BFS!',
        'Breadth-first Search is <i><b>uninformed</b></i>, <i><b>unweighted</b></i>, and <i><b>guarantees</b></i> the shortest path by step count!',
        'Complete (finite grid) | Optimal for unweighted step count | 4-way orthogonal | Time: O(V + E) | Space: O(V)'
      );
    });
    $('#startButtonDFS').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI(
        'dfs', null, 'Visualize DFS!',
        'Depth-first Search is <i><b>uninformed</b></i>, <i><b>unweighted</b></i>, and <i><b>does not guarantee</b></i> the shortest path!',
        'Complete (finite grid) | Not optimal | 4-way orthogonal | Time: O(V + E) | Space: O(V)'
      );
    });

    // Mazes & Patterns (single binding on <li>)
    function triggerMaze(mazeType) {
      if (!board.buttonsOn) return;
      board.clearWalls();
      board.clearPath(true);
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('pv_maze_req', {
          maze_type: mazeType,
          rows: board.height,
          cols: board.width,
          start: board.start,
          target: board.target,
          nonce: Date.now() + Math.random()
        }, { priority: 'event' });
      }
    }
    $('#startButtonCreateMazeTwo').on('click', function(e) { e.preventDefault(); triggerMaze('recursive_division'); });
    $('#startButtonCreateMazeThree').on('click', function(e) { e.preventDefault(); triggerMaze('recursive_division_vertical'); });
    $('#startButtonCreateMazeFour').on('click', function(e) { e.preventDefault(); triggerMaze('recursive_division_horizontal'); });
    $('#startButtonCreateMazeOne').on('click', function(e) { e.preventDefault(); triggerMaze('random_wall'); });
    $('#startStairDemonstration').on('click', function(e) { e.preventDefault(); triggerMaze('stair'); });

    // Visualize Button
    $('#startButtonStart').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      if (!board.currentAlgorithm) {
        $('#startButtonStart').html('<button id=\"actualStartButton\" class=\"btn btn-default navbar-btn\" type=\"button\">Pick an Algorithm!</button>');
        return;
      }
      board.clearPath(true);
      board.setButtonsEnabled(false);
      board.algoDone = true;
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('pv_solve_req', board.snapshotPayload({ instant: false }), { priority: 'event' });
      }
    });

    // Clear Controls
    $('#startButtonClearBoard').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.clearBoard();
    });
    $('#startButtonClearWalls').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.clearWalls();
    });
    $('#startButtonClearPath').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.clearPath(true);
    });

    // Speed
    $('#adjustFast').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.speed = 'fast';
      $('#adjustSpeed').html('Speed: Fast<span class=\"caret\"></span>');
    });
    $('#adjustAverage').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.speed = 'average';
      $('#adjustSpeed').html('Speed: Average<span class=\"caret\"></span>');
    });
    $('#adjustSlow').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.speed = 'slow';
      $('#adjustSpeed').html('Speed: Slow<span class=\"caret\"></span>');
    });

    // Run Stats Dropdown Controls
    $('#runStatsToggle').on('click', function() {
      var menu = document.getElementById('runStatsMenu');
      setRunStatsMenuOpen(menu ? menu.hidden : false);
    });
    $('#runStatsReset').on('click', function() {
      setRunStatsMenuOpen(false);
      board.statsActive = false;
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('pv_stats_reset', Date.now(), { priority: 'event' });
      }
    });
    document.addEventListener('click', function(ev) {
      var menu = document.getElementById('runStatsMenu');
      var root = document.getElementById('runStats');
      if (menu && !menu.hidden && root && !root.contains(ev.target)) {
        setRunStatsMenuOpen(false);
      }
    });

    // Shiny Custom Message Handlers from R Server
    if (window.Shiny) {
      Shiny.addCustomMessageHandler('pv_solve_res', function(res) {
        board.redoPending = false;
        if (res.instant) {
          renderInstantResult(res);
          if (board.redoQueued) {
            board.requestRedo();
          }
        } else {
          animateResult(res);
        }
      });
      Shiny.addCustomMessageHandler('pv_maze_res', function(res) {
        renderMazeResult(res);
      });
      Shiny.addCustomMessageHandler('pv_stats', function(data) {
        updateRunStatsDOM(data);
      });
    }
  });
})();
")
}
