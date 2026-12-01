# ==============================================================================
# Pathfinding Visualizer (Pure R Shiny): Optimized Client Bridge & Animator
# Zero drag flood, single-bind dropdown handlers, fast-drag special nodes,
# compact string payloads, and 60fps rAF wave batching on Fast speed.
# ==============================================================================

pv_build_client_script <- function() {
  paste0("
(function() {
  function BoardClient() {
    this.height = 0;
    this.width = 0;
    this.start = null;
    this.target = null;
    this.object = null;
    this.nodes = {};
    this.mouseDown = false;
    this.dragSpecial = null;
    this.keyDown = false;
    this.algoDone = false;
    this.currentAlgorithm = null;
    this.currentHeuristic = null;
    this.numberOfObjects = 0;
    this.isObject = false;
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
    var el = document.getElementById(id);
    if (el) el.className = cls;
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
    var navbarHeight = $('#navbarDiv').height() || 83;
    var textHeight = ($('#mainText').height() || 45) + ($('#statusBar').height() || 60);
    var h = Math.floor(($(window).height() - navbarHeight - textHeight) / 28);
    var w = Math.floor($(window).width() / 25);
    this.height = Math.max(h, 10);
    this.width = Math.max(w, 18);
  };

  BoardClient.prototype.createGrid = function() {
    this.computeDimensions();
    this.nodes = {};
    this.object = null;
    this.numberOfObjects = 0;
    this.isObject = false;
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
        this.nodes[id] = { id: id, status: cls, weight: 0 };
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
    Object.keys(this.nodes).forEach(function(id) {
      var el = document.getElementById(id);
      var node = self.nodes[id];
      if (!el) return;

      el.onmousedown = function(e) {
        e.preventDefault();
        if (!self.buttonsOn) return;
        self.mouseDown = true;
        if (node.status === 'start' || node.status === 'target' || node.status === 'object') {
          self.dragSpecial = {
            kind: node.status,
            currentId: id,
            underStatus: 'unvisited',
            underWeight: 0
          };
        } else {
          self.dragSpecial = null;
          self.changeNormalNode(node);
        }
      };

      el.onmouseup = function() {
        if (!self.buttonsOn) return;
        self.mouseDown = false;
        self.dragSpecial = null;
      };

      el.onmouseenter = function() {
        if (!self.buttonsOn || !self.mouseDown) return;
        if (self.dragSpecial) {
          self.moveSpecialNode(node);
        } else {
          self.changeNormalNode(node);
        }
      };
    });
  };

  BoardClient.prototype.moveSpecialNode = function(targetNode) {
    if (!this.dragSpecial) return;
    if (targetNode.id === this.dragSpecial.currentId) return;
    if (targetNode.status === 'start' || targetNode.status === 'target' || targetNode.status === 'object') return;

    invalidateStats();

    var prevId = this.dragSpecial.currentId;
    var prevNode = this.nodes[prevId];
    if (prevNode) {
      var restoredStatus = this.dragSpecial.underStatus || 'unvisited';
      var restoredWeight = this.dragSpecial.underWeight === 15 ? 15 : 0;
      prevNode.status = restoredStatus;
      prevNode.weight = restoredWeight;
      setNodeClass(prevId, restoredWeight === 15 ? 'unvisited weight' : restoredStatus);
    }

    this.dragSpecial.underStatus = targetNode.status;
    this.dragSpecial.underWeight = targetNode.weight;
    this.dragSpecial.currentId = targetNode.id;

    var kind = this.dragSpecial.kind;
    targetNode.status = kind;
    targetNode.weight = 0;
    setNodeClass(targetNode.id, kind);

    if (kind === 'start') this.start = targetNode.id;
    else if (kind === 'target') this.target = targetNode.id;
    else if (kind === 'object') this.object = targetNode.id;

    if (this.algoDone) {
      this.requestRedo();
    }
  };

  BoardClient.prototype.changeNormalNode = function(currentNode) {
    invalidateStats();
    var el = document.getElementById(currentNode.id);
    var relevant = ['start', 'target', 'object'];
    var unweighted = ['dfs', 'bfs'];
    if (!this.keyDown) {
      if (relevant.indexOf(currentNode.status) === -1) {
        el.className = currentNode.status !== 'wall' ? 'wall' : 'unvisited';
        currentNode.status = el.className !== 'wall' ? 'unvisited' : 'wall';
        currentNode.weight = 0;
      }
    } else if (this.keyDown === 87 && unweighted.indexOf(this.currentAlgorithm) === -1) {
      if (relevant.indexOf(currentNode.status) === -1) {
        el.className = currentNode.weight !== 15 ? 'unvisited weight' : 'unvisited';
        currentNode.weight = el.className !== 'unvisited weight' ? 0 : 15;
        currentNode.status = 'unvisited';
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
      if (this.numberOfObjects && this.object && this.nodes[this.object]) {
        this.nodes[this.object].status = 'object';
        setNodeClass(this.object, 'object');
      }
    }
    if (clickedButton) this.algoDone = false;
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var node = self.nodes[id];
      var el = document.getElementById(id);
      var keep = ['wall', 'start', 'target', 'object'];
      if ((keep.indexOf(node.status) === -1 || (el && el.className === 'visitedobject')) && node.weight !== 15) {
        node.status = 'unvisited';
        if (el) el.className = 'unvisited';
      } else if (node.weight === 15) {
        node.status = 'unvisited';
        if (el) el.className = 'unvisited weight';
      }
    });
  };

  BoardClient.prototype.clearWalls = function() {
    invalidateStats();
    this.clearPath(true);
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var node = self.nodes[id];
      if (node.status === 'wall' || node.weight === 15) {
        node.status = 'unvisited';
        node.weight = 0;
        setNodeClass(id, 'unvisited');
      }
    });
  };

  BoardClient.prototype.clearWeights = function() {
    var changed = false;
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var node = self.nodes[id];
      if (node.weight === 15) {
        node.status = 'unvisited';
        node.weight = 0;
        setNodeClass(id, 'unvisited');
        changed = true;
      }
    });
    if (changed) invalidateStats();
  };

  BoardClient.prototype.clearBoard = function() {
    invalidateStats();
    clearAllTimers();
    $('#startButtonAddObject').html('<a href=\"#\">Add Bomb</a>');
    this.computeDimensions();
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
      node.weight = 0;
    });
    this.start = startId;
    this.target = targetId;
    this.object = null;
    this.numberOfObjects = 0;
    this.isObject = false;
    this.algoDone = false;
    this.mouseDown = false;
    this.dragSpecial = null;
  };

  BoardClient.prototype.setButtonsEnabled = function(enabled) {
    this.buttonsOn = enabled;
    var ids = [
      'adjustFast', 'adjustAverage', 'adjustSlow',
      'startButtonClearPath', 'startButtonClearWalls', 'startButtonClearBoard',
      'startButtonAddObject', 'startButtonCreateMazeOne', 'startButtonCreateMazeTwo',
      'startButtonCreateMazeThree', 'startButtonCreateMazeFour', 'startButtonCreateMazeWeights',
      'startStairDemonstration', 'startButtonDFS', 'startButtonBFS', 'startButtonDijkstra',
      'startButtonAStar', 'startButtonGreedy', 'startButtonAStar2', 'startButtonAStar3',
      'startButtonBidirectional'
    ];
    ids.forEach(function(id) {
      var el = document.getElementById(id);
      if (!el) return;
      if (enabled) {
        if (id === 'startButtonAddObject' && board.currentAlgorithm === 'bidirectional') {
          el.className = 'navbar-inverse navbar-nav disabledA';
        } else {
          el.className = 'navbar-inverse navbar-nav';
        }
      } else {
        el.className = 'navbar-inverse navbar-nav disabledA';
      }
    });
    var btn = document.getElementById('actualStartButton');
    if (btn) {
      btn.style.backgroundColor = enabled ? '' : 'rgb(185, 15, 15)';
    }
  };

  BoardClient.prototype.snapshotPayload = function(extra) {
    var walls = [];
    var weights = [];
    var self = this;
    Object.keys(this.nodes).forEach(function(id) {
      var n = self.nodes[id];
      if (n.status === 'wall') walls.push(id);
      else if (n.weight === 15) weights.push(id);
    });
    var payload = {
      algorithm: this.currentAlgorithm,
      heuristic: this.currentHeuristic || 'manhattanDistance',
      rows: this.height,
      cols: this.width,
      start: this.start,
      target: this.target,
      object: this.numberOfObjects ? this.object : '',
      walls_str: walls.join(','),
      weights_str: weights.join(','),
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

  BoardClient.prototype.updateAlgorithmUI = function(algo, heuristic, btnText, descHtml) {
    this.currentAlgorithm = algo;
    this.currentHeuristic = heuristic || null;
    $('#startButtonStart').html('<button id=\"actualStartButton\" class=\"btn btn-default navbar-btn\" type=\"button\">' + btnText + '</button>');
    $('#algorithmDescriptor').html(descHtml);

    var isUnweighted = (algo === 'bfs' || algo === 'dfs');
    if (isUnweighted) {
      this.clearWeights();
      $('#weightLegend').addClass('strikethrough');
      $('#mainGrid').addClass('pv-unweighted');
    } else {
      $('#weightLegend').removeClass('strikethrough');
      $('#mainGrid').removeClass('pv-unweighted');
    }

    if (algo === 'bidirectional') {
      if (this.numberOfObjects && this.object) {
        $('#startButtonAddObject').html('<a href=\"#\">Add Bomb</a>');
        setNodeClass(this.object, 'unvisited');
        if (this.nodes[this.object]) this.nodes[this.object].status = 'unvisited';
        this.object = null;
        this.numberOfObjects = 0;
        this.isObject = false;
      }
      $('#bombLegend').addClass('strikethrough');
      $('#startButtonAddObject').addClass('disabledA');
      this.clearPath(true);
    } else {
      $('#bombLegend').removeClass('strikethrough');
      if (this.buttonsOn) $('#startButtonAddObject').removeClass('disabledA');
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
    var isFast = (board.speed === 'fast');
    var speedMs = board.speed === 'average' ? 100 : 500;
    var relevant = ['start', 'target', 'object', 'visitedStartNodeBlue', 'visitedStartNodePurple', 'visitedObjectNode', 'visitedTargetNodePurple', 'visitedTargetNodeBlue'];
    var hasObj = !!res.has_object;
    var searchType = res.search_type || 'weighted';
    var isBidir = !!res.bidirectional;
    var p1Vis = res.phase1 ? asArr(res.phase1.visited) : [];
    var p1Path = res.phase1 ? asArr(res.phase1.path_ids) : [];
    var p1Dirs = res.phase1 ? asArr(res.phase1.path_dirs) : [];
    var p2Vis = res.phase2 ? asArr(res.phase2.visited) : [];
    var p2Path = res.phase2 ? asArr(res.phase2.path_ids) : [];
    var p2Dirs = res.phase2 ? asArr(res.phase2.path_dirs) : [];

    function runShortestPath(pathItems, targetDir, doneCb) {
      var list = pathItems || [];
      if (list.length === 0) {
        if (board.start) setNodeClass(board.start, 'startTransparent');
        if (board.target) setNodeClass(board.target, dirClass(targetDir, searchType, false));
        doneCb();
        return;
      }
      var batch = isFast ? Math.max(1, Math.ceil(list.length / 18)) : 1;
      var stepDelay = isFast ? 16 : 40;
      var idx = 0;
      function stepPath() {
        if (idx === 0) setNodeClass(board.start, 'startTransparent');
        var end = Math.min(idx + batch, list.length);
        for (var p = Math.max(0, idx - batch); p < idx; p++) {
          var prevItem = list[p];
          if (prevItem.id === 'OBJECT_NODE') {
            setNodeClass(board.object, 'objectTransparent');
          } else if (prevItem.id !== board.start && prevItem.id !== board.target) {
            var prevW = board.nodes[prevItem.id] && board.nodes[prevItem.id].weight === 15;
            setNodeClass(prevItem.id, prevW ? 'shortest-path weight' : 'shortest-path');
          }
        }
        if (idx < list.length) {
          for (var c = idx; c < end; c++) {
            var cur = list[c];
            if (cur.id === 'OBJECT_NODE') {
              setNodeClass(board.object, 'objectTransparent');
            } else if (cur.id !== board.start && cur.id !== board.target) {
              var isLead = (c === end - 1);
              if (isLead) {
                setNodeClass(cur.id, dirClass(cur.dir, searchType, false));
              } else {
                var cw = board.nodes[cur.id] && board.nodes[cur.id].weight === 15;
                setNodeClass(cur.id, cw ? 'shortest-path weight' : 'shortest-path');
              }
            }
          }
          idx = end;
          board.animTimer = setTimeout(stepPath, stepDelay);
        } else {
          setNodeClass(board.target, dirClass(targetDir, searchType, false));
          doneCb();
        }
      }
      board.animTimer = setTimeout(stepPath, stepDelay);
    }

    function combineBombPath() {
      var items = [];
      for (var i = 0; i < p1Path.length; i++) {
        items.push({ id: p1Path[i], dir: p1Dirs[i] || '' });
      }
      if (hasObj) {
        items.push({ id: 'OBJECT_NODE', dir: res.phase1 ? res.phase1.target_dir : '' });
      }
      for (var j = 0; j < p2Path.length; j++) {
        items.push({ id: p2Path[j], dir: p2Dirs[j] || '' });
      }
      return items;
    }

    function paintVisitedSlice(v, startIdx, endIdx, isObjPhase) {
      for (var j = startIdx; j < endIdx; j++) {
        if (j === 0) {
          if (isObjPhase) {
            setNodeClass(board.start, 'visitedStartNodePurple');
          } else {
            var sEl = document.getElementById(board.start);
            if (!sEl || sEl.className !== 'visitedStartNodePurple') {
              setNodeClass(board.start, 'visitedStartNodeBlue');
            }
          }
          if (isBidir) setNodeClass(board.target, 'visitedTargetNodeBlue');
        }
        var prevIdx = j - 1;
        if (prevIdx >= 0) {
          var prevId = v[prevIdx];
          var prevEl = document.getElementById(prevId);
          if (prevEl && relevant.indexOf(prevEl.className) === -1) {
            var pw = board.nodes[prevId] && board.nodes[prevId].weight === 15;
            prevEl.className = isObjPhase ? (pw ? 'visitedobject weight' : 'visitedobject') : (pw ? 'visited weight' : 'visited');
          }
        }
        var curId = v[j];
        var curEl = document.getElementById(curId);
        var isLast = (j === endIdx - 1) && !(isBidir && j === v.length - 1);
        if (curEl && relevant.indexOf(curEl.className) === -1) {
          var cw = board.nodes[curId] && board.nodes[curId].weight === 15;
          curEl.className = isLast ? 'current' : (isObjPhase ? (cw ? 'visitedobject weight' : 'visitedobject') : (cw ? 'visited weight' : 'visited'));
        }
      }
    }

    function runVisited(visList, isObjPhase, onComplete) {
      var v = visList || [];
      if (v.length === 0) {
        onComplete();
        return;
      }
      var i = 0;
      if (isFast) {
        var batch = Math.max(8, Math.ceil(v.length / 30));
        function frameStep() {
          if (i >= v.length) {
            var tailId = v[v.length - 1];
            var tailEl = document.getElementById(tailId);
            if (tailEl && relevant.indexOf(tailEl.className) === -1 && tailEl.className === 'current') {
              var tw = board.nodes[tailId] && board.nodes[tailId].weight === 15;
              tailEl.className = isObjPhase ? (tw ? 'visitedobject weight' : 'visitedobject') : (tw ? 'visited weight' : 'visited');
            }
            onComplete();
            return;
          }
          var end = Math.min(i + batch, v.length);
          if (i > 0) {
            var prevLead = v[i - 1];
            var prevEl = document.getElementById(prevLead);
            if (prevEl && relevant.indexOf(prevEl.className) === -1) {
              var pw = board.nodes[prevLead] && board.nodes[prevLead].weight === 15;
              prevEl.className = isObjPhase ? (pw ? 'visitedobject weight' : 'visitedobject') : (pw ? 'visited weight' : 'visited');
            }
          }
          paintVisitedSlice(v, i, end, isObjPhase);
          i = end;
          board.animRaf = requestAnimationFrame(frameStep);
        }
        board.animRaf = requestAnimationFrame(frameStep);
      } else {
        function slowStep() {
          if (i >= v.length) {
            var tailId = v[v.length - 1];
            var tailEl = document.getElementById(tailId);
            if (tailEl && relevant.indexOf(tailEl.className) === -1 && tailEl.className === 'current') {
              var tw = board.nodes[tailId] && board.nodes[tailId].weight === 15;
              tailEl.className = isObjPhase ? (tw ? 'visitedobject weight' : 'visitedobject') : (tw ? 'visited weight' : 'visited');
            }
            onComplete();
            return;
          }
          paintVisitedSlice(v, i, i + 1, isObjPhase);
          i++;
          board.animTimer = setTimeout(slowStep, speedMs);
        }
        board.animTimer = setTimeout(slowStep, speedMs);
      }
    }

    if (hasObj) {
      runVisited(p1Vis, true, function() {
        if (!res.phase2) {
          setNodeClass(board.start, 'startTransparent');
          setNodeClass(board.object, 'objectTransparent');
          board.setButtonsEnabled(true);
          return;
        }
        setNodeClass(board.object, 'visitedObjectNode');
        runVisited(p2Vis, false, function() {
          if (!res.success) {
            setNodeClass(board.start, 'startTransparent');
            setNodeClass(board.object, 'visitedObjectNode');
            board.setButtonsEnabled(true);
            return;
          }
          setNodeClass(board.target, 'visitedTargetNodeBlue');
          runShortestPath(combineBombPath(), res.phase2.target_dir, function() {
            board.setButtonsEnabled(true);
          });
        });
      });
    } else {
      runVisited(p1Vis, false, function() {
        if (!res.success) {
          setNodeClass(board.start, 'startTransparent');
          board.setButtonsEnabled(true);
          return;
        }
        var tEl = document.getElementById(board.target);
        if (!tEl || tEl.className !== 'visitedTargetNodeBlue') {
          setNodeClass(board.target, 'visitedTargetNodeBlue');
        }
        var items = [];
        for (var k = 0; k < p1Path.length; k++) {
          items.push({ id: p1Path[k], dir: p1Dirs[k] || '' });
        }
        runShortestPath(items, res.phase1 ? res.phase1.target_dir : '', function() {
          board.setButtonsEnabled(true);
        });
      });
    }
  }

  function renderInstantResult(res) {
    clearAllTimers();
    board.clearPath(false);
    var hasObj = !!res.has_object;
    var searchType = res.search_type || 'weighted';
    var p1Vis = res.phase1 ? asArr(res.phase1.visited) : [];
    var p1Path = res.phase1 ? asArr(res.phase1.path_ids) : [];
    var p2Vis = res.phase2 ? asArr(res.phase2.visited) : [];
    var p2Path = res.phase2 ? asArr(res.phase2.path_ids) : [];
    var skipSet = {};
    skipSet[board.start] = true;
    skipSet[board.target] = true;
    if (board.object) skipSet[board.object] = true;

    function paintInstantVisited(list, isObjPhase) {
      for (var i = 0; i < list.length; i++) {
        var id = list[i];
        if (skipSet[id]) continue;
        var w = board.nodes[id] && board.nodes[id].weight === 15;
        setNodeClass(id, isObjPhase ? (w ? 'instantvisitedobject weight' : 'instantvisitedobject') : (w ? 'instantvisited weight' : 'instantvisited'));
      }
    }

    function paintInstantPath(ids) {
      for (var i = 0; i < ids.length; i++) {
        var id = ids[i];
        if (skipSet[id]) continue;
        var w = board.nodes[id] && board.nodes[id].weight === 15;
        setNodeClass(id, w ? 'instantshortest-path weight' : 'instantshortest-path');
      }
    }

    if (hasObj) {
      paintInstantVisited(p1Vis, true);
      if (res.phase2) {
        paintInstantVisited(p2Vis, false);
        if (res.success) {
          paintInstantPath(p1Path);
          paintInstantPath(p2Path);
          setNodeClass(board.target, dirClass(res.phase2.target_dir, searchType, true));
        }
      }
      setNodeClass(board.object, res.phase2 ? 'visitedObjectNode' : 'instantobjectTransparent');
    } else {
      paintInstantVisited(p1Vis, false);
      if (res.success) {
        paintInstantPath(p1Path);
        setNodeClass(board.target, dirClass(res.phase1 ? res.phase1.target_dir : '', searchType, true));
      }
    }
    setNodeClass(board.start, 'instantStartTransparent');
  }

  function renderMazeResult(res) {
    clearAllTimers();
    var cells = asArr(res.cells);
    var cellType = res.cell_type || 'wall';
    var cls = cellType === 'weight' ? 'unvisited weight' : 'wall';

    if (!res.animate || cells.length === 0) {
      for (var i = 0; i < cells.length; i++) {
        var id = cells[i];
        if (board.nodes[id]) {
          board.nodes[id].status = cellType === 'weight' ? 'unvisited' : 'wall';
          board.nodes[id].weight = cellType === 'weight' ? 15 : 0;
          setNodeClass(id, cls);
        }
      }
      return;
    }

    board.setButtonsEnabled(false);
    var isFast = (board.speed === 'fast');
    var idx = 0;
    if (isFast) {
      var batch = Math.max(8, Math.ceil(cells.length / 28));
      function frameMaze() {
        if (idx >= cells.length) {
          board.setButtonsEnabled(true);
          return;
        }
        var end = Math.min(idx + batch, cells.length);
        for (var j = idx; j < end; j++) {
          var cid = cells[j];
          if (board.nodes[cid]) {
            board.nodes[cid].status = cellType === 'weight' ? 'unvisited' : 'wall';
            board.nodes[cid].weight = cellType === 'weight' ? 15 : 0;
            setNodeClass(cid, cls);
          }
        }
        idx = end;
        board.animRaf = requestAnimationFrame(frameMaze);
      }
      board.animRaf = requestAnimationFrame(frameMaze);
    } else {
      var delay = board.speed === 'average' ? 25 : 75;
      function stepMaze() {
        if (idx >= cells.length) {
          board.setButtonsEnabled(true);
          return;
        }
        var cid = cells[idx];
        if (board.nodes[cid]) {
          board.nodes[cid].status = cellType === 'weight' ? 'unvisited' : 'wall';
          board.nodes[cid].weight = cellType === 'weight' ? 15 : 0;
          setNodeClass(cid, cls);
        }
        idx++;
        board.animTimer = setTimeout(stepMaze, delay);
      }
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
      board.updateAlgorithmUI('dijkstra', null, \"Visualize Dijkstra's!\", \"Dijkstra's Algorithm is <i><b>weighted</b></i> and <i><b>guarantees</b></i> the shortest path!\");
    });
    $('#startButtonAStar2').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('astar', 'poweredManhattanDistance', 'Visualize A*!', 'A* Search is <i><b>weighted</b></i> and <i><b>guarantees</b></i> the shortest path!');
    });
    $('#startButtonGreedy').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('greedy', null, 'Visualize Greedy!', 'Greedy Best-first Search is <i><b>weighted</b></i> and <i><b>does not guarantee</b></i> the shortest path!');
    });
    $('#startButtonAStar').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('CLA', 'manhattanDistance', 'Visualize Swarm!', 'Swarm Algorithm is <i><b>weighted</b></i> and <i><b>does not guarantee</b></i> the shortest path!');
    });
    $('#startButtonAStar3').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('CLA', 'extraPoweredManhattanDistance', 'Visualize Convergent Swarm!', 'Convergent Swarm Algorithm is <i><b>weighted</b></i> and <i><b>does not guarantee</b></i> the shortest path!');
    });
    $('#startButtonBidirectional').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('bidirectional', 'manhattanDistance', 'Visualize Bidirectional Swarm!', 'Bidirectional Swarm Algorithm is <i><b>weighted</b></i> and <i><b>does not guarantee</b></i> the shortest path!');
    });
    $('#startButtonBFS').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('bfs', null, 'Visualize BFS!', 'Breath-first Search is <i><b>unweighted</b></i> and <i><b>guarantees</b></i> the shortest path!');
    });
    $('#startButtonDFS').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn) return;
      board.updateAlgorithmUI('dfs', null, 'Visualize DFS!', 'Depth-first Search is <i><b>unweighted</b></i> and <i><b>does not guarantee</b></i> the shortest path!');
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
          object: board.numberOfObjects ? board.object : '',
          nonce: Date.now() + Math.random()
        }, { priority: 'event' });
      }
    }
    $('#startButtonCreateMazeTwo').on('click', function(e) { e.preventDefault(); triggerMaze('recursive_division'); });
    $('#startButtonCreateMazeThree').on('click', function(e) { e.preventDefault(); triggerMaze('recursive_division_vertical'); });
    $('#startButtonCreateMazeFour').on('click', function(e) { e.preventDefault(); triggerMaze('recursive_division_horizontal'); });
    $('#startButtonCreateMazeOne').on('click', function(e) { e.preventDefault(); triggerMaze('random_wall'); });
    $('#startButtonCreateMazeWeights').on('click', function(e) { e.preventDefault(); triggerMaze('random_weight'); });
    $('#startStairDemonstration').on('click', function(e) { e.preventDefault(); triggerMaze('stair'); });

    // Add / Remove Bomb
    $('#startButtonAddObject').on('click', function(e) {
      e.preventDefault();
      if (!board.buttonsOn || board.currentAlgorithm === 'bidirectional') return;
      invalidateStats();
      if (!board.numberOfObjects) {
        var r = Math.floor(board.height / 2);
        var c = Math.floor(2 * board.width / 4);
        var objId = r + '-' + c;
        if (objId !== board.start && objId !== board.target && board.nodes[objId]) {
          $('#startButtonAddObject').html('<a href=\"#\">Remove Bomb</a>');
          board.clearPath(true);
          board.object = objId;
          board.numberOfObjects = 1;
          board.nodes[objId].status = 'object';
          board.nodes[objId].weight = 0;
          setNodeClass(objId, 'object');
        }
      } else {
        var oldId = board.object;
        $('#startButtonAddObject').html('<a href=\"#\">Add Bomb</a>');
        if (oldId && board.nodes[oldId]) {
          board.nodes[oldId].status = 'unvisited';
          setNodeClass(oldId, 'unvisited');
        }
        board.object = null;
        board.numberOfObjects = 0;
        board.isObject = false;
        board.clearPath(true);
      }
    });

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
