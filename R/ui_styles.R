# ==============================================================================
# Pathfinding Visualizer (Pure R Shiny): Styling Generator
# Programmatically builds all CSS rules in R from inline SVG assets.
# ==============================================================================

pv_build_css <- function(assets) {
  paste0(
    "
    body {
      font-family: 'Lato', Helvetica, Arial, sans-serif;
      font-size: 18px;
      line-height: 1.72222;
      color: #34495e;
      background-color: #ffffff;
      margin: 0;
      padding: 0;
    }

    /* Flat-UI Navbar Overrides matching cssBasic.css */
    .navbar {
      font-size: 16px;
      min-height: 53px;
      margin-bottom: 30px;
      border: none;
      border-radius: 0px;
    }
    .navbar .container-fluid {
      padding-left: 21px;
      padding-right: 21px;
    }
    .navbar-brand {
      font-size: 20px;
      line-height: 1.042;
      height: 53px;
      font-weight: 700;
      padding: 14px 21px;
    }
    @media (min-width: 768px) {
      .navbar > .container-fluid .navbar-brand {
        margin-left: -21px;
      }
    }
    .navbar-nav {
      margin: 0;
    }
    .navbar-nav > li > a {
      font-size: 14px;
      padding: 15px 21px;
      line-height: 23px;
      font-weight: 700;
    }
    .navbar-btn {
      margin-top: 6px;
      margin-bottom: 6px;
    }
    .btn {
      border: none;
      font-size: 15px;
      font-weight: normal;
      line-height: 1.4;
      border-radius: 4px;
      padding: 10px 15px;
      -webkit-font-smoothing: subpixel-antialiased;
      transition: border 0.25s linear, color 0.25s linear, background-color 0.25s linear;
    }
    .btn:hover, .btn:focus {
      outline: none;
      color: #ffffff;
    }
    .navbar-inverse {
      background-color: #34495e;
      border-color: #34495e;
    }
    .navbar-inverse .navbar-brand {
      color: #ffffff;
    }
    .navbar-inverse .navbar-brand:hover,
    .navbar-inverse .navbar-brand:focus {
      color: #1abc9c;
      background-color: transparent;
    }
    .navbar-inverse .navbar-nav > li > a {
      color: #ffffff;
    }
    .navbar-inverse .navbar-nav > li > a:hover,
    .navbar-inverse .navbar-nav > li > a:focus {
      color: #1abc9c;
      background-color: transparent;
    }
    .navbar-inverse .navbar-nav > li.disabledA > a:hover {
      color: rgb(185, 15, 15);
      background-color: transparent;
    }
    .navbar-inverse .navbar-nav > .dropdown > a .caret {
      border-top-color: #4b6075;
      border-bottom-color: #4b6075;
    }
    .navbar-inverse .navbar-nav > .dropdown > a:hover .caret,
    .navbar-inverse .navbar-nav > .dropdown > a:focus .caret {
      border-top-color: #1abc9c;
      border-bottom-color: #1abc9c;
    }
    .navbar-inverse .navbar-nav > .open > a,
    .navbar-inverse .navbar-nav > .open > a:hover,
    .navbar-inverse .navbar-nav > .open > a:focus {
      background-color: #1abc9c;
      color: #ffffff;
      border-left-color: transparent;
    }
    .navbar-inverse .navbar-nav > .open > a .caret,
    .navbar-inverse .navbar-nav > .open > a:hover .caret,
    .navbar-inverse .navbar-nav > .open > a:focus .caret {
      border-top-color: #ffffff;
      border-bottom-color: #ffffff;
    }
    .navbar-inverse .navbar-nav > .open > .dropdown-menu {
      background-color: #34495e;
      padding: 3px 4px;
      border: none;
      min-width: 100%;
      margin-top: 9px;
      border-radius: 4px;
      box-shadow: none;
    }
    .navbar-inverse .navbar-nav > .open > .dropdown-menu > li > a {
      color: #e1e4e7;
      border-radius: 4px;
      padding: 6px 9px;
      font-size: 14px;
    }
    .navbar-inverse .navbar-nav > .open > .dropdown-menu > li > a:hover,
    .navbar-inverse .navbar-nav > .open > .dropdown-menu > li > a:focus {
      color: #ffffff;
      background-color: #1abc9c;
    }
    .navbar-inverse .navbar-nav > .open > .dropdown-menu > li.disabledA > a:hover {
      color: #ffffff;
      background-color: rgb(185, 15, 15);
    }
    .navbar-inverse .navbar-btn {
      color: #ffffff;
      background-color: #1abc9c;
    }
    .navbar-inverse .navbar-btn:hover,
    .navbar-inverse .navbar-btn:focus,
    .navbar-inverse .navbar-btn:active {
      color: #ffffff;
      background-color: #48c9b0;
      border-color: #48c9b0;
    }
    #startButtonStart {
      padding-left: 20px;
      padding-right: 20px;
    }

    /* Sprite Classes */
    .start {
      background-image: url(\"", assets$triangle_right, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: specialNodes 2.0s ease-out 0s 1 alternate forwards running;
    }
    .instantshortest-path-up {
      background: url(\"", assets$triangle_up, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .shortest-path-up {
      background: url(\"", assets$triangle_up, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: triangletwo 1.5s linear 0s 1 alternate forwards running;
    }
    .instantshortest-path-down {
      background: url(\"", assets$triangle_down, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .shortest-path-down {
      background: url(\"", assets$triangle_down, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: triangletwo 1.5s linear 0s 1 alternate forwards running;
    }
    .instantshortest-path-right {
      background: url(\"", assets$triangle_right, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .shortest-path-right {
      background: url(\"", assets$triangle_right, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: triangletwo 1.5s linear 0s 1 alternate forwards running;
    }
    .instantshortest-path-left {
      background: url(\"", assets$triangle_left, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .shortest-path-left {
      background: url(\"", assets$triangle_left, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: triangletwo 1.5s linear 0s 1 alternate forwards running;
    }
    .instantStartTransparent {
      opacity: 0.5;
      background-image: url(\"", assets$triangle_right, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .startTransparent {
      opacity: 0.5;
      background-image: url(\"", assets$triangle_right, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: specialNodes 2.0s ease-out 0s 1 alternate forwards running;
    }
    .visitedStartNodeBlue {
      background-image: url(\"", assets$triangle_right, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedStartNodeBlueAnimation 2.0s ease-out 0s 1 alternate forwards running;
    }
    .visitedStartNodePurple {
      background-image: url(\"", assets$triangle_right, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedStartNodePurpleAnimation 2.0s ease-out 0s 1 alternate forwards running;
    }

    /* Unweighted spaceship sprite swap (BFS & DFS) */
    .pv-unweighted .start,
    .pv-unweighted .instantStartTransparent,
    .pv-unweighted .startTransparent,
    .pv-unweighted .visitedStartNodeBlue,
    .pv-unweighted .visitedStartNodePurple,
    .pv-unweighted .shortest-path-up,
    .pv-unweighted .shortest-path-down,
    .pv-unweighted .shortest-path-left,
    .pv-unweighted .shortest-path-right,
    .pv-unweighted .instantshortest-path-up,
    .pv-unweighted .instantshortest-path-down,
    .pv-unweighted .instantshortest-path-left,
    .pv-unweighted .instantshortest-path-right {
      background-image: url(\"", assets$spaceship, "\") !important;
    }

    .visitedObjectNode {
      background-image: url(\"", assets$diamond, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedStartNodeBlueAnimation 2.0s ease-out 0s 1 alternate forwards running;
    }
    .visitedTargetNodeBlue {
      background-image: url(\"", assets$circle, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedStartNodeBlueAnimation 2.0s ease-out 0s 1 alternate forwards running;
    }
    .visitedTargetNodePurple {
      background-image: url(\"", assets$circle, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedStartNodePurpleAnimation 2.0s ease-out 0s 1 alternate forwards running;
    }

    @keyframes visitedStartNodePurpleAnimation {
      0% { transform: scale(.3); background-color: rgba(41, 4, 24, 0.75); border-radius: 100%; }
      50% { background-color: rgba(97, 0, 20, 0.75); }
      75% { transform: scale(1.2); background-color: rgba(216, 5, 141, 0.75); }
      100% { transform: scale(1.0); background-color: rgba(178, 67, 255, 0.75); }
    }
    @keyframes visitedStartNodeBlueAnimation {
      0% { transform: scale(.3); background-color: rgba(0, 0, 66, 0.75); border-radius: 100%; }
      50% { background-color: rgba(17, 104, 217, 0.75); }
      75% { transform: scale(1.2); background-color: rgba(0, 217, 159, 0.75); }
      100% { transform: scale(1.0); background-color: rgba(0, 190, 218, 0.75); }
    }

    .strikethrough {
      color: rgb(185, 15, 15);
      text-decoration: line-through;
    }

    /* Status Bar & Run Stats (19px/20px enlarged typography) */
    #statusBar {
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 24px;
      box-sizing: border-box;
      min-height: 60px;
      padding: 8px 10px 8px 10px;
    }
    #algorithmDescriptor {
      text-align: left;
      color: #34495e;
      padding: 8px 0 8px 20px;
      margin: 0;
      flex: 1 1 auto;
      min-width: 0;
      font-size: 19px;
      line-height: 1.4;
      font-weight: 500;
    }
    #runStats {
      position: relative;
      flex: 0 0 auto;
      color: #34495e;
      font-size: 18px;
    }
    .runStats-summary {
      display: inline-flex;
      align-items: center;
      gap: 10px;
      max-width: 100%;
      border: 1px solid transparent;
      background-color: transparent;
      color: #34495e;
      border-radius: 6px;
      padding: 6px 12px;
      font-size: 19px;
      line-height: 1.3;
      cursor: pointer;
      white-space: nowrap;
      transition: border-color 0.15s ease, color 0.15s ease, background-color 0.15s ease;
    }
    .runStats-summary:hover,
    .runStats-summary[aria-expanded='true'] {
      border-color: #dfe6e9;
      color: #16a085;
      background-color: #f8fdfc;
    }
    .runStats-summary.is-empty {
      color: #95a5a6;
      font-style: italic;
      font-weight: 400;
      font-size: 17px;
    }
    .runStats-summary.is-failed {
      border-color: #f1b7b2;
      color: #b90f0f;
    }
    .runStats-current {
      display: inline-flex;
      align-items: baseline;
      gap: 9px;
      overflow: hidden;
      text-overflow: ellipsis;
      font-size: 19px;
    }
    .runStats-name {
      font-weight: 700;
      font-size: 20px;
    }
    .runStats-metric {
      color: #7f8c8d;
      font-size: 18px;
    }
    .runStats-metric b {
      color: inherit;
      font-weight: 700;
      font-variant-numeric: tabular-nums;
      font-size: 19px;
    }
    .runStats-summary:not(.is-empty) .runStats-metric b {
      color: #34495e;
    }
    .runStats-sep {
      color: #bdc3c7;
      font-size: 19px;
    }
    .runStats-caret {
      color: #95a5a6;
      font-size: 15px;
      line-height: 1;
    }
    .runStats-menu {
      position: absolute;
      right: 0;
      top: calc(100% + 8px);
      z-index: 1000;
      width: 660px;
      max-width: calc(100vw - 40px);
      box-sizing: border-box;
      background-color: #ffffff;
      border: 1px solid #dfe6e9;
      border-radius: 6px;
      box-shadow: 0 12px 32px rgba(52, 73, 94, 0.18);
      padding: 12px 14px 14px 14px;
      color: #34495e;
      font-size: 15px;
    }
    .runStats-menu[hidden] {
      display: none;
    }
    .runStats-menu-head {
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 10px;
      padding-bottom: 8px;
      border-bottom: 1px solid #ecf0f1;
    }
    .runStats-menu-title {
      font-weight: 700;
      font-size: 16px;
      letter-spacing: 0.02em;
      white-space: nowrap;
    }
    .runStats-menu-note {
      font-weight: 400;
      color: #95a5a6;
      font-size: 14px;
      margin-left: 5px;
    }
    #runStatsReset {
      border: 1px solid #dfe6e9;
      background-color: #f8fbfb;
      color: #7f8c8d;
      border-radius: 4px;
      font-size: 13px;
      line-height: 1;
      padding: 5px 10px;
      cursor: pointer;
      transition: background-color 0.15s ease, color 0.15s ease, border-color 0.15s ease;
    }
    #runStatsReset:hover {
      background-color: #e8f8f5;
      border-color: #1abc9c;
      color: #16a085;
    }
    .runStats-body {
      max-height: 320px;
      overflow-y: auto;
      overflow-x: hidden;
      margin-top: 6px;
      scrollbar-width: thin;
    }
    .runStats-empty {
      color: #95a5a6;
      font-style: italic;
      padding: 12px 4px;
      font-size: 15px;
    }
    .runStats-table {
      width: 100%;
      border-collapse: collapse;
      table-layout: fixed;
      line-height: 1.4;
    }
    .runStats-table th {
      position: sticky;
      top: 0;
      z-index: 1;
      background-color: #ffffff;
      color: #95a5a6;
      font-weight: 600;
      font-size: 14px;
      text-align: right;
      padding: 6px 8px;
      border-bottom: 1px solid #ecf0f1;
      white-space: nowrap;
    }
    .runStats-table td {
      text-align: right;
      padding: 6px 8px;
      border-bottom: 1px solid #f4f7f8;
      white-space: nowrap;
      font-size: 15px;
      font-variant-numeric: tabular-nums;
    }
    .runStats-table th:first-child,
    .runStats-table td:first-child {
      text-align: left;
    }
    .runStats-table th:nth-child(1) { width: 43%; }
    .runStats-table th:nth-child(2) { width: 15%; }
    .runStats-table th:nth-child(3) { width: 12%; }
    .runStats-table th:nth-child(4) { width: 14%; }
    .runStats-table th:nth-child(5) { width: 16%; }
    .runStats-table tr.is-current td {
      background-color: #e8f8f5;
      color: #16a085;
      font-weight: 600;
    }
    .runStats-table tr.is-current td:first-child {
      box-shadow: inset 3px 0 0 #1abc9c;
    }
    .runStats-table tr.is-best td:first-child::after {
      content: '\\2605';
      color: #f1c40f;
      font-size: 11px;
      margin-left: 4px;
    }
    .runStats-table tr.is-failed td {
      color: #b90f0f;
    }
    .runStats-table tr.is-failed.is-current td {
      background-color: #fdecea;
    }
    .runStats-algo {
      overflow: hidden;
      text-overflow: ellipsis;
    }
    .runStats-runs {
      color: #95a5a6;
      font-size: 12px;
      margin-left: 4px;
      font-weight: 400;
    }
    .runStats-table tr.is-current .runStats-runs {
      color: #16a085;
    }
    @media (max-width: 900px) {
      #statusBar {
        flex-direction: column;
        align-items: flex-start;
        gap: 8px;
      }
      #algorithmDescriptor {
        padding: 6px 10px;
        font-size: 18px;
      }
      #runStats {
        align-self: stretch;
        margin: 0 10px 4px 10px;
        font-size: 18px;
      }
      .runStats-summary {
        white-space: normal;
        font-size: 18px;
      }
      .runStats-current {
        flex-wrap: wrap;
        font-size: 18px;
      }
    }

    /* Legend & Grid Canvas */
    #mainText > ul {
      margin-top: 0;
      margin-bottom: 10px;
    }
    #mainText > ul li {
      display: inline-block;
      list-style: none;
      padding: 0 28px 0 0;
    }
    #mainText div {
      width: 25px;
      height: 25px;
      display: inline-block;
      position: relative;
      top: 0.35em;
      margin: 0 0.42em;
    }
    #mainGrid {
      position: absolute;
      z-index: 1;
      width: 100%;
    }
    #board {
      border-collapse: collapse;
      margin-left: 5px;
      margin-right: 5px;
    }
    #board td {
      width: 25px;
      height: 25px;
    }

    /* Cell States & Keyframe Animations */
    .instantvisited {
      border: 1px solid rgb(175, 216, 248);
      background-color: rgba(0, 190, 218, 0.75);
    }
    .instantvisited.weight {
      border: 1px solid rgb(175, 216, 248);
      background-color: rgba(0, 190, 218, 0.75);
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .visited {
      border: 1px solid rgb(175, 216, 248);
      animation: visitedAnimation 1.5s ease-out 0s 1 alternate forwards running;
    }
    .visited.weight {
      border: 1px solid rgb(175, 216, 248);
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedAnimation 1.5s ease-out 0s 1 alternate forwards running;
    }
    @keyframes visitedAnimation {
      0% { transform: scale(.3); background-color: rgba(0, 0, 66, 0.75); border-radius: 100%; }
      50% { background-color: rgba(17, 104, 217, 0.75); }
      75% { transform: scale(1.2); background-color: rgba(0, 217, 159, 0.75); }
      100% { transform: scale(1.0); background-color: rgba(0, 190, 218, 0.75); }
    }

    .wall {
      animation: wallAnimation 0.3s ease-out 0s 1 alternate forwards running;
    }
    @keyframes wallAnimation {
      0% { transform: scale(.3); background-color: rgb(12, 53, 71); }
      50% { transform: scale(1.2); background-color: rgb(12, 53, 71); }
      100% { transform: scale(1.0); background-color: rgb(12, 53, 71); }
    }

    .instantvisitedobject {
      border: 1px solid rgb(175, 216, 248);
      background-color: rgba(178, 67, 255, 0.75);
    }
    .instantvisitedobject.weight {
      border: 1px solid rgb(175, 216, 248);
      background-color: rgba(178, 67, 255, 0.75);
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .visitedobject {
      border: 1px solid rgb(175, 216, 248);
      animation: visitedObjectAnimation 1.5s ease-out 0s 1 alternate forwards running;
    }
    .visitedobject.weight {
      border: 1px solid rgb(175, 216, 248);
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: visitedObjectAnimation 1.5s ease-out 0s 1 alternate forwards running;
    }
    @keyframes visitedObjectAnimation {
      0% { transform: scale(.3); background-color: rgba(41, 4, 24, 0.75); border-radius: 100%; }
      50% { background-color: rgba(97, 0, 20, 0.75); }
      75% { transform: scale(1.2); background-color: rgba(216, 5, 141, 0.75); }
      100% { transform: scale(1.0); background-color: rgba(178, 67, 255, 0.75); }
    }

    .unvisited {
      border: 1px solid rgb(175, 216, 248);
      background-color: white;
    }
    .borderlessWeight {
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: unvisitedWeightAnimation 0.3s ease-out 0s 1 alternate forwards running;
    }
    .unvisited.weight {
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: unvisitedWeightAnimation 0.3s ease-out 0s 1 alternate forwards running;
    }
    @keyframes unvisitedWeightAnimation {
      0% { transform: scale(.3); }
      50% { transform: scale(1.2); }
      100% { transform: scale(1.0); }
    }

    .current {
      border: 1px solid rgb(175, 216, 248);
      background-color: rgb(255, 254, 106);
    }
    .object {
      background-image: url(\"", assets$diamond, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: specialNodes 2.0s ease-out 0s 1 alternate forwards running;
    }
    .instantobjectTransparent {
      opacity: 0.5;
      background-image: url(\"", assets$diamond, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .objectTransparent {
      opacity: 0.5;
      background-image: url(\"", assets$diamond, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: specialNodes 2.0s ease-out 0s 1 alternate forwards running;
    }
    .target {
      background-image: url(\"", assets$circle, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: specialNodes 2.0s ease-out 0s 1 alternate forwards running;
    }
    @keyframes specialNodes {
      0% { transform: scale(.3); }
      50% { transform: scale(1.2); }
      100% { transform: scale(1.0); }
    }

    .instantshortest-path {
      background-color: rgb(255, 254, 106);
    }
    .instantshortest-path.weight {
      background-color: rgb(255, 254, 106);
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    .shortest-path {
      background-color: rgb(255, 254, 106);
      animation: triangletwo 1.5s linear 0s 1 alternate forwards running;
    }
    .shortest-path.weight {
      background-color: rgb(255, 254, 106);
      background-image: url(\"", assets$weight, "\");
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
      animation: triangletwo 1.5s linear 0s 1 alternate forwards running;
    }
    @keyframes triangletwo {
      0% { transform: scale(.6); background-color: rgb(255, 254, 106); }
      50% { transform: scale(1.2); background-color: rgb(255, 254, 106); }
      100% { transform: scale(1.0); background-color: rgb(255, 254, 106); }
    }
    .shortest-path-unweighted {
      background: url(\"", assets$spaceship, "\");
      background-color: rgb(255, 254, 106);
      background-position: center;
      background-repeat: no-repeat;
      background-size: contain;
    }
    "
  )
}
