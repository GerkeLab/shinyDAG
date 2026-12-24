// Sketch pad: an SVG grid where nodes are dragged between cells and arrows are
// drawn between nodes. It only displays the state R sends and reports what the
// user did; R decides what changes and sends the new state back.

(function () {
  "use strict";

  const SVG_NS = "http://www.w3.org/2000/svg";
  const CELL = 80;
  const NODE_HEIGHT = 44;
  const NODE_MIN_WIDTH = 56;
  const CHAR_WIDTH = 12.5;
  const NODE_MAX_WIDTH = CELL * 1.9;
  const DRAG_THRESHOLD = 4;
  const LINE_WIDTHS = {
    "ultra thin": 0.75, "very thin": 1, thin: 1.5, semithick: 2,
    thick: 2.6, "very thick": 3.4, "ultra thick": 4.4,
  };

  function svgEl(name, attributes, parent) {
    const node = document.createElementNS(SVG_NS, name);
    for (const key in attributes || {}) node.setAttribute(key, attributes[key]);
    if (parent) parent.appendChild(node);
    return node;
  }

  class Pad {
    constructor(root) {
      this.root = root;
      this.state = { cols: 12, rows: 7, nodes: [], edges: [], selected: null };
      this.drag = null;
      this.rename = null;
      this.lastEdit = 0;

      this.svg = svgEl("svg", { class: "shinydag-pad-svg" }, root);
      const defs = svgEl("defs", {}, this.svg);
      const dots = svgEl(
        "pattern",
        { id: root.id + "-dots", width: CELL, height: CELL, patternUnits: "userSpaceOnUse" },
        defs
      );
      svgEl("circle", { cx: CELL / 2, cy: CELL / 2, r: 2.2, class: "dot" }, dots);
      this.background = svgEl("rect", { class: "background", fill: "url(#" + root.id + "-dots)" }, this.svg);
      this.hint = svgEl("text", { class: "hint", "text-anchor": "middle" }, this.svg);
      this.edgeLayer = svgEl("g", {}, this.svg);
      this.nodeLayer = svgEl("g", {}, this.svg);
      this.overlay = svgEl("g", { class: "overlay" }, this.svg);

      this.svg.addEventListener("pointerdown", (event) => this.onPointerDown(event));
      this.svg.addEventListener("pointermove", (event) => this.onPointerMove(event));
      this.svg.addEventListener("pointerup", (event) => this.onPointerUp(event));
      this.svg.addEventListener("pointercancel", () => this.endDrag());
      this.svg.addEventListener("dblclick", (event) => this.onDoubleClick(event));
      root.addEventListener("keydown", (event) => this.onKeyDown(event));
      document.addEventListener("change", (event) => {
        if (event.target.name === root.dataset.modeInput) this.showMode();
      });
      this.showMode();
    }

    // "move" or "connect", read from the radio buttons that own it.
    mode() {
      const name = this.root.dataset.modeInput;
      const checked = name && document.querySelector('input[name="' + name + '"]:checked');
      return checked ? checked.value : "move";
    }

    showMode() {
      this.root.classList.toggle("mode-connect", this.mode() === "connect");
    }

    emit(payload) {
      // The nonce makes two identical actions in a row two separate events.
      Shiny.setInputValue(this.root.id + "_event", Object.assign({ nonce: Math.random() }, payload), {
        priority: "event",
      });
    }

    // Selecting shows at once, without waiting for R to send the state back,
    // so a key pressed right after a click acts on what was clicked.
    select(kind, id) {
      this.state.selected = kind === "none" ? null : { type: kind, id };
      this.emit(kind === "none" ? { type: "select", kind } : { type: "select", kind, id });
      if (!this.drag) this.render();
    }

    setState(state) {
      this.state = state;
      if (!this.drag) this.render();
      if (state.edit && state.edit.n !== this.lastEdit) {
        this.lastEdit = state.edit.n;
        this.startRename(state.edit.id);
      }
    }

    // ---- Geometry ---------------------------------------------------------

    center(node) {
      return { x: (node.x - 0.5) * CELL, y: (this.state.rows - node.y + 0.5) * CELL };
    }

    cellAt(point) {
      return { x: Math.floor(point.x / CELL) + 1, y: this.state.rows - Math.floor(point.y / CELL) };
    }

    inGrid(cell) {
      return cell.x >= 1 && cell.x <= this.state.cols && cell.y >= 1 && cell.y <= this.state.rows;
    }

    nodeAtCell(cell) {
      return this.state.nodes.find((node) => node.x === cell.x && node.y === cell.y);
    }

    node(id) {
      return this.state.nodes.find((node) => node.id === id);
    }

    pointer(event) {
      const point = this.svg.createSVGPoint();
      point.x = event.clientX;
      point.y = event.clientY;
      return point.matrixTransform(this.svg.getScreenCTM().inverse());
    }

    // A quadratic curve whose tangent leaves the source at `angle` degrees to
    // the left of the straight line, which is what TikZ's "bend left" means.
    edgeGeometry(from, to, angle) {
      const dx = to.x - from.x;
      const dy = to.y - from.y;
      const length = Math.hypot(dx, dy) || 1;
      const bend = (Math.max(-75, Math.min(75, angle)) * Math.PI) / 180;
      const offset = (length / 2) * Math.tan(bend);
      const control = {
        x: (from.x + to.x) / 2 + (dy / length) * offset,
        y: (from.y + to.y) / 2 - (dx / length) * offset,
      };
      return { start: this.clip(from, control), control, end: this.clip(to, control) };
    }

    // Where the line from a node's center toward `target` leaves the node box.
    clip(box, target) {
      const vx = target.x - box.x;
      const vy = target.y - box.y;
      const scale = Math.min(
        (box.width / 2 + 5) / Math.abs(vx || 1e-9),
        (NODE_HEIGHT / 2 + 5) / Math.abs(vy || 1e-9)
      );
      return scale >= 1 ? { x: box.x, y: box.y } : { x: box.x + vx * scale, y: box.y + vy * scale };
    }

    arrowHead(end, control, size) {
      const dx = end.x - control.x;
      const dy = end.y - control.y;
      const length = Math.hypot(dx, dy) || 1;
      const ux = dx / length;
      const uy = dy / length;
      const base = { x: end.x - ux * size * 2.2, y: end.y - uy * size * 2.2 };
      return (
        "M" + end.x + "," + end.y +
        " L" + (base.x - uy * size) + "," + (base.y + ux * size) +
        " L" + (base.x + uy * size) + "," + (base.y - ux * size) + " Z"
      );
    }

    // ---- Drawing ----------------------------------------------------------

    render() {
      const { cols, rows, nodes, edges, selected } = this.state;
      const width = cols * CELL;
      const height = rows * CELL;
      this.svg.setAttribute("viewBox", "0 0 " + width + " " + height);
      this.background.setAttribute("width", width);
      this.background.setAttribute("height", height);
      this.hint.textContent = nodes.length ? "" : "Double-click anywhere to add your first node";
      this.hint.setAttribute("x", width / 2);
      this.hint.setAttribute("y", height / 2);

      this.nodeLayer.replaceChildren();
      const boxes = {};
      for (const node of nodes) {
        const position = this.center(node);
        const isSelected = selected && selected.type === "node" && selected.id === node.id;
        const group = svgEl(
          "g",
          {
            class: ["node", node.role, node.adjusted ? "adjusted" : "", isSelected ? "selected" : ""].join(" "),
            "data-node": node.id,
            transform: "translate(" + position.x + "," + position.y + ")",
          },
          this.nodeLayer
        );
        svgEl("title", {}, group).textContent = node.name;
        const rect = svgEl("rect", { height: NODE_HEIGHT, y: -NODE_HEIGHT / 2, rx: node.adjusted ? 0 : 8 }, group);
        const label = svgEl("text", { "text-anchor": "middle", dy: "0.35em" }, group);
        label.textContent = node.name;
        // getComputedTextLength() is 0 while the pad is hidden in another tab.
        let textWidth = label.getComputedTextLength() || node.name.length * CHAR_WIDTH;
        let shown = node.name;
        while (textWidth + 24 > NODE_MAX_WIDTH && shown.length > 1) {
          shown = shown.slice(0, -1);
          label.textContent = shown + "\u2026";
          textWidth = label.getComputedTextLength() || (shown.length + 1) * CHAR_WIDTH;
        }
        const boxWidth = Math.max(NODE_MIN_WIDTH, textWidth + 24);
        rect.setAttribute("width", boxWidth);
        rect.setAttribute("x", -boxWidth / 2);
        boxes[node.id] = { x: position.x, y: position.y, width: boxWidth };
      }
      this.boxes = boxes;

      this.edgeLayer.replaceChildren();
      for (const edge of edges) {
        const from = boxes[edge.from];
        const to = boxes[edge.to];
        if (!from || !to) continue;
        const { start, control, end } = this.edgeGeometry(from, to, edge.angle);
        const curve =
          "M" + start.x + "," + start.y + " Q" + control.x + "," + control.y + " " + end.x + "," + end.y;
        const isSelected = selected && selected.type === "edge" && selected.id === edge.key;
        const group = svgEl("g", { class: "edge" + (isSelected ? " selected" : ""), "data-edge": edge.key }, this.edgeLayer);
        const lineWidth = LINE_WIDTHS[edge.lwd] || 1.5;
        svgEl("path", { class: "halo", d: curve }, group);
        svgEl(
          "path",
          {
            class: "line",
            d: curve,
            stroke: edge.color,
            "stroke-width": lineWidth,
            "stroke-dasharray": edge.lty === "dashed" ? "7 5" : "none",
          },
          group
        );
        svgEl("path", { class: "head", d: this.arrowHead(end, control, 4 + lineWidth), fill: edge.color }, group);
        svgEl("path", { class: "hit", d: curve }, group);
      }
    }

    // ---- Pointer ----------------------------------------------------------

    onPointerDown(event) {
      if (event.button !== 0) return;
      this.root.focus({ preventScroll: true });
      const nodeEl = event.target.closest("[data-node]");
      const edgeEl = event.target.closest("[data-edge]");
      if (nodeEl) {
        const connect = this.mode() === "connect" || event.shiftKey;
        this.drag = {
          kind: connect ? "connect" : "move",
          id: nodeEl.dataset.node,
          element: nodeEl,
          start: this.pointer(event),
          moved: false,
        };
        this.svg.setPointerCapture(event.pointerId);
      } else if (edgeEl) {
        this.select("edge", edgeEl.dataset.edge);
      } else {
        this.select("none");
      }
    }

    onPointerMove(event) {
      const drag = this.drag;
      if (!drag) return;
      const point = this.pointer(event);
      if (!drag.moved && Math.hypot(point.x - drag.start.x, point.y - drag.start.y) < DRAG_THRESHOLD) return;
      drag.moved = true;
      const cell = this.cellAt(point);
      const occupant = this.nodeAtCell(cell);
      this.overlay.replaceChildren();
      if (drag.kind === "move") {
        drag.element.setAttribute("transform", "translate(" + point.x + "," + point.y + ")");
        drag.element.classList.add("dragging");
        const free = this.inGrid(cell) && (!occupant || occupant.id === drag.id);
        if (this.inGrid(cell)) {
          svgEl(
            "rect",
            {
              class: "target" + (free ? "" : " invalid"),
              x: (cell.x - 1) * CELL + 6,
              y: (this.state.rows - cell.y) * CELL + 6,
              width: CELL - 12,
              height: CELL - 12,
              rx: 8,
            },
            this.overlay
          );
        }
      } else {
        const from = this.boxes[drag.id];
        const target = occupant && occupant.id !== drag.id ? this.boxes[occupant.id] : null;
        svgEl(
          "line",
          { class: "rubber", x1: from.x, y1: from.y, x2: target ? target.x : point.x, y2: target ? target.y : point.y },
          this.overlay
        );
        this.nodeLayer.querySelectorAll(".node").forEach((node) => {
          node.classList.toggle("drop", Boolean(target) && node.dataset.node === occupant.id);
        });
      }
    }

    onPointerUp(event) {
      const drag = this.drag;
      if (!drag) return;
      const selected = this.state.selected;
      const source = selected && selected.type === "node" ? selected.id : null;
      if (!drag.moved) {
        if (drag.kind === "connect" && source && source !== drag.id) {
          // Click a source, then click a target.
          this.emit({ type: "connect", from: source, to: drag.id });
        } else if (drag.kind === "connect" && source === drag.id) {
          this.select("none");
        } else {
          this.select("node", drag.id);
        }
      } else {
        const cell = this.cellAt(this.pointer(event));
        const occupant = this.nodeAtCell(cell);
        if (drag.kind === "move") {
          const node = this.node(drag.id);
          const changed = node && (node.x !== cell.x || node.y !== cell.y);
          if (this.inGrid(cell) && !occupant && changed) {
            this.emit({ type: "move", id: drag.id, x: cell.x, y: cell.y });
          }
        } else if (occupant && occupant.id !== drag.id) {
          this.emit({ type: "connect", from: drag.id, to: occupant.id });
        }
      }
      this.endDrag();
    }

    endDrag() {
      this.drag = null;
      this.overlay.replaceChildren();
      this.render();
    }

    onDoubleClick(event) {
      const nodeEl = event.target.closest("[data-node]");
      if (nodeEl) {
        this.startRename(nodeEl.dataset.node);
        return;
      }
      if (event.target.closest("[data-edge]")) return;
      const cell = this.cellAt(this.pointer(event));
      if (this.inGrid(cell) && !this.nodeAtCell(cell)) this.emit({ type: "add", x: cell.x, y: cell.y });
    }

    // ---- Keyboard ---------------------------------------------------------

    onKeyDown(event) {
      if (event.target !== this.root) return;
      const selected = this.state.selected;
      const modifier = event.ctrlKey || event.metaKey;
      const key = event.key;
      if (modifier && key.toLowerCase() === "z") {
        this.emit({ type: event.shiftKey ? "redo" : "undo" });
      } else if (modifier && key.toLowerCase() === "y") {
        this.emit({ type: "redo" });
      } else if ((key === "Delete" || key === "Backspace") && selected) {
        this.emit({ type: "delete" });
      } else if (key === "Escape") {
        this.select("none");
      } else if ((key === "Enter" || key === "F2") && selected && selected.type === "node") {
        this.startRename(selected.id);
      } else if (key.startsWith("Arrow") && selected && selected.type === "node") {
        const node = this.node(selected.id);
        const step = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1] }[key];
        const cell = { x: node.x + step[0], y: node.y + step[1] };
        if (this.inGrid(cell) && !this.nodeAtCell(cell)) {
          this.emit({ type: "move", id: node.id, x: cell.x, y: cell.y });
        }
      } else {
        return;
      }
      event.preventDefault();
    }

    // ---- Renaming in place ------------------------------------------------

    startRename(id) {
      const node = this.node(id);
      const element = this.nodeLayer.querySelector('[data-node="' + id + '"]');
      if (!node || !element) return;
      this.stopRename(false);
      const box = element.getBoundingClientRect();
      const host = this.root.getBoundingClientRect();
      const width = Math.max(120, box.width + 40);
      const input = document.createElement("input");
      input.type = "text";
      input.className = "form-control form-control-sm shinydag-pad-rename";
      input.value = node.name;
      input.setAttribute("aria-label", "Node name");
      input.style.width = width + "px";
      input.style.left = box.left - host.left + box.width / 2 - width / 2 + "px";
      input.style.top = box.top - host.top + box.height / 2 - 16 + "px";
      this.rename = { id, input, original: node.name };
      input.addEventListener("keydown", (event) => {
        event.stopPropagation();
        if (event.key === "Enter") this.stopRename(true, true);
        if (event.key === "Escape") this.stopRename(false, true);
      });
      input.addEventListener("blur", () => this.stopRename(true));
      this.root.appendChild(input);
      input.focus();
      input.select();
    }

    // `refocus` hands the keyboard back to the pad. It is skipped when the
    // field lost focus because the user clicked something else.
    stopRename(commit, refocus) {
      const rename = this.rename;
      if (!rename) return;
      this.rename = null;
      const name = rename.input.value.trim();
      rename.input.remove();
      if (commit && name && name !== rename.original) this.emit({ type: "rename", id: rename.id, name });
      if (refocus) this.root.focus({ preventScroll: true });
    }
  }

  const pads = new WeakMap();

  const binding = new Shiny.OutputBinding();
  Object.assign(binding, {
    find: (scope) => $(scope).find(".shinydag-pad"),
    renderValue: (el, state) => {
      if (!pads.has(el)) pads.set(el, new Pad(el));
      if (state) pads.get(el).setState(state);
    },
  });
  Shiny.outputBindings.register(binding, "shinydag.pad");
})();
