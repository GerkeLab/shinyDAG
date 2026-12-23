// TikZ preview: compiles TikZ in the browser and shows the result as an SVG
// whose text is converted to outlines, so the same SVG can be downloaded and
// opened anywhere without the Computer Modern fonts.

(function () {
  "use strict";

  const SVG_NS = "http://www.w3.org/2000/svg";
  const PNG_DPI = 600;
  // Canvases above roughly this many pixels fail on some phones and tablets.
  const PNG_MAX_PIXELS = 16e6;

  // The engine's LaTeX format sends \$ to a text-companion font it doesn't
  // ship, which stops the compile. Slot 36 of the text fonts is the dollar.
  const ENGINE_FIXES = "\\DeclareTextCommandDefault{\\textdollar}{{\\upshape\\char36 }}";

  // ---- Engine client ------------------------------------------------------

  const Engine = {
    worker: null,
    ready: false,
    job: null,
    queue: [],
    seq: 0,

    render(owner, request, config) {
      // Only the newest request per preview matters.
      this.queue = this.queue.filter((job) => {
        if (job.owner !== owner) return true;
        job.reject({ stage: "superseded" });
        return false;
      });
      return new Promise((resolve, reject) => {
        this.queue.push({ owner, request, config, resolve, reject });
        this.next();
      });
    },

    next() {
      if (this.job || !this.queue.length) return;
      const job = this.queue.shift();
      this.job = job;
      if (!this.worker) {
        this.worker = new Worker(job.config.worker, { type: "module" });
        this.worker.onmessage = (event) => this.receive(event.data);
        this.worker.onerror = (event) => this.crash(event.message || "The TeX engine stopped.");
      }
      job.id = ++this.seq;
      // The first compile also downloads the engine (about 5 MB).
      job.timer = setTimeout(() => this.crash("timeout"), this.ready ? 20000 : 90000);
      this.worker.postMessage({
        id: job.id,
        source: job.request.source,
        options: job.request.options,
        config: job.config.engine,
      });
    },

    receive(message) {
      if (message.fatal) {
        this.crash(message.message);
        return;
      }
      const job = this.job;
      if (!job || message.id !== job.id) return;
      clearTimeout(job.timer);
      this.job = null;
      if (message.ok) {
        this.ready = true;
        job.resolve(message.svg);
      } else {
        if (message.stage === "tex") this.ready = true;
        job.reject(message);
      }
      this.next();
    },

    // The worker is in an unknown state, so it is replaced on the next request.
    crash(message) {
      const job = this.job;
      this.job = null;
      if (this.worker) this.worker.terminate();
      this.worker = null;
      this.ready = false;
      if (job) {
        clearTimeout(job.timer);
        job.reject({ stage: "crash", message, log: "" });
      }
      this.next();
    },
  };

  // ---- SVG post-processing ------------------------------------------------

  const fonts = new Map();

  function loadFont(family, baseUrl) {
    if (!fonts.has(family)) {
      const request = fetch(baseUrl + "/" + encodeURIComponent(family) + ".ttf")
        .then((response) => {
          if (!response.ok) throw new Error("font " + family + " is not available");
          return response.arrayBuffer();
        })
        .then((buffer) => window.opentype.parse(buffer));
      request.catch(() => fonts.delete(family));
      fonts.set(family, request);
    }
    return fonts.get(family);
  }

  async function outlineText(svg, baseUrl) {
    for (const text of Array.from(svg.querySelectorAll("text"))) {
      const font = await loadFont(text.getAttribute("font-family"), baseUrl);
      const glyphs = font.getPath(
        text.textContent,
        parseFloat(text.getAttribute("x")) || 0,
        parseFloat(text.getAttribute("y")) || 0,
        parseFloat(text.getAttribute("font-size")) || 10
      );
      const path = document.createElementNS(SVG_NS, "path");
      path.setAttribute("d", glyphs.toPathData(3));
      path.setAttribute("fill", text.getAttribute("fill") || "#000");
      path.setAttribute("stroke", "none");
      const transform = text.getAttribute("transform");
      if (transform) path.setAttribute("transform", transform);
      text.replaceWith(path);
    }
  }

  // TeX can write raw markup into the SVG, and DAGs arrive from saved files,
  // so anything that could run script is removed before the SVG is shown.
  function sanitize(svg) {
    svg.querySelectorAll("script, foreignObject, iframe, object, embed").forEach((node) => node.remove());
    for (const node of [svg, ...svg.querySelectorAll("*")]) {
      for (const attribute of Array.from(node.attributes)) {
        const name = attribute.name.toLowerCase();
        const unsafeLink = /href$/.test(name) && !/^\s*#/.test(attribute.value);
        if (name.startsWith("on") || unsafeLink) node.removeAttribute(attribute.name);
      }
    }
  }

  function addPadding(svg, padding) {
    const box = (svg.getAttribute("viewBox") || "").split(/[\s,]+/).map(Number);
    if (box.length !== 4 || box.some(Number.isNaN)) return;
    const [x, y, width, height] = box;
    svg.setAttribute("viewBox", [x - padding, y - padding, width + 2 * padding, height + 2 * padding].join(" "));
    svg.setAttribute("width", width + 2 * padding + "pt");
    svg.setAttribute("height", height + 2 * padding + "pt");
  }

  async function finalize(raw, data, config) {
    const template = document.createElement("template");
    template.innerHTML = raw;
    const svg = template.content.querySelector("svg");
    if (!svg) throw { stage: "tex", message: "The engine produced no picture.", log: "" };
    sanitize(svg);
    await outlineText(svg, config.engine.fonts);
    addPadding(svg, Math.max(0, Number(data.padding) || 0));
    svg.setAttribute("xmlns", SVG_NS);
    return svg;
  }

  // ---- Preview element ----------------------------------------------------

  const previews = new WeakMap();

  function stateOf(el) {
    if (!previews.has(el)) previews.set(el, { token: 0, svg: null });
    return previews.get(el);
  }

  function readConfig(el) {
    const absolute = (url) => new URL(url, document.baseURI).href;
    return {
      worker: absolute(el.dataset.worker),
      engine: {
        entry: absolute(el.dataset.engineEntry),
        tex: absolute(el.dataset.engineTex),
        fonts: absolute(el.dataset.engineFonts),
      },
    };
  }

  function setStatus(el, status) {
    el.dataset.status = status;
    el.classList.toggle("is-busy", status === "busy");
    document
      .querySelectorAll('[data-shinydag-export][data-target="' + el.id + '"]')
      .forEach((button) => button.classList.toggle("disabled", status !== "ok"));
  }

  function message(className, ...children) {
    const box = document.createElement("div");
    box.className = className;
    box.append(...children);
    return box;
  }

  function describeError(error) {
    if (error.stage === "load") {
      return {
        title: "The TeX engine could not be loaded.",
        detail: "The preview downloads its engine the first time it is used, so it needs an internet connection.",
      };
    }
    if (error.stage === "crash" && error.message === "timeout") {
      return { title: "The preview took too long and was stopped.", detail: "" };
    }
    const missingFont = /Could not find font (\S+)/.exec(error.message || "");
    if (missingFont) {
      return {
        title: "This picture needs a font the browser engine does not have.",
        detail: "Missing font: " + missingFont[1] + ". A symbol in one of the labels is the usual cause.",
      };
    }
    const lines = (error.log || "").split("\n");
    const at = lines.findIndex((line) => line.startsWith("! "));
    if (at >= 0) {
      const where = lines.slice(at + 1, at + 8).find((line) => /^l\.\d+/.test(line));
      return { title: lines[at].slice(2), detail: where ? where.replace(/^l\.\d+\s*/, "near: ") : "" };
    }
    return { title: "LaTeX could not compile this picture.", detail: error.message || "" };
  }

  function showError(el, error) {
    const { title, detail } = describeError(error);
    const heading = document.createElement("strong");
    heading.textContent = title;
    const parts = [heading];
    if (detail) {
      const paragraph = document.createElement("p");
      paragraph.textContent = detail;
      parts.push(paragraph);
    }
    if (error.stage === "tex" || error.stage === "crash") {
      const hint = document.createElement("p");
      hint.className = "small mb-0";
      hint.innerHTML =
        'Characters such as <code>$ % &amp; _ # { }</code> are special in LaTeX. ' +
        "In a custom label, write them as <code>\\$</code>, <code>\\%</code> and so on.";
      parts.push(hint);
    }
    el.replaceChildren(message("alert alert-danger shinydag-tikz-message", ...parts));
  }

  function update(el, data) {
    const state = stateOf(el);
    const token = ++state.token;
    if (!data || !data.tikz || !data.tikz.trim()) {
      state.svg = null;
      const empty = document.createElement("p");
      empty.textContent = el.dataset.placeholder || "";
      el.replaceChildren(message("shinydag-tikz-message text-body-secondary", empty));
      setStatus(el, "empty");
      return;
    }
    setStatus(el, "busy");
    const config = readConfig(el);
    const request = {
      source: "\\begin{document}\n" + data.tikz + "\n\\end{document}",
      options: {
        tikzLibraries: data.libraries || "",
        addToPreamble: ENGINE_FIXES + (data.preamble || ""),
      },
    };
    Engine.render(el, request, config)
      .then((raw) => finalize(raw, data, config))
      .then((svg) => {
        if (token !== state.token) return;
        state.svg = svg;
        const shown = svg.cloneNode(true);
        // Twice the print size reads well on screen; CSS caps it at the card width.
        shown.style.width = (parseFloat(svg.getAttribute("width")) || 100) * 2 * (96 / 72) + "px";
        shown.setAttribute("role", "img");
        shown.setAttribute("aria-label", "Rendered DAG");
        el.replaceChildren(shown);
        setStatus(el, "ok");
      })
      .catch((error) => {
        if (token !== state.token || (error && error.stage === "superseded")) return;
        state.svg = null;
        showError(el, error instanceof Error ? { stage: "fonts", message: error.message } : error);
        setStatus(el, "error");
      });
  }

  // ---- Downloads ----------------------------------------------------------

  function save(blob, filename) {
    const link = document.createElement("a");
    link.href = URL.createObjectURL(blob);
    link.download = filename;
    document.body.appendChild(link);
    link.click();
    link.remove();
    setTimeout(() => URL.revokeObjectURL(link.href), 10000);
  }

  function svgText(svg) {
    return '<?xml version="1.0" encoding="UTF-8"?>\n' + new XMLSerializer().serializeToString(svg);
  }

  async function pngBlob(svg) {
    const width = parseFloat(svg.getAttribute("width"));
    const height = parseFloat(svg.getAttribute("height"));
    let scale = PNG_DPI / 72;
    if (width * height * scale * scale > PNG_MAX_PIXELS) {
      scale = Math.sqrt(PNG_MAX_PIXELS / (width * height));
    }
    const image = new Image();
    const url = URL.createObjectURL(new Blob([svgText(svg)], { type: "image/svg+xml" }));
    try {
      image.src = url;
      await image.decode();
      const canvas = document.createElement("canvas");
      canvas.width = Math.round(width * scale);
      canvas.height = Math.round(height * scale);
      const context = canvas.getContext("2d");
      context.fillStyle = "#fff";
      context.fillRect(0, 0, canvas.width, canvas.height);
      context.drawImage(image, 0, 0, canvas.width, canvas.height);
      return await new Promise((resolve) => canvas.toBlob(resolve, "image/png"));
    } finally {
      URL.revokeObjectURL(url);
    }
  }

  // The current picture of a preview as a file: "svg" or "png".
  function exportBlob(el, format) {
    const svg = el && stateOf(el).svg;
    if (!svg) return Promise.reject(new Error("There is no picture to export yet."));
    if (format === "png") return pngBlob(svg);
    return Promise.resolve(new Blob([svgText(svg)], { type: "image/svg+xml" }));
  }

  document.addEventListener("click", (event) => {
    const button = event.target.closest("[data-shinydag-export]");
    if (!button) return;
    event.preventDefault();
    const format = button.dataset.shinydagExport;
    exportBlob(document.getElementById(button.dataset.target), format).then(
      (blob) => save(blob, (button.dataset.filename || "DAG") + "." + format),
      () => {}
    );
  });

  // ---- Shiny output binding -----------------------------------------------

  const binding = new Shiny.OutputBinding();
  Object.assign(binding, {
    find: (scope) => $(scope).find(".shinydag-tikz"),
    renderValue: (el, data) => update(el, data),
  });
  Shiny.outputBindings.register(binding, "shinydag.tikz");

  window.ShinyDAG = Object.assign(window.ShinyDAG || {}, { preview: { update, exportBlob } });
})();
