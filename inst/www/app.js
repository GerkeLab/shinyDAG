// Page behaviours: how form edits reach R, autosave to the browser, and
// copy-to-clipboard.

(function () {
  "use strict";

  const AUTOSAVE_KEY = "shinydag.autosave";

  // Storage can be unavailable (private windows, blocked cookies); the app
  // then simply runs without autosave.
  function stored() {
    try {
      return window.localStorage.getItem(AUTOSAVE_KEY) || "";
    } catch (error) {
      return "";
    }
  }

  Shiny.addCustomMessageHandler("shinydag-autosave", (json) => {
    try {
      window.localStorage.setItem(AUTOSAVE_KEY, json);
    } catch (error) {
      // nothing to do
    }
  });

  $(document).one("shiny:sessioninitialized", () => {
    Shiny.setInputValue("autosave", stored(), { priority: "event" });
  });

  // ---- Inputs that mirror the DAG ------------------------------------------
  // R fills the inputs inside .shinydag-mirror from the DAG. Left alone, Shiny
  // sends every refill back as a changed value, and when R is busy a refill
  // made for one node can arrive after another node was selected and be
  // applied to it. So a refill is never sent back, and a change the user makes
  // is reported as an "edit" event that names the item the Style inputs showed.
  const isMirror = (el) => Boolean(el && el.closest && el.closest(".shinydag-mirror"));

  // Inputs being refilled right now. Shiny applies an update asynchronously
  // and several can overlap, so each input keeps its own count.
  const refilling = new Map();

  $(document).on("shiny:updateinput", (event) => {
    const el = event.target;
    if (!isMirror(el)) return;
    event.preventDefault();
    refilling.set(el, (refilling.get(el) || 0) + 1);
    let done;
    try {
      done = event.binding.receiveMessage(el, event.message);
    } finally {
      Promise.resolve(done)
        .catch(() => {})
        .then(() => {
          const left = refilling.get(el) - 1;
          if (left > 0) refilling.set(el, left);
          else refilling.delete(el);
        });
    }
  });

  $(document).on("shiny:inputchanged", (event) => {
    if (!isMirror(event.el)) return;
    event.preventDefault();
    if (refilling.has(event.el)) return;
    const shown = document.getElementById("inspector_item");
    Shiny.setInputValue(
      "edit",
      { name: event.name, value: event.value, item: shown ? shown.value : "", nonce: Math.random() },
      { priority: "event" }
    );
  });

  document.addEventListener("click", (event) => {
    const button = event.target.closest("[data-shinydag-copy]");
    if (!button) return;
    const source = document.getElementById(button.dataset.shinydagCopy);
    if (!source || !navigator.clipboard) return;
    navigator.clipboard.writeText(source.value).then(() => {
      const label = button.textContent;
      button.textContent = "Copied";
      setTimeout(() => (button.textContent = label), 1500);
    });
  });
})();
