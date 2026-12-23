// Small page behaviours: autosave to the browser, and copy-to-clipboard.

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
