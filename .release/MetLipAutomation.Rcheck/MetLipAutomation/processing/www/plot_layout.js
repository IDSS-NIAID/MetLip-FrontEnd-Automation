/* Remember only visible plot geometry, independently for every module instance. */
(function () {
  "use strict";
  var states = new WeakMap(), observed = new WeakSet(), pending = false;
  function measure() {
    pending = false;
    document.querySelectorAll(".metlip-processing").forEach(function (root) {
      var state = states.get(root);
      if (!state) { state = {plots: {}, seen: {}, sequence: 0}; states.set(root, state); }
      var changed = false;
      root.querySelectorAll("[data-export-plot]").forEach(function (plot) {
        if (observer && !observed.has(plot)) { observer.observe(plot); observed.add(plot); }
        var rect = plot.getBoundingClientRect(), img = plot.querySelector("img");
        if (!plot.getClientRects().length || rect.width <= 0 || rect.height <= 0 || !img ||
            plot.classList.contains("recalculating") || plot.classList.contains("shiny-output-error")) {
          delete state.seen[plot.id];
          return;
        }
        var key = plot.getAttribute("data-export-plot"), row = plot.closest(".metlip-figure-row");
        var slot = row && row.querySelector(".metlip-legend-slot");
        var legend = slot && slot.getBoundingClientRect();
        var right = row && getComputedStyle(row).flexDirection === "row" && legend && legend.width > 0;
        var value = {width: Math.round(rect.width), height: Math.round(rect.height),
          container_width: Math.round(row ? row.getBoundingClientRect().width : rect.width),
          legend_position: right ? "right" : "bottom", legend_width: right ? Math.round(legend.width) : 0};
        var signature = key + JSON.stringify(value);
        if (state.seen[plot.id] === signature) return;
        state.seen[plot.id] = signature;
        value.sequence = ++state.sequence;
        state.plots[key] = value;
        changed = true;
      });
      if (changed && window.Shiny && Shiny.setInputValue)
        Shiny.setInputValue(root.getAttribute("data-metlip-prefix") + "plot_geometry", state.plots);
    });
  }
  function schedule() {
    if (!pending) { pending = true; window.requestAnimationFrame(measure); }
  }
  var observer = typeof ResizeObserver === "function" ? new ResizeObserver(schedule) : null;
  $(document).on("shiny:connected.metlipLayout shiny:bound.metlipLayout shown.bs.tab.metlipLayout shiny:value.metlipLayout", schedule);
  window.addEventListener("resize", schedule);
  $(schedule);
})();
