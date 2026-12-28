(function () {
  "use strict";
  var browsePositions = new Map();
  function fileInput(target) {
    if (!target || !target.closest) return null;
    if (target.matches("input[type=file]")) return target;
    var browse = target.closest(".btn-file");
    return browse && browse.querySelector("input[type=file]");
  }
  function rememberBrowse(input) {
    var root = input && input.closest(".metlip-stitching");
    if (!root) return;
    var parents = [];
    for (var parent = input.parentElement; parent; parent = parent.parentElement)
      parents.push({ element: parent, top: parent.scrollTop, left: parent.scrollLeft });
    browsePositions.set(root.id, { root: root, input: input, top: window.scrollY, left: window.scrollX, parents: parents });
  }
  function restoreBrowse() {
    browsePositions.forEach(function (position, id) {
      window.requestAnimationFrame(function () {
        if (browsePositions.get(id) !== position || position.root.isConnected === false) return;
        position.parents.forEach(function (parent) {
          parent.element.scrollTop = parent.top;
          parent.element.scrollLeft = parent.left;
        });
        window.scrollTo({ top: position.top, left: position.left, behavior: "auto" });
      });
    });
  }
  function scrollToTop(root) {
    if (!root || browsePositions.has(root.id)) return;
    window.requestAnimationFrame(function () {
      if (browsePositions.has(root.id)) return;
      var heading = root.querySelector(".stitch-stage-card");
      if (heading) heading.focus({ preventScroll: true });
      root.scrollIntoView({ block: "start", behavior: "auto" });
      window.scrollTo({ top: 0, left: 0, behavior: "auto" });
    });
  }
  document.addEventListener("click", function (event) {
    var download = event.target.closest && event.target.closest(".stitch-report-download");
    var reportRoot = download && download.closest(".metlip-stitching");
    var thinking = reportRoot && reportRoot.querySelector(".stitch-report-thinking");
    if (thinking) thinking.hidden = false;
    var input = fileInput(event.target);
    var root = input && input.closest(".metlip-stitching");
    if (root) {
      var saved = browsePositions.get(root.id);
      if (!saved || saved.input !== input) rememberBrowse(input);
    } else browsePositions.clear();
    var assess = event.target.closest && event.target.closest(".stitch-assess-scroll");
    if (assess) scrollToTop(assess.closest(".metlip-stitching"));
  }, true);
  document.addEventListener("change", function (event) {
    var input = fileInput(event.target);
    var root = input && input.closest(".metlip-stitching");
    if (!root) return;
    if (!browsePositions.has(root.id)) rememberBrowse(input);
    restoreBrowse();
  }, true);
  // Keep the position through upload/render flushes, but let deliberate user
  // scrolling and subsequent actions take precedence over preservation.
  ["wheel", "touchstart"].forEach(function (type) {
    document.addEventListener(type, function () { browsePositions.clear(); }, { passive: true });
  });
  document.addEventListener("pointerdown", function (event) {
    var input = fileInput(event.target);
    if (input && input.closest(".metlip-stitching")) rememberBrowse(input);
    else browsePositions.clear();
  }, true);
  document.addEventListener("keydown", function (event) {
    if (["ArrowDown", "ArrowUp", "PageDown", "PageUp", "Home", "End", " ", "Tab"].indexOf(event.key) !== -1)
      browsePositions.clear();
  });
  window.addEventListener("focus", restoreBrowse);
  jQuery(document).on("shiny:idle.metlipStitching", restoreBrowse);
  Shiny.addCustomMessageHandler("metlip-stitching-report-ready", function (message) {
    var thinking = document.getElementById(message.id);
    if (thinking) thinking.hidden = true;
  });
  Shiny.addCustomMessageHandler("metlip-stitching-scroll", function (message) {
    // A real review/confirm click already cleared preservation above. Ignore
    // a late response from an earlier action if the user has since browsed.
    scrollToTop(document.getElementById(message.container));
  });
})();
