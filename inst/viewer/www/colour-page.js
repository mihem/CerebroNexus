// Colour management: a strip at the top of each group's card shows the whole
// palette at once (levels of near colours stand out side by side), and
// follows the pickers as colours change. A long group scrolls inside its card
// (custom.css), so a picker's panel is placed against the screen instead of
// inside the card, where the scroll box would cut it off.
(function () {
  "use strict";
  var ROOT = "#color_assignments_UI";

  function colourOf(input) {
    var value = input.value || input.getAttribute("data-init-value") || "";
    return /^#[0-9a-f]{3,8}$/i.test(value) ? value : null;
  }
  function labelOf(input) {
    var group = input.closest(".form-group");
    var label = group && group.querySelector("label");
    return label ? label.textContent : "";
  }
  function strip(box) {
    var body = box.querySelector(".box-body");
    if (!body) return;
    var inputs = body.querySelectorAll("input[data-init-value], input.shiny-colour-input");
    var bar = box.querySelector(".cerebro-colour-strip");
    if (!bar) {
      bar = document.createElement("div");
      bar.className = "cerebro-colour-strip";
      bar.setAttribute("aria-hidden", "true");
      body.parentNode.insertBefore(bar, body);
    }
    var html = "";
    Array.prototype.forEach.call(inputs, function (input) {
      var colour = colourOf(input);
      if (!colour) return;
      html += '<i style="background:' + colour + '" title="' +
        labelOf(input).replace(/[&<>"]/g, function (c) {
          return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c];
        }) + " " + colour + '"></i>';
    });
    bar.innerHTML = html;
  }
  function stripAll() {
    var root = document.querySelector(ROOT);
    if (!root) return;
    Array.prototype.forEach.call(root.querySelectorAll(".box"), strip);
  }

  // The panel against the screen, below the field or above when there is no
  // room; closed when its card scrolls away from it.
  function place(input) {
    var holder = input.closest(".colourpicker");
    var panel = holder && holder.querySelector(".colourpicker-panel");
    if (!panel) return;
    var rect = input.getBoundingClientRect();
    panel.style.position = "fixed";
    var height = panel.offsetHeight || 180;
    var below = rect.bottom + 4;
    var top = below + height > window.innerHeight - 8 ? rect.top - height - 4 : below;
    panel.style.top = Math.max(8, top) + "px";
    panel.style.left = Math.max(8, Math.min(rect.left,
      window.innerWidth - (panel.offsetWidth || 200) - 8)) + "px";
  }

  function start() {
    if (!window.jQuery) return;
    var $ = window.jQuery;
    $(document).on("shiny:value.cerebroColourPage", function (event) {
      if (event.name !== "color_assignments_UI") return;
      window.setTimeout(stripAll, 0);
    });
    $(document).on("change.cerebroColourPage input.cerebroColourPage",
      ROOT + " input", function () {
        var box = this.closest(".box");
        if (box) strip(box);
      });
    $(document).on("focus.cerebroColourPage mousedown.cerebroColourPage",
      ROOT + " .colourpicker-input", function () {
        var input = this;
        window.requestAnimationFrame(function () { place(input); });
      });
    document.addEventListener("scroll", function (event) {
      var target = event.target;
      if (!target.closest || !target.closest(ROOT + " .box-body")) return;
      var active = document.activeElement;
      if (active && target.contains(active) &&
          active.classList.contains("colourpicker-input")) active.blur();
    }, true);
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
}());

// The filter in Colour management's bar: a level shows while its name or
// its colour contains what was typed; a group with none left is hidden.
(function () {
  'use strict';
  function apply() {
    var field = document.getElementById('cn-colour-filter');
    var root = document.getElementById('color_assignments_UI');
    if (!field || !root) return;
    var query = field.value.trim().toLowerCase();
    var boxes = root.querySelectorAll('.box');
    Array.prototype.forEach.call(boxes, function (box) {
      var title = (box.querySelector('.box-title') || {}).textContent || '';
      var groupHit = query && title.toLowerCase().indexOf(query) >= 0;
      var shown = 0;
      Array.prototype.forEach.call(box.querySelectorAll('.form-group'), function (row) {
        var label = (row.querySelector('label') || {}).textContent || '';
        var input = row.querySelector('input');
        var colour = input ? String(input.value || '') : '';
        var hit = !query || groupHit ||
          label.toLowerCase().indexOf(query) >= 0 ||
          colour.toLowerCase().indexOf(query.replace(/^#/, '')) >= 0;
        row.style.display = hit ? '' : 'none';
        if (hit) shown++;
      });
      var column = box.closest('[class*="col-"]') || box;
      column.style.display = shown ? '' : 'none';
    });
  }
  document.addEventListener('input', function (event) {
    if (event.target && event.target.id === 'cn-colour-filter') apply();
  });
  if (window.jQuery) {
    window.jQuery(document).on('shiny:value', function (event) {
      if (event.target && event.target.id === 'color_assignments_UI') window.setTimeout(apply, 0);
    });
  }
})();
