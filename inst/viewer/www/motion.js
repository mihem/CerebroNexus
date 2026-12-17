// Controls that come and go. A choice that brings up other controls (a second
// dropdown, a subgroup filter, a slider) re-renders a uiOutput: Shiny swaps
// its content at once, so the page below jumps by the new height and the new
// controls pop in. Here the area eases to its new height and its content
// fades in. Only areas of controls take part: plots, tables and panels size
// themselves (fill_height.js, cell_views.js) and are left alone. Nothing runs
// while a page is still loading, during a dataset switch, or with reduced
// motion; a re-render that changes nothing does not animate.
(function () {
  "use strict";
  if (!window.jQuery) return;
  // The motion tokens of custom.css (:root): base 260 ms, slow 380 ms.
  var EASE = "cubic-bezier(.16, 1, .3, 1)";          // --ease-out: arriving
  var MOVE = "cubic-bezier(.32, .72, 0, 1)";         // --ease-standard: moving
  var BASE = 260;
  var HEAVY = "canvas, img, .html-widget, .dataTables_wrapper, " +
    ".shiny-plot-output, .shiny-image-output, .cv-panes, .plotly";
  var CONTROL = ".form-group, .shiny-input-container, .selectize-control, " +
    "select, input, .btn";
  var pending = typeof WeakMap === "function" ? new WeakMap() : null;

  function reducedMotion() {
    return !!(window.matchMedia &&
      window.matchMedia("(prefers-reduced-motion: reduce)").matches);
  }
  function quiet(el) {
    if (reducedMotion() || typeof el.animate !== "function") return true;
    if (document.documentElement.classList.contains("cerebro-starting")) return true;
    if (document.body.classList.contains("cerebro-dataset-is-loading")) return true;
    if (!el.getClientRects().length && !el.firstElementChild) return true;
    var page = el.closest('.tab-pane[id^="shiny-tab-"]');
    var lifecycle = window.CerebroPageLifecycle;
    return !!(page && lifecycle && lifecycle.isSettled && !lifecycle.isSettled(page));
  }
  function controlArea(el) {
    if (el.closest(".cv-panes, .dataTables_wrapper, .modal")) return false;
    if (el.querySelector(HEAVY)) return false;
    return !!el.querySelector(CONTROL);
  }
  function settle(el, before) {
    if (!el.isConnected || el.innerHTML === before.html) return;
    if (!controlArea(el)) return;
    if (getComputedStyle(el).display === "contents") {
      Array.prototype.forEach.call(el.children, function (child) {
        if (typeof child.animate !== "function") return;
        child.animate([
          { opacity: 0, transform: "translateY(4px)" },
          { opacity: 1, transform: "none" }
        ], { duration: BASE, easing: EASE });
      });
      return;
    }
    var height = el.offsetHeight;
    el.animate([
      { opacity: 0, transform: "translateY(4px)" },
      { opacity: 1, transform: "none" }
    ], { duration: BASE, easing: EASE });
    if (Math.abs(height - before.height) < 2) return;
    var overflow = el.style.overflow;
    el.style.overflow = "hidden";
    var grow = el.animate([
      { height: before.height + "px" },
      { height: height + "px" }
    ], { duration: BASE, easing: MOVE });
    grow.onfinish = grow.oncancel = function () { el.style.overflow = overflow; };
  }

  window.jQuery(document).on("shiny:value.cerebroMotion", function (event) {
    var el = event.target;
    if (!pending || !el || !el.classList ||
        !el.classList.contains("shiny-html-output") || quiet(el)) return;
    // Only areas of controls before or after; measured before Shiny swaps
    // the content, which it does right after this event.
    if (el.querySelector(HEAVY)) return;
    pending.set(el, { height: el.offsetHeight, html: el.innerHTML });
    // Controls beside it that the new content pushes aside slide too.
    track(el);
    window.setTimeout(function () {
      var before = pending.get(el);
      pending.delete(el);
      if (before) settle(el, before);
    }, 0);
  });

  // A conditionalPanel that opens or closes (a choice that brings up another
  // dropdown, a slider or a switch): the controls beside it slide to their new
  // places instead of jumping (FLIP: measured before Shiny toggles the panel
  // on "show"/"hide", animated from there after "shown"/"hidden"), and the
  // panel's own controls fade in. Many panels are display: contents, so the
  // motion goes to their children.
  // A table moves as one block (its buttons and filters with it).
  var MOVABLE = ".dataTables_wrapper, .form-group, .shiny-input-container, .btn, " +
    ".cerebro-toolbar-actions";
  var HOSTS = ".cerebro-viz-primary, .cerebro-viz-toolbar, .box-body, " +
    ".cerebro-result-controls, form, .row";
  // The boxes a panel draws: through any display: contents wrappers.
  function boxes(el) {
    if (getComputedStyle(el).display !== "contents") {
      return el.getClientRects().length ? [el] : [];
    }
    var out = [];
    Array.prototype.forEach.call(el.children, function (child) {
      out.push.apply(out, boxes(child));
    });
    return out;
  }
  function movable(host) {
    return Array.prototype.filter.call(host.querySelectorAll(MOVABLE), function (node) {
      return !node.parentElement.closest(MOVABLE) && node.getClientRects().length > 0;
    }).slice(0, 80);
  }
  // Shiny opens and closes every affected panel in one pass (one panel hides,
  // another shows): measure once before the first toggle, animate once after
  // the last, so nothing moves twice.
  var batch = null;
  function remember(event) {
    var el = event.currentTarget;
    if (event.target !== el || reducedMotion()) return;
    track(el);
  }
  function track(el) {
    var host = el.parentElement && el.parentElement.closest(HOSTS);
    if (!host) return;
    if (!batch) {
      batch = { hosts: [], rects: new Map(), opened: [] };
      window.setTimeout(flush, 0);
    }
    if (batch.hosts.indexOf(host) >= 0) return;
    batch.hosts.push(host);
    movable(host).forEach(function (node) {
      batch.rects.set(node, node.getBoundingClientRect());
    });
  }
  function opened(event) {
    var el = event.currentTarget;
    if (event.target !== el || !batch || event.type !== "shown") return;
    batch.opened.push(el);
  }
  function flush() {
    var current = batch;
    batch = null;
    if (!current || reducedMotion() ||
        document.documentElement.classList.contains("cerebro-starting") ||
        document.body.classList.contains("cerebro-dataset-is-loading")) return;
    var fresh = [];
    current.opened.forEach(function (el) { fresh.push.apply(fresh, boxes(el)); });
    current.rects.forEach(function (rect, node) {
      if (!node.isConnected || typeof node.animate !== "function") return;
      if (fresh.some(function (box) { return box.contains(node); })) return;
      var now = node.getBoundingClientRect();
      if (!now.width && !now.height) return;
      var dx = rect.left - now.left, dy = rect.top - now.top;
      if (Math.abs(dx) < 1 && Math.abs(dy) < 1) return;
      node.animate([
        { transform: "translate(" + dx + "px, " + dy + "px)" },
        { transform: "none" }
      ], { duration: BASE, easing: MOVE });
    });
    fresh.forEach(function (box) {
      if (typeof box.animate !== "function") return;
      box.animate([
        { opacity: 0, transform: "translateY(4px)" },
        { opacity: 1, transform: "none" }
      ], { duration: BASE, delay: 40, easing: EASE, fill: "backwards" });
    });
  }
  window.jQuery(document)
    .on("show.cerebroMotion hide.cerebroMotion", ".shiny-panel-conditional", remember)
    .on("shown.cerebroMotion", ".shiny-panel-conditional", opened);
}());

// The sidebar opening or closing. The sidebar and the content beside it slide
// on the same curve (custom.css); this marks the slide on <html> as
// cerebro-sidebar-moving and announces its start and end, so that the plots
// can follow it cheaply (cell_views.js) and draw again only when it has landed.
// Desktop widths only: on a phone the sidebar covers the content.
(function () {
  "use strict";
  var root = document.documentElement;
  var endTimer = 0, collapsed = null, moving = false;

  // Shared by everything that slides the plots sideways (the sidebar here, the
  // inspector column in inspector.js): counted, so two slides
  // that overlap announce one start and one end.
  var slides = 0;
  window.cerebroSlide = {
    start: function () {
      if (slides++ === 0) {
        root.classList.add("cerebro-sidebar-moving");
        announce("start");
      }
    },
    end: function () {
      if (slides <= 0) return;
      if (--slides === 0) {
        root.classList.remove("cerebro-sidebar-moving");
        announce("end");
      }
    }
  };

  function slowMs() {
    var value = getComputedStyle(root).getPropertyValue("--motion-slow").trim();
    var ms = parseFloat(value) * (/ms$/.test(value) ? 1 : 1000);
    return isFinite(ms) && ms > 0 ? ms : 380;
  }
  function announce(phase) {
    window.dispatchEvent(new CustomEvent("cerebro:sidebar-move", { detail: { phase: phase } }));
  }
  function finish() {
    window.clearTimeout(endTimer);
    endTimer = 0;
    if (!moving) return;
    moving = false;
    window.cerebroSlide.end();
  }
  function start() {
    if (window.innerWidth < 768) return;
    if (!moving) {
      moving = true;
      window.cerebroSlide.start();
    }
    window.clearTimeout(endTimer);
    // transitionend can be missed (a tab in the background, reduced motion):
    // the slide is over after its duration in any case.
    endTimer = window.setTimeout(finish, slowMs() + 80);
  }
  function watch() {
    collapsed = document.body.classList.contains("sidebar-collapse");
    new MutationObserver(function () {
      var now = document.body.classList.contains("sidebar-collapse");
      if (now === collapsed) return;
      collapsed = now;
      start();
    }).observe(document.body, { attributes: true, attributeFilter: ["class"] });
    document.addEventListener("transitionend", function (event) {
      if (event.propertyName === "margin-left" &&
          event.target.classList && event.target.classList.contains("content-wrapper")) {
        finish();
      }
    });
  }
  if (document.body) watch();
  else document.addEventListener("DOMContentLoaded", watch);
}());

// jQuery animations (AdminLTE's collapsing boxes, Shiny's notification fades)
// on the same footing: the standard curve's long landing instead of jQuery's
// "swing", and a box opens or closes in --motion-slow, not in half a second.
(function () {
  "use strict";
  var $ = window.jQuery;
  if (!$ || !$.easing) return;
  $.easing.cerebroStandard = function (p) { return 1 - Math.pow(1 - p, 4); };
  $.easing._default = "cerebroStandard";
  function tune() {
    var lte = $.AdminLTE;
    if (!lte) return;
    if (lte.options) lte.options.animationSpeed = 380;
    if (lte.boxWidget) lte.boxWidget.animationSpeed = 380;
  }
  $(tune);
  window.setTimeout(tune, 0);
}());
