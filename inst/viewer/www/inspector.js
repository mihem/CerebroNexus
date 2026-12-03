// Inspector columns beside a page's plot (cerebroInspectorLayout in
// shiny_UI.R). Every [data-cn-inspector="<id>"] on the page is handled here:
// collapsed by default, its toggle opens it for the rest of the browser
// session (sessionStorage "cerebro.inspector.<id>") and tells the server
// through the input "<id>_open". Opening and closing slide the plot like the
// sidebar does (window.cerebroSlide in motion.js, 'cerebro:sidebar-move'), so
// the canvas follows cheaply and resizes once when the slide has landed.
// Card collapse is kept here, per inspector and card, across the server
// re-rendering the cards. A button carrying data-input and data-value inside
// an inspector sends that value to that input (the gene chips).
(function () {
  "use strict";
  if (window.cerebroInspector) return;
  window.cerebroInspector = true;

  var PANEL = "[data-cn-inspector]";
  var collapsedCards = {};
  var endTimer = 0;
  var moving = false;

  function panelId(panel) {
    return panel.getAttribute("data-cn-inspector");
  }
  function splitOf(panel) {
    return panel.closest(".cn-insp-split");
  }
  function panels() {
    return document.querySelectorAll(PANEL);
  }
  function storageKey(panel) {
    return "cerebro.inspector." + panelId(panel);
  }
  function remember(panel, open) {
    try {
      window.sessionStorage.setItem(storageKey(panel), open ? "open" : "closed");
    } catch (e) { /* storage blocked: the panel just starts collapsed */ }
  }
  function remembered(panel) {
    try {
      return window.sessionStorage.getItem(storageKey(panel)) === "open";
    } catch (e) {
      return false;
    }
  }
  function matches(query) {
    return !!(window.matchMedia && window.matchMedia(query).matches);
  }
  function send(name, value) {
    if (window.Shiny && typeof window.Shiny.setInputValue === "function") {
      window.Shiny.setInputValue(name, value, { priority: "event" });
    }
  }
  function isOpen(panel) {
    var split = splitOf(panel);
    return !!(split && split.classList.contains("is-open"));
  }
  // motion.js's counted slide: the sidebar and an inspector moving at once
  // announce one start and one end.
  function slide() {
    return window.cerebroSlide || { start: function () {}, end: function () {} };
  }
  function slideEnd() {
    window.clearTimeout(endTimer);
    endTimer = 0;
    if (!moving) return;
    moving = false;
    slide().end();
  }
  function slideStart() {
    if (!moving) {
      moving = true;
      slide().start();
    }
    window.clearTimeout(endTimer);
    // transitionend can be missed (a tab in the background): the slide is
    // over after its duration in any case.
    endTimer = window.setTimeout(slideEnd, 450);
  }

  function setOpen(panel, open, instant) {
    var split = splitOf(panel);
    if (!split) return;
    var toggle = panel.querySelector(".cn-insp-toggle");
    var body = panel.querySelector(".cn-insp-body");
    var title = panel.getAttribute("data-title") || "inspector";
    if (split.classList.contains("is-open") !== open) {
      // Beside the plot and in view: the plot narrows or widens with a slide.
      var slides = !instant && split.offsetParent !== null &&
        !matches("(prefers-reduced-motion: reduce)") && !matches("(max-width: 991px)");
      if (slides) slideStart();
      split.classList.toggle("is-open", open);
    }
    if (toggle) {
      var label = (open ? "Hide " : "Show ") + title;
      toggle.setAttribute("aria-expanded", open ? "true" : "false");
      toggle.setAttribute("aria-label", label);
      toggle.title = label;
    }
    if (body) {
      if (open) body.removeAttribute("inert");
      else body.setAttribute("inert", "");
    }
  }

  // Cards the user collapsed stay collapsed when the server sends new cards
  // (another gene, another grouping).
  function cardKey(card) {
    var panel = card.closest(PANEL);
    return (panel ? panelId(panel) : "") + "/" + card.getAttribute("data-card");
  }
  function applyCard(card) {
    var collapsed = !!collapsedCards[cardKey(card)];
    card.classList.toggle("is-collapsed", collapsed);
    var head = card.querySelector(".cn-insp-card-head");
    if (head) head.setAttribute("aria-expanded", collapsed ? "false" : "true");
  }
  function applyCards(scope) {
    var cards = scope.querySelectorAll(".cn-insp-card[data-card]");
    for (var i = 0; i < cards.length; i++) applyCard(cards[i]);
  }

  document.addEventListener("click", function (event) {
    var target = event.target;
    if (!target || typeof target.closest !== "function") return;
    var panel = target.closest(PANEL);
    if (!panel) return;
    var toggle = target.closest(".cn-insp-toggle");
    if (toggle) {
      var open = !isOpen(panel);
      watch(panel);
      align(panel);
      setOpen(panel, open, false);
      remember(panel, open);
      send(panelId(panel) + "_open", open);
      return;
    }
    var head = target.closest(".cn-insp-card-head");
    if (head) {
      var card = head.closest(".cn-insp-card[data-card]");
      if (!card) return;
      collapsedCards[cardKey(card)] = !card.classList.contains("is-collapsed");
      applyCard(card);
      return;
    }
    var chip = target.closest("button[data-input][data-value]");
    if (chip && !chip.disabled && !chip.classList.contains("is-active")) {
      var name = chip.getAttribute("data-input");
      var chips = chip.parentNode.querySelectorAll("button[data-input]");
      for (var i = 0; i < chips.length; i++) {
        if (chips[i].getAttribute("data-input") !== name) continue;
        var active = chips[i] === chip;
        chips[i].classList.toggle("is-active", active);
        if (!chips[i].disabled) chips[i].setAttribute("aria-pressed", active ? "true" : "false");
      }
      send(name, chip.getAttribute("data-value"));
    }
  });

  document.addEventListener("transitionend", function (event) {
    var target = event.target;
    if (event.propertyName === "width" && target && typeof target.matches === "function" &&
        target.matches(PANEL)) {
      slideEnd();
    }
  });

  function watch(panel) {
    var body = panel.querySelector(".cn-insp-body");
    if (!body || body.dataset.inspectorObserved) return;
    body.dataset.inspectorObserved = "true";
    // Runs before the new cards are painted, so a collapsed card never
    // flashes open.
    new MutationObserver(function () { applyCards(body); })
      .observe(body, { childList: true, subtree: true });
  }

  // The open column lines up with the plot's own card(s) rather than the whole
  // plot column, which also holds the legend row above them: its top and
  // bottom follow the outermost visible panes (custom.css reads the offsets).
  // The cards' container is marked .cn-insp-beside: it alone narrows for the
  // column, so what sits above the cards keeps its width.
  function align(panel) {
    var split = splitOf(panel);
    if (!split || split.offsetParent === null) return;
    var main = split.querySelector(".cn-insp-main");
    var top = Infinity, bottom = -Infinity;
    var beside = [];
    function span(nodes, container) {
      for (var i = 0; i < nodes.length; i++) {
        var rect = nodes[i].getBoundingClientRect();
        if (!rect.width || !rect.height) continue;
        top = Math.min(top, rect.top);
        bottom = Math.max(bottom, rect.bottom);
        var holder = container ? nodes[i].parentElement : nodes[i];
        if (holder && beside.indexOf(holder) < 0) beside.push(holder);
      }
    }
    if (main) {
      // A plot whose legend and panes share one card (.cn-plot-card): the card.
      span(main.querySelectorAll(".cn-plot-card"), false);
      if (!isFinite(top)) span(main.querySelectorAll(".cv-pane:not(.cv-hidden)"), true);
      // A sub-tab without a cell plot (Immune repertoire's figures): its
      // figure card, else the content of the tab shown, below its tab bar.
      if (!isFinite(top)) span(main.querySelectorAll(".cn-figure-card"), false);
      if (!isFinite(top)) span(main.querySelectorAll(".tab-content"), false);
      markBeside(main, beside, isOpen(panel));
    }
    var box = split.getBoundingClientRect();
    var ok = isFinite(top) && bottom - top > 120;
    panel.style.setProperty("--cn-insp-top", ok ? Math.max(0, top - box.top) + "px" : "0px");
    panel.style.setProperty("--cn-insp-bottom", ok ? Math.max(0, box.bottom - bottom) + "px" : "0px");
  }
  // A container newly marked while the column is open (another sub-tab shown)
  // takes its narrow width at once rather than sliding into it.
  function markBeside(main, beside, open) {
    var marked = main.querySelectorAll(".cn-insp-beside");
    for (var i = 0; i < marked.length; i++) {
      if (beside.indexOf(marked[i]) < 0) marked[i].classList.remove("cn-insp-beside");
    }
    for (var j = 0; j < beside.length; j++) {
      var el = beside[j];
      if (el.classList.contains("cn-insp-beside")) continue;
      if (open) {
        el.style.transition = "none";
        el.classList.add("cn-insp-beside");
        void el.offsetWidth;
        el.style.transition = "";
      } else {
        el.classList.add("cn-insp-beside");
      }
    }
  }
  function alignAll() {
    var all = panels();
    for (var i = 0; i < all.length; i++) align(all[i]);
  }
  var alignFrame = 0;
  function alignSoon() {
    if (alignFrame) return;
    alignFrame = window.requestAnimationFrame(function () {
      alignFrame = 0;
      alignAll();
    });
  }
  function observeMain(panel) {
    var split = splitOf(panel);
    var main = split && split.querySelector(".cn-insp-main");
    if (!main || main.dataset.inspectorAligned || !window.ResizeObserver) return;
    main.dataset.inspectorAligned = "true";
    // Panes come and go (Linked views lays them out, a page is shown):
    // their own size changes are what move the edges.
    var resize = new ResizeObserver(alignSoon);
    resize.observe(main);
    var track = function () {
      var panes = main.querySelectorAll(".cv-pane");
      for (var i = 0; i < panes.length; i++) resize.observe(panes[i]);
    };
    track();
    new MutationObserver(function () { track(); alignSoon(); })
      .observe(main, { childList: true, subtree: true, attributes: true, attributeFilter: ["class"] });
  }
  window.addEventListener("resize", alignSoon);
  if (window.jQuery) {
    window.jQuery(document).on("shown.bs.tab shiny:value", alignSoon);
    // A slide on the page just left ends now: the page opened lays itself out
    // at once instead of waiting for a column it cannot see.
    window.jQuery(document).on("shown.bs.tab", slideEnd);
  }

  // A new selection opens the page's inspector, whose Selection card reads it
  // and offers what to do next (selection-actions.js). Only when the column
  // sits beside the plot (wide windows), once per selection: closing it while
  // the selection lasts keeps it closed until the next one.
  var selectionCounts = {};
  var closedOnSelection = {};
  // Only an inspector with a Selection card of cells (data-selection-card,
  // cerebroInspectorLayout()); one that reads genes or motifs stays as it is.
  function activePanel() {
    var panel = document.querySelector(".tab-pane.active " + PANEL);
    return panel && panel.getAttribute("data-selection-card") !== "false" ? panel : null;
  }
  // `viewId`: the single view that reported (its host is
  // "<viewId>_cell_view_host"), or null for Linked views. A view reports
  // again when its page is left or Linked views loads; only a report from
  // the page on screen counts.
  function selectionChanged(count, viewId) {
    var panel = activePanel();
    if (!panel) return;
    var pane = panel.closest(".tab-pane");
    if (viewId) {
      var host = document.getElementById(viewId + "_cell_view_host");
      if (!host || !pane || !pane.contains(host)) return;
    } else if (!pane || !pane.querySelector(".linked-views-page, #cv-selbar")) {
      return;
    }
    var id = panelId(panel);
    var before = selectionCounts[id] || 0;
    selectionCounts[id] = count;
    if (!count) {
      closedOnSelection[id] = false;
      return;
    }
    if (before || closedOnSelection[id] || isOpen(panel)) return;
    if (matches("(max-width: 991px)")) return;
    watch(panel);
    align(panel);
    setOpen(panel, true, false);
    send(id + "_open", true);
  }
  window.addEventListener("cerebro:specialist-state", function (event) {
    var detail = event.detail || {};
    if (!detail.viewId) return;
    selectionChanged(Number(detail.selectedCells) || 0, String(detail.viewId));
  });
  window.addEventListener("cerebro:linkedviews-selection", function (event) {
    var detail = event.detail || {};
    selectionChanged(Number(detail.selectedCells) || 0, null);
  });
  document.addEventListener("click", function (event) {
    var toggle = event.target && event.target.closest && event.target.closest(".cn-insp-toggle");
    var panel = toggle && toggle.closest(PANEL);
    if (!panel) return;
    var id = panelId(panel);
    if (selectionCounts[id] && !isOpen(panel)) closedOnSelection[id] = true;
  });

  function init() {
    var all = panels();
    for (var i = 0; i < all.length; i++) {
      observeMain(all[i]);
      align(all[i]);
      watch(all[i]);
      if (remembered(all[i])) setOpen(all[i], true, true);
    }
  }
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }

  // A panel restored open asks the server for its body once connected.
  function connected() {
    var all = panels();
    for (var i = 0; i < all.length; i++) {
      if (isOpen(all[i])) send(panelId(all[i]) + "_open", true);
    }
  }
  if (window.jQuery) {
    window.jQuery(document).on("shiny:connected", connected);
  }
  if (window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected &&
      window.Shiny.shinyapp.isConnected()) {
    connected();
  }
}());
