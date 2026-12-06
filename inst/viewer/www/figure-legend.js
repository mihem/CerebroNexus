// The legend of a figure card (.cn-figure-card) drawn above the card, as the
// cell view draws its legend above its panes (cell_views.js, .cv-legend),
// instead of inside the plot on its right. Every [data-figure-legend] slot
// shows the legend of the figure in the card that follows it: a chart of
// cerebro-charts.js (its own .cc-legend, hidden in the card) or a plotly
// figure (its legend switched off). A click on an entry hides or shows that
// series in the figure, as the figure's own legend did.
(function () {
  "use strict";
  if (window.cerebroFigureLegend) return;
  window.cerebroFigureLegend = true;

  var SLOT = "[data-figure-legend]";
  // More entries than this: the first three and "Show more" (as the cell
  // view's legend, cell_views.js LEGEND_LONG).
  var LONG_COUNT = 30;
  var frame = 0;

  function esc(text) {
    return String(text == null ? "" : text).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  }
  function cardOf(slot) {
    var next = slot.nextElementSibling;
    return next && next.classList.contains("cn-figure-card") ? next : null;
  }

  // Entries of a cerebro-charts legend: its buttons, which stay in the chart
  // (hidden) so that a click on them still toggles the series.
  function chartEntries(card) {
    var legend = card.querySelector(".cc-legend");
    if (!legend) return null;
    var title = legend.querySelector(".cc-legend-title");
    var items = Array.prototype.map.call(
      legend.querySelectorAll(".cc-legend-item[data-series]"),
      function (item) {
        var swatch = item.querySelector(".cc-legend-swatch");
        return {
          key: "c" + item.getAttribute("data-series"),
          label: item.textContent.trim(),
          color: swatch ? swatch.style.background : "",
          off: item.classList.contains("is-hidden"),
          toggle: function () { item.click(); }
        };
      }
    );
    return { title: title ? title.textContent.trim() : "", items: items };
  }

  function traceColor(trace) {
    var marker = trace.marker || {}, line = trace.line || {};
    var color = typeof marker.color === "string" ? marker.color
      : typeof line.color === "string" ? line.color
      : typeof trace.fillcolor === "string" ? trace.fillcolor : "";
    return color;
  }

  // Entries of a plotly figure: one per legend group of the traces it would
  // list, its own legend switched off.
  function plotlyEntries(card) {
    var gd = card.querySelector(".js-plotly-plot");
    if (!gd || !gd.data || !window.Plotly) return null;
    var layout = gd.layout || {};
    if (gd.dataset.cnFigureLegend !== "own" && layout.showlegend === false &&
        !gd.dataset.cnFigureLegend) {
      gd.dataset.cnFigureLegend = "own";   // the figure shows no legend of its own
    }
    if (gd.dataset.cnFigureLegend === "own") return null;
    var groups = {}, items = [];
    gd.data.forEach(function (trace, i) {
      if (trace.showlegend === false || !trace.name) return;
      var key = trace.legendgroup || trace.name;
      if (!groups[key]) {
        groups[key] = { key: "p" + key, label: trace.name, color: traceColor(trace), traces: [] };
        items.push(groups[key]);
      }
      groups[key].traces.push(i);
    });
    items.forEach(function (item) {
      item.off = item.traces.every(function (i) { return gd.data[i].visible === "legendonly"; });
      item.toggle = function () {
        window.Plotly.restyle(gd, { visible: item.off ? true : "legendonly" }, item.traces);
      };
    });
    if (layout.showlegend !== false && items.length) {
      gd.dataset.cnFigureLegend = "moved";
      window.Plotly.relayout(gd, { showlegend: false });
    }
    var title = layout.legend && layout.legend.title &&
      (layout.legend.title.text || layout.legend.title);
    return { title: typeof title === "string" ? title : "", items: items };
  }

  function render(slot) {
    var card = cardOf(slot);
    if (!card) return;
    var entries = chartEntries(card) || plotlyEntries(card);
    var items = entries ? entries.items : [];
    var html = items.length
      ? (entries.title ? '<span class="cn-lg-title">' + esc(entries.title) + "</span>" : "") +
        items.map(function (item, i) {
          return '<button type="button" class="cn-lg' + (item.off ? " off" : "") +
            '" data-entry="' + i + '" aria-pressed="' + (item.off ? "false" : "true") + '">' +
            '<span class="cn-dot" style="background:' + esc(item.color || "#aeb5bb") + '"></span>' +
            esc(item.label) + "</button>";
        }).join("")
      : "";
    slot._entries = items;
    var key = html + (slot._open ? "\u0001open" : "");
    if (slot._key === key) return;
    slot._key = key;
    slot.classList.remove("cn-figure-legend-long", "cn-figure-legend-open");
    slot.innerHTML = html;
    slot.hidden = !items.length;
    // A sub-tab not shown cannot be measured: measure again once it is.
    if (!slot.getClientRects().length) slot._key = null;
    // A legend of many entries shows the first three; its button opens the
    // rest, which scroll when very many (as the cell view's legend does).
    if (items.length > LONG_COUNT) {
      slot.classList.add("cn-figure-legend-long");
      slot.classList.toggle("cn-figure-legend-open", !!slot._open);
      var more = document.createElement("button");
      more.type = "button";
      more.className = "cn-figure-legend-more";
      more.textContent = slot._open ? "Show less" : "Show more";
      more.title = slot._open ? "Show the first three" : "Show all " + items.length;
      more.setAttribute("aria-expanded", slot._open ? "true" : "false");
      slot.appendChild(more);
    }
  }

  function renderAll() {
    frame = 0;
    var slots = document.querySelectorAll(SLOT);
    for (var i = 0; i < slots.length; i++) render(slots[i]);
  }
  function soon() {
    if (!frame) frame = window.requestAnimationFrame(renderAll);
  }

  document.addEventListener("click", function (event) {
    var more = event.target && event.target.closest && event.target.closest(".cn-figure-legend-more");
    if (more) {
      var owner = more.closest(SLOT);
      owner._open = !owner._open;
      render(owner);
      return;
    }
    var button = event.target && event.target.closest && event.target.closest(".cn-lg[data-entry]");
    if (!button) return;
    var slot = button.closest(SLOT);
    var item = slot && slot._entries && slot._entries[Number(button.getAttribute("data-entry"))];
    if (item) {
      item.toggle();
      soon();
    }
  });

  // A figure drawn, redrawn or toggled changes its card's markup; a plotly
  // figure also reports each redraw.
  function start() {
    new MutationObserver(function (records) {
      for (var i = 0; i < records.length; i++) {
        var target = records[i].target;
        if (target.closest && target.closest(".cn-figure-card")) { soon(); return; }
      }
    }).observe(document.body, { childList: true, subtree: true, attributes: true, attributeFilter: ["class"] });
    if (window.jQuery) {
      window.jQuery(document).on("plotly_afterplot plotly_restyle shiny:value shown.bs.tab", soon);
    }
    soon();
  }
  if (document.body) start();
  else document.addEventListener("DOMContentLoaded", start);
}());
