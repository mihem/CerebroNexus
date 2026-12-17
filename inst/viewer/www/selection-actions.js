// Next steps for a selection: the buttons under an inspector's Selection
// card (inspectorSelectionActions() in core/inspector_groups.R). Each takes
// the cells selected in the view the button names (data-view; none for
// Linked views) to another page, or saves their IDs.
(function () {
  "use strict";
  if (window.cerebroSelectionActions) return;
  window.cerebroSelectionActions = true;

  // Pages load their data when first opened: wait for what an action needs
  // instead of failing on a page that is still arriving.
  function waitFor(test, done, timeout) {
    var start = Date.now();
    (function tick() {
      var value = null;
      try { value = test(); } catch (e) { value = null; }
      if (value) { done(value); return; }
      if (Date.now() - start < (timeout || 30000)) window.setTimeout(tick, 150);
    }());
  }

  function openTab(tab) {
    if (document.querySelector("#shiny-tab-" + tab + ".active")) return;
    var link = document.querySelector('.sidebar-menu a[data-value="' + tab + '"]');
    if (link) link.click();
  }

  function cssString(value) {
    return window.CSS && CSS.escape ? CSS.escape(value) : String(value).replace(/["\\]/g, "\\$&");
  }

  // The IDs of the cells selected in a cell view, or in Linked views, handed
  // to `done`. Linked views without cell names of its own asks the server
  // for them ('cerebro_linked_selected_names').
  var namesWaiting = {};
  function withSelectedCells(view, done) {
    if (view) {
      var views = window.cerebroCellViews;
      var state = views && views.captureState(view);
      done(state && Array.isArray(state.cells) ? state.cells : []);
      return;
    }
    var linked = window.cerebroLinkedViewsState;
    var cells = [];
    try { cells = linked.capture().selection.cells || []; } catch (e) { cells = []; }
    var count = 0;
    try { count = linked.summary().selectedCells || 0; } catch (e) { count = 0; }
    if (cells.length || !count || !window.Shiny || !Shiny.setInputValue) {
      done(cells);
      return;
    }
    var nonce = String(Date.now()) + Math.random();
    namesWaiting[nonce] = done;
    Shiny.setInputValue("coordviews_selected_names_request", { nonce: nonce }, { priority: "event" });
  }
  function receiveNames(message) {
    var done = message && namesWaiting[message.nonce];
    if (!done) return;
    delete namesWaiting[message.nonce];
    var cells = message.cells;
    done(Array.isArray(cells) ? cells : cells == null ? [] : [cells]);
  }
  (function register() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler("cerebro_linked_selected_names", receiveNames);
    } else {
      window.setTimeout(register, 100);
    }
  }());

  // Marker genes, on the grouping the plot is coloured by when the results
  // have it, opened on the level most of the selection belongs to: the
  // page's subgroup selector (drawn after its rail) takes the level.
  function openMarkers(variable, level) {
    openTab("markerGenes");
    waitFor(function () {
      var select = document.getElementById("marker_genes_selected_table");
      return select && select.selectize;
    }, function (grouping) {
      var regroup = !!(variable && grouping.options[variable] && grouping.getValue() !== variable);
      if (regroup) grouping.setValue(variable);
      waitFor(function () {
        var rail = document.querySelector("#shiny-tab-markerGenes .cn-mk-rail");
        var select = document.getElementById("marker_genes_table_select_group_level");
        if (!rail || !select || !select.selectize) return null;
        if (regroup && rail.getAttribute("aria-label") !== "Subgroups of " + variable) return null;
        return select.selectize;
      }, function (subgroup) {
        if (level && subgroup.options[level] && subgroup.getValue() !== level) {
          subgroup.setValue(level);
        }
      }, 20000);
    }, 20000);
  }

  // Gene expression with the same cells selected, once its plot has its
  // data (a selection set earlier would meet the plot of the page left);
  // its zoom and hidden groups stay as they were.
  function openExpression(cells) {
    var views = window.cerebroCellViews;
    if (!views || !cells.length) return;
    var target = "expression_projection";
    openTab("geneExpression");
    waitFor(function () {
      return document.querySelector("#shiny-tab-geneExpression.active") &&
        views.captureState(target);
    }, function (current) {
      views.applyState(target, {
        selection: { cells: cells, geometry: null },
        view: current.view || {}
      });
    }, 30000);
  }

  function openLinked(cells, source) {
    var linked = window.cerebroLinkedViewsState;
    if (!linked || !cells.length) return;
    openTab("coordinated_views");
    waitFor(function () {
      return linked.ready() && linked.selectCells(cells, source);
    }, function () {}, 60000);
  }

  function download(cells) {
    if (!cells.length) return;
    var csv = "cell\n" + cells.map(function (cell) {
      var text = String(cell);
      return /[",\n]/.test(text) ? '"' + text.replace(/"/g, '""') + '"' : text;
    }).join("\n") + "\n";
    var url = URL.createObjectURL(new Blob([csv], { type: "text/csv" }));
    var link = document.createElement("a");
    link.href = url;
    link.download = "selected_cells_" + cells.length + ".csv";
    document.body.appendChild(link);
    link.click();
    link.remove();
    window.setTimeout(function () { URL.revokeObjectURL(url); }, 1000);
  }

  document.addEventListener("click", function (event) {
    var button = event.target.closest && event.target.closest("[data-selection-action]");
    if (!button) return;
    event.preventDefault();
    var view = button.getAttribute("data-view") || null;
    var action = button.getAttribute("data-selection-action");
    if (action === "markers") {
      openMarkers(button.getAttribute("data-group-var"), button.getAttribute("data-level"));
      return;
    }
    withSelectedCells(view, function (cells) {
      if (action === "expression") openExpression(cells);
      else if (action === "linked") openLinked(cells, "Selected on another page");
      else if (action === "download") download(cells);
    });
  });
}());
