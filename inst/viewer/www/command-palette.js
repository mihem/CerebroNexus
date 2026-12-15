// The command palette: Cmd+K (Ctrl+K) or the sidebar's search button opens a
// box that jumps to a page of the sidebar or opens a gene in Gene
// expression. Pages come from the sidebar as the data set shows it; gene
// names come from the server once per data set (core/command_palette.R).
(function () {
  "use strict";
  if (window.cerebroCommandPalette) return;

  var MAX_GENES = 8;
  var isMac = /Mac|iPhone|iPad/.test(navigator.platform || navigator.userAgent || "");
  var overlay = null;
  var input = null;
  var list = null;
  var items = [];
  var active = 0;
  var returnFocus = null;
  var genes = null;
  var genesDataset = null;
  var genesWaiting = false;

  function datasetKey() {
    var select = document.querySelector(".cerebro-dataset-switcher select");
    return select ? String(select.value || "") : "";
  }

  // Pages the data set has: the sidebar's items that are shown, each with
  // the label of the group it sits in.
  function pages() {
    var out = [];
    var group = "";
    var entries = document.querySelectorAll(".sidebar-menu > li");
    for (var i = 0; i < entries.length; i++) {
      var li = entries[i];
      if (li.classList.contains("cerebro-nav-header") || li.classList.contains("header")) {
        group = li.textContent.trim();
        continue;
      }
      var link = li.querySelector(":scope > a[data-value]");
      if (!link || !li.getClientRects().length) continue;
      var icon = link.querySelector("i");
      out.push({
        kind: "page",
        id: link.getAttribute("data-value"),
        label: link.textContent.trim(),
        group: group || "Pages",
        icon: icon ? icon.className : "fas fa-file"
      });
    }
    return out;
  }

  function requestGenes() {
    var key = datasetKey();
    if ((genes && genesDataset === key) || genesWaiting) return;
    if (!window.Shiny || !Shiny.setInputValue) return;
    genesWaiting = true;
    Shiny.setInputValue("command_palette_genes_request", {
      dataset: key, nonce: Date.now()
    }, { priority: "event" });
  }
  function receiveGenes(message) {
    genesWaiting = false;
    if (!message) return;
    var names = message.genes;
    genes = Array.isArray(names) ? names : names == null ? [] : [names];
    genesDataset = message.dataset == null ? datasetKey() : String(message.dataset);
    if (overlay && !overlay.hidden) render();
  }

  // Case-insensitive: names that start with the query first, then names
  // that contain it, each in their own order.
  function match(query, candidates, label) {
    var q = query.toLowerCase();
    if (!q) return candidates.slice();
    var starts = [];
    var contains = [];
    for (var i = 0; i < candidates.length; i++) {
      var text = String(label(candidates[i])).toLowerCase();
      var at = text.indexOf(q);
      if (at === 0) starts.push(candidates[i]);
      else if (at > 0) contains.push(candidates[i]);
    }
    return starts.concat(contains);
  }

  // A gene opens in Gene expression: it wears that page's icon.
  function geneIcon() {
    var icon = document.querySelector('.sidebar-menu a[data-value="geneExpression"] > i');
    return icon ? icon.className : "fas fa-signal";
  }

  function escapeHtml(text) {
    return String(text).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  }
  function highlight(text, query) {
    var at = query ? String(text).toLowerCase().indexOf(query.toLowerCase()) : -1;
    if (at < 0) return escapeHtml(text);
    return escapeHtml(text.slice(0, at)) + "<mark>" +
      escapeHtml(text.slice(at, at + query.length)) + "</mark>" +
      escapeHtml(text.slice(at + query.length));
  }

  function render() {
    var query = input.value.trim();
    var pageHits = match(query, pages(), function (page) { return page.label; });
    var geneHits = [];
    if (query && genes) {
      geneHits = match(query, genes, function (gene) { return gene; })
        .slice(0, MAX_GENES)
        .map(function (gene) { return { kind: "gene", id: gene, label: gene }; });
    }
    items = pageHits.concat(geneHits);
    if (active >= items.length) active = Math.max(0, items.length - 1);
    var html = "";
    function section(title, entries, offset) {
      if (!entries.length) return;
      html += '<div class="cn-cmdk-section" role="presentation">' + escapeHtml(title) + "</div>";
      entries.forEach(function (item, i) {
        var index = offset + i;
        var icon = item.kind === "gene" ? geneIcon() : item.icon;
        var meta = item.kind === "gene" ? "Gene expression" : item.group;
        html += '<div class="cn-cmdk-item' + (index === active ? " is-active" : "") +
          '" role="option" id="cn-cmdk-item-' + index + '" data-index="' + index + '"' +
          ' aria-selected="' + (index === active ? "true" : "false") + '">' +
          '<i class="' + escapeHtml(icon) + '" aria-hidden="true"></i>' +
          '<span class="cn-cmdk-label">' + highlight(item.label, query) + "</span>" +
          '<span class="cn-cmdk-meta">' + escapeHtml(meta) + "</span></div>";
      });
    }
    section("Pages", pageHits, 0);
    section("Genes", geneHits, pageHits.length);
    if (!items.length) {
      html = '<div class="cn-cmdk-empty">' + (query && !genes && genesWaiting
        ? "Looking up genes…"
        : "Nothing matches “" + escapeHtml(query) + "”.") + "</div>";
    }
    list.innerHTML = html;
    input.setAttribute("aria-activedescendant", items.length ? "cn-cmdk-item-" + active : "");
    var current = list.querySelector(".cn-cmdk-item.is-active");
    if (current && current.scrollIntoView) current.scrollIntoView({ block: "nearest" });
  }

  function openTab(tab) {
    if (document.querySelector("#shiny-tab-" + tab + ".active")) return;
    var link = document.querySelector('.sidebar-menu a[data-value="' + tab + '"]');
    if (link) link.click();
  }
  // The gene goes in Gene expression's selector once it has its gene list
  // (as Marker genes' and Gene ID conversion's gene links do).
  function showGene(gene) {
    openTab("geneExpression");
    var attempts = 0;
    (function apply() {
      var element = document.getElementById("expression_genes_input");
      var selectize = element && element.selectize;
      if (!window.CerebroGeneSelector || !window.CerebroGeneSelector.ready(selectize)) {
        if (++attempts < 600) window.setTimeout(apply, 50);
        return;
      }
      var option = {};
      option[selectize.settings.valueField] = gene;
      option[selectize.settings.labelField] = gene;
      selectize.addOption(option);
      selectize.setValue([gene]);
    }());
  }

  function choose(index) {
    var item = items[index];
    if (!item) return;
    close(false);
    if (window.CerebroPageFullscreen) window.CerebroPageFullscreen.exit();
    if (item.kind === "page") openTab(item.id);
    else showGene(item.id);
  }

  function build() {
    overlay = document.createElement("div");
    overlay.className = "cn-cmdk";
    overlay.hidden = true;
    overlay.innerHTML =
      '<div class="cn-cmdk-panel" role="dialog" aria-modal="true" aria-label="Go to a page or gene">' +
      '<div class="cn-cmdk-field"><i class="fas fa-magnifying-glass" aria-hidden="true"></i>' +
      '<input class="cn-cmdk-input" type="text" role="combobox" aria-expanded="true"' +
      ' aria-controls="cn-cmdk-list" aria-autocomplete="list" autocomplete="off" spellcheck="false"' +
      ' placeholder="Go to a page or gene…"><kbd>esc</kbd></div>' +
      '<div class="cn-cmdk-list" id="cn-cmdk-list" role="listbox"></div>' +
      '<div class="cn-cmdk-foot"><span><kbd>↑</kbd><kbd>↓</kbd> move</span>' +
      "<span><kbd>↵</kbd> open</span><span><kbd>esc</kbd> close</span></div></div>";
    document.body.appendChild(overlay);
    input = overlay.querySelector(".cn-cmdk-input");
    list = overlay.querySelector(".cn-cmdk-list");
    input.addEventListener("input", function () { active = 0; render(); });
    input.addEventListener("keydown", function (event) {
      if (event.isComposing) return;
      if (event.key === "Tab") {
        // The combobox is the dialog's only tab stop.
        event.preventDefault();
      } else if (event.key === "ArrowDown" || event.key === "ArrowUp") {
        event.preventDefault();
        if (!items.length) return;
        active = (active + (event.key === "ArrowDown" ? 1 : -1) + items.length) % items.length;
        render();
      } else if (event.key === "Enter") {
        event.preventDefault();
        choose(active);
      } else if (event.key === "Escape") {
        event.preventDefault();
        close(true);
      }
    });
    list.addEventListener("mousemove", function (event) {
      var item = event.target.closest(".cn-cmdk-item");
      if (!item) return;
      var index = Number(item.getAttribute("data-index"));
      if (index !== active) { active = index; render(); }
    });
    list.addEventListener("click", function (event) {
      var item = event.target.closest(".cn-cmdk-item");
      if (item) choose(Number(item.getAttribute("data-index")));
    });
    overlay.addEventListener("mousedown", function (event) {
      if (event.target === overlay) close(true);
    });
  }

  function open() {
    if (!overlay) build();
    if (!overlay.hidden) { input.select(); return; }
    returnFocus = document.activeElement;
    document.dispatchEvent(new CustomEvent("cerebro:overlay-opening", {
      detail: { owner: "command-palette" }
    }));
    // Opening search closes the phone sidebar and makes its trigger inert.
    if (returnFocus && returnFocus.closest("[inert]")) {
      returnFocus = document.querySelector(".sidebar-toggle");
    }
    overlay.hidden = false;
    document.documentElement.classList.add("cn-cmdk-open");
    input.value = "";
    active = 0;
    requestGenes();
    render();
    input.focus();
  }
  function close(restore) {
    if (!overlay || overlay.hidden) return;
    overlay.hidden = true;
    document.documentElement.classList.remove("cn-cmdk-open");
    if (restore && returnFocus && returnFocus.focus) returnFocus.focus();
  }

  document.addEventListener("keydown", function (event) {
    if ((event.metaKey || event.ctrlKey) && !event.altKey && !event.shiftKey &&
        String(event.key).toLowerCase() === "k") {
      event.preventDefault();
      if (overlay && !overlay.hidden) close(true);
      else open();
    }
  });
  document.addEventListener("click", function (event) {
    var trigger = event.target.closest && event.target.closest("[data-command-palette]");
    if (trigger) open();
  });

  // The shortcut as this system writes it.
  function labelKeys() {
    var keys = document.querySelectorAll(".cn-cmdk-trigger-key");
    for (var i = 0; i < keys.length; i++) keys[i].textContent = isMac ? "⌘K" : "Ctrl K";
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", labelKeys);
  else labelKeys();

  (function register() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler("cerebro_command_palette_genes", receiveGenes);
    } else {
      window.setTimeout(register, 100);
    }
  }());

  window.cerebroCommandPalette = Object.freeze({ open: open, close: close });
}());
