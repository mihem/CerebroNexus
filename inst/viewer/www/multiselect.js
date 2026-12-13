/* Global Selectize sizing: readable controls, wrapping chips, viewport menus. */
(function () {
  "use strict";

  var placeholder = "Select…";

  function sizeDropdown(instance) {
    var dropdown = instance.$dropdown && instance.$dropdown[0];
    var content = dropdown && dropdown.querySelector(".selectize-dropdown-content");
    if (!dropdown || !content) return;
    window.requestAnimationFrame(function () {
      var top = dropdown.getBoundingClientRect().top;
      var available = Math.max(120, Math.floor(window.innerHeight - top - 16));
      content.style.setProperty(
        "--cerebro-select-menu-max-height",
        available + "px"
      );
      // A collapsed multi-select's list (chosen items, then the options)
      // scrolls as one, as tall as the window allows.
      dropdown.style.setProperty("--cerebro-ms-menu-max-height", available + "px");
    });
  }

  // The fields that choose panels keep at least one: Linked views' embeddings
  // and sections, and Spatial's sections. Without one there is nothing to show.
  var KEEP_ONE = ["cv-pick-proj", "cv-pick-spatial", "spatial_projection_sections"];
  function keepOne(instance) {
    // Selectize asks before deleting the selection (the cross on a chip, the
    // Delete and Backspace keys); false cancels it.
    instance.settings.onDelete = function (values) {
      return instance.items.length - values.length >= 1;
    };
  }

  // The single gene fields (a Gene, an RGB channel) are not collapsed, but the
  // option under the pointer is announced to the page as in the chosen list
  // (cell_views.js shows the gene's preview).
  var PREVIEWED = /^(spatial_projection_feature_to_display|spatial_projection_coexpr_[rgb]|expression_rgb_gene_[rgb]|coordviews_gene_[rgb])$/;
  function hoverOptions(select, instance) {
    if (select._cerebroHoverInstance === instance) return;
    select._cerebroHoverInstance = instance;
    var dropdown = instance.$dropdown[0];
    var current = null;
    var announce = function (value, option) {
      if (value === current) return;
      current = value;
      var detail = { field: select.id, value: value };
      var item = value != null ? instance.options[value] : null;
      if (item) detail.label = item.label != null ? item.label : item.text;
      if (value != null && option) {
        detail.chip = option.getBoundingClientRect();
        detail.dropdown = dropdown.getBoundingClientRect();
      }
      window.dispatchEvent(new CustomEvent("cerebro:chosen-hover", { detail: detail }));
    };
    dropdown.addEventListener("mouseover", function (event) {
      var option = event.target.closest && event.target.closest(".option[data-value]");
      if (option && dropdown.contains(option)) {
        announce(option.getAttribute("data-value"), option);
      } else {
        announce(null);
      }
    });
    dropdown.addEventListener("mouseleave", function () { announce(null); });
    instance.on("dropdown_close", function () { announce(null); });
  }

  // A field whose one option is already chosen has nothing to choose: it is
  // locked and drawn greyed, with a lock and "only one" (custom.css), so it
  // reads as fixed rather than broken. Only a field that must hold exactly
  // that value is locked: a single choice with no empty option, and the
  // Linked views embeddings. A field that can be emptied (genes, background
  // images, an option such as None), or whose items are shown or hidden at
  // will (sections), is never locked: with one option it still has two states.
  // Fields that fetch options as the reader types, or let them create their
  // own, can always take more.
  var LOCKABLE_MULTI = ["cv-pick-proj"];
  function syncSingleOption(instance) {
    var wrapper = instance.$wrapper && instance.$wrapper[0];
    if (!wrapper) return;
    var settings = instance.settings || {};
    var multi = settings.mode === "multi";
    // The options are listed only for a field that could be locked: a gene
    // field (23,000 options) never needs them.
    var only = !settings.load && !settings.create &&
      instance.items.length === 1 &&
      (!multi || LOCKABLE_MULTI.indexOf(instance.$input[0].id) >= 0);
    if (only) {
      var all = Object.keys(instance.options || {});
      only = all.length === 1 && String(instance.items[0]) === all[0];
    }
    if (only === !!instance._cerebroOnlyOption) return;
    instance._cerebroOnlyOption = only;
    wrapper.classList.toggle("cerebro-single-option", only);
    if (only) {
      instance._cerebroHadTitle = wrapper.getAttribute("title");
      wrapper.setAttribute("title", "Only one option");
      instance.lock();
    } else {
      if (instance._cerebroHadTitle) {
        wrapper.setAttribute("title", instance._cerebroHadTitle);
      } else {
        wrapper.removeAttribute("title");
      }
      instance.unlock();
    }
  }

  // Selectize fires option_add once per option, also for a list added in one
  // call (gene-selector.js adds every gene at once). Checking at each event
  // went through all options each time: 23,000 genes froze the page for over
  // a minute. The check runs once, after the events of one call.
  function queueSingleOption(instance) {
    if (instance._cerebroOnlyQueued) return;
    instance._cerebroOnlyQueued = true;
    Promise.resolve().then(function () {
      instance._cerebroOnlyQueued = false;
      syncSingleOption(instance);
    });
  }

  // The Immune repertoire page's lists are plain <select>s (their options must
  // stay in the page: selectize built by the server drops all but the chosen
  // one inside hidden panels). The browser draws such a list itself, in its
  // own blue, so selectize is put on them here, from the options they hold,
  // and they open like every other page's list. Shiny knows nothing of the
  // widget: it updates the <select> (jQuery's val(), or new options), so the
  // widget follows the <select> (hookPlainValue, watchPlainOptions).
  var PLAIN_PAGE = "#shiny-tab-immune_repertoire";

  // The widget shows what the <select> holds.
  function pullPlainValue(select) {
    var instance = select.selectize;
    if (!instance || instance._cerebroSyncing) return;
    var value = select.value;
    if (instance.items.length && String(instance.items[0]) === value) return;
    // Shiny sets the options first and the value after; the widget takes the
    // new options in watchPlainOptions, after this. Until then it must not
    // rewrite the <select> from a list that lacks the value.
    if (!Object.prototype.hasOwnProperty.call(instance.options, value)) return;
    showPlainValue(instance, value);
  }

  // setValue() drops an empty value ("None"); addItem() keeps it.
  function showPlainValue(instance, value) {
    instance._cerebroSyncing = true;
    try {
      instance.clear(true);
      instance.addItem(value, true);
    } finally {
      instance._cerebroSyncing = false;
    }
  }

  // updateSelectInput(selected = ) reaches a plain <select> through jQuery's
  // val(), which no event announces.
  var valueHooked = false;
  function hookPlainValue() {
    var hook = window.jQuery && window.jQuery.valHooks && window.jQuery.valHooks.select;
    if (valueHooked || !hook || !hook.set) return;
    valueHooked = true;
    var set = hook.set;
    hook.set = function (elem) {
      var result = set.apply(this, arguments);
      if (elem._cerebroPlain && elem.selectize) pullPlainValue(elem);
      return result;
    };
  }

  // updateSelectInput(choices = ) replaces the <option>s.
  function watchPlainOptions(select) {
    new MutationObserver(function () {
      var instance = select.selectize;
      if (!instance) return;
      var value = select.value;
      instance._cerebroSyncing = true;
      try {
        // clearOptions() keeps the option of a chosen item: drop the item first,
        // or the old value stays in the list.
        instance.clear(true);
        instance.clearOptions();
        instance.addOption(Array.prototype.map.call(select.options, function (option) {
          return { value: option.value, text: option.text };
        }));
        instance.refreshOptions(false);
      } finally {
        instance._cerebroSyncing = false;
      }
      showPlainValue(instance, value);
    }).observe(select, { childList: true });
  }

  function selectizePlain(select) {
    if (select.selectize || select.multiple || !select.closest) return;
    if (!select.closest(PLAIN_PAGE) || !select.id) return;
    var $ = window.jQuery;
    if (!$ || !$.fn || !$.fn.selectize) return;
    var empty = Array.prototype.some.call(select.options, function (option) {
      return option.value === "";
    });
    var plugins = window.Selectize && window.Selectize.plugins &&
      window.Selectize.plugins["selectize-plugin-a11y"] ? ["selectize-plugin-a11y"] : [];
    var options = select.innerHTML;
    var chosen = select.value;
    $(select).selectize({ plugins: plugins, allowEmptyOption: empty });
    var instance = select.selectize;
    if (!instance) return;
    // Selectize rewrites the <select> to hold only the chosen option. The page
    // keeps all of them (what a reader, a test and Shiny's updates look at);
    // the chosen one is marked, as selectize would have left it.
    instance.updateOriginalInput = function (opts) {
      var input = this.$input[0];
      var value = this.items.length ? String(this.items[0]) : "";
      Array.prototype.forEach.call(input.options, function (option) {
        option.selected = option.value === value;
      });
      if (this.isSetup && !(opts && opts.silent) && !this._cerebroSyncing) {
        this.trigger("change", this.$input.val());
      }
    };
    select.innerHTML = options;
    // Selectize leaves out an empty chosen value ("None"); the widget shows it.
    select.value = chosen;
    pullPlainValue(select);
    select._cerebroPlain = true;
    hookPlainValue();
    watchPlainOptions(select);
  }

  function enhance(select) {
    if (!select) return;
    selectizePlain(select);
    var instance = select.selectize;
    if (!instance) return;

    if (select._cerebroOnlyInstance !== instance) {
      select._cerebroOnlyInstance = instance;
      ["option_add", "option_remove", "option_clear", "item_add", "item_remove"]
        .forEach(function (name) {
          instance.on(name, function () { queueSingleOption(instance); });
        });
    }
    syncSingleOption(instance);

    if (select._cerebroDropdownInstance !== instance) {
      instance.on("dropdown_open", function () { sizeDropdown(instance); });
      select._cerebroDropdownInstance = instance;
    }
    if (!select.multiple && PREVIEWED.test(select.id)) hoverOptions(select, instance);
    if (!select.multiple || select._cerebroMultiSelectInstance === instance) return;

    select.setAttribute("data-placeholder", placeholder);
    instance.settings.placeholder = placeholder;
    if (instance.$control_input && instance.$control_input.length) {
      instance.$control_input.attr("placeholder", placeholder);
    }
    instance.updatePlaceholder();
    instance.$wrapper.addClass("cerebro-multiselect");
    select._cerebroMultiSelectInstance = instance;
    if (KEEP_ONE.indexOf(select.id) >= 0) keepOne(instance);
    collapse(instance);
    if (COUNTED.indexOf(select.id) >= 0) countTools(select, instance);
    if (CLEARABLE.indexOf(select.id) >= 0) clearTool(select, instance);
    if (CAPPED.indexOf(select.id) >= 0) applyCap(select);
  }

  // A multi-select with more than one item shows only its first, and a badge
  // with the count ("12+"); the field is as wide as those two (or its minimum
  // width), so no other chip runs under the badge. Clicking the field or the
  // badge opens the list, which starts with every chosen item and its cross
  // (also when no option is left to offer) and shows everything when the
  // window is tall enough; clicking elsewhere closes it. The list is an
  // overlay, so the controls around the field keep their height.
  function collapse(instance) {
    var wrapper = instance.$wrapper[0];
    var control = instance.$control[0];
    if (!wrapper || !control || wrapper._cerebroCollapse) return;
    wrapper._cerebroCollapse = true;
    wrapper.classList.add("cerebro-ms-collapse");
    instance.$dropdown.addClass("cerebro-ms-dropdown");
    var badge = document.createElement("span");
    badge.className = "cerebro-ms-more";
    badge.setAttribute("role", "button");
    badge.setAttribute("tabindex", "-1");
    badge.addEventListener("mousedown", function (event) {
      event.preventDefault();
      event.stopPropagation();
      if (instance.isFocused) {
        openChosen();
      } else {
        instance.focus();
      }
    });
    wrapper.appendChild(badge);
    var chosen = document.createElement("div");
    chosen.className = "cerebro-ms-chosen";
    chosen.addEventListener("mousedown", function (event) {
      // Keep the field open; a cross removes its item. Selectize's own
      // document-level mousedown treats a click inside this list as one outside
      // the field and blurs it, so the click goes no further.
      event.preventDefault();
      event.stopPropagation();
      var cross = event.target.closest && event.target.closest("[data-remove]");
      if (cross) {
        // The list is drawn again at once, so what is under the pointer when
        // the button comes up is another element (an option of the list
        // below): the click that follows would choose it. It is dropped.
        swallowClick = true;
        window.setTimeout(function () { swallowClick = false; }, 600);
        instance.removeItem(cross.getAttribute("data-remove"));
      }
    });
    // Selectize chooses an option on mouseup as well as on click: both are
    // dropped, or the option now under the pointer is added in place of the
    // removed item (with one item left the list goes away and the options
    // move up).
    var swallowClick = false;
    var swallow = function (event) {
      if (!swallowClick) return;
      if (event.type === "click") swallowClick = false;
      event.stopPropagation();
      event.preventDefault();
    };
    instance.$dropdown[0].addEventListener("mouseup", swallow, true);
    instance.$dropdown[0].addEventListener("click", swallow, true);
    // The cross on the field's own chip: Selectize's mousedown would open the
    // field, which hides its chips while it holds several (custom.css), so the
    // click that removes the item (remove_button) would find no cross. That
    // mousedown is kept from Selectize; the click then removes the item.
    control.addEventListener("mousedown", function (event) {
      if (!many() || !(event.target.closest && event.target.closest(".remove"))) return;
      event.preventDefault();
      event.stopPropagation();
    }, true);
    var labelOf = function (value) {
      var item = instance.getItem(value);
      var text = item && item.length ? item[0].textContent : value;
      return text.replace(/×\s*$/, "").trim();
    };
    var escape = function (text) {
      return String(text).replace(/[&<>"']/g, function (c) {
        return "&#" + c.charCodeAt(0) + ";";
      });
    };
    var many = function () { return instance.items.length > 1; };
    // A field that must keep one item shows no cross on its last chip.
    var keepsOne = KEEP_ONE.indexOf(instance.$input[0].id) >= 0;
    // The chip under the pointer is announced to the page (cell_views.js shows
    // its panel); null when the pointer leaves the chips or the list changes.
    var hoverValue = null;
    var announce = function (value, chip) {
      if (value === hoverValue) return;
      hoverValue = value;
      var detail = { field: instance.$input[0].id, value: value };
      var option = value != null ? instance.options[value] : null;
      if (option) {
        detail.group = option.optgroup;
        detail.label = option.label != null ? option.label : option.text;
      }
      if (value != null && chip) {
        detail.chip = chip.getBoundingClientRect();
        detail.dropdown = instance.$dropdown[0].getBoundingClientRect();
      }
      window.dispatchEvent(new CustomEvent("cerebro:chosen-hover", { detail: detail }));
    };
    chosen.addEventListener("mouseover", function (event) {
      var chip = event.target.closest && event.target.closest(".cerebro-ms-chip");
      var cross = chip && chip.querySelector("[data-remove]");
      announce(cross ? cross.getAttribute("data-remove") : null, chip);
    });
    chosen.addEventListener("mouseleave", function () { announce(null); });
    // The options below the chosen items are announced too: what is not
    // chosen yet can be seen before it is.
    var dropdownEl = instance.$dropdown[0];
    dropdownEl.addEventListener("mouseover", function (event) {
      var option = event.target.closest && event.target.closest(".option[data-value]");
      if (option && dropdownEl.contains(option)) {
        announce(option.getAttribute("data-value"), option);
      } else if (!(event.target.closest && event.target.closest(".cerebro-ms-chosen"))) {
        announce(null);
      }
    });
    dropdownEl.addEventListener("mouseleave", function () { announce(null); });
    var fillChosen = function () {
      if (hoverValue !== null) announce(null);
      if (!wrapper.classList.contains("is-open") || !many()) {
        if (chosen.parentNode) chosen.parentNode.removeChild(chosen);
        return;
      }
      chosen.innerHTML = '<div class="cerebro-ms-chosen-head">Chosen (' +
        instance.items.length + ")</div>" +
        instance.items.map(function (value) {
          return '<span class="cerebro-ms-chip">' + escape(labelOf(value)) +
            '<span class="cerebro-ms-remove" data-remove="' + escape(value) +
            '" aria-label="Remove">×</span></span>';
        }).join("");
      var dropdown = instance.$dropdown[0];
      if (chosen.parentNode !== dropdown) dropdown.insertBefore(chosen, dropdown.firstChild);
    };
    var update = function () {
      var isMany = many();
      wrapper.classList.toggle("is-many", isMany);
      wrapper.classList.toggle("is-last", keepsOne && instance.items.length <= 1);
      if (keepsOne) {
        if (instance.items.length <= 1) {
          wrapper.setAttribute("title", "At least one is needed");
        } else {
          wrapper.removeAttribute("title");
        }
      }
      badge.textContent = isMany ? instance.items.length + "+" : "";
      badge.setAttribute("aria-label", isMany ? "Show all " + instance.items.length : "");
      fillChosen();
      if (instance.isOpen || forced) sizeDropdown(instance);
    };
    // With every option chosen the list has nothing to offer and Selectize
    // keeps it shut; a field with hidden items still opens to show them.
    var forced = false;
    // Open, the field hides its chip for typing: it keeps the width it had, so
    // the controls beside it stay where they are.
    var holdWidth = function () {
      if (!wrapper.style.getPropertyValue("width")) {
        wrapper.style.setProperty("width", wrapper.getBoundingClientRect().width + "px", "important");
      }
    };
    var openChosen = function () {
      if (!instance.isFocused || !many()) return;
      holdWidth();
      wrapper.classList.add("is-open");
      fillChosen();
      if (!instance.isOpen && chosen.parentNode) {
        instance.positionDropdown();
        instance.$dropdown.css({ display: "block", visibility: "visible" });
        forced = true;
      }
      sizeDropdown(instance);
    };
    var closeChosen = function () {
      announce(null);
      if (forced) instance.$dropdown.hide();
      forced = false;
      wrapper.style.removeProperty("width");
      wrapper.classList.remove("is-open");
      update();
    };
    instance.on("change", update);
    instance.on("item_add", update);
    instance.on("item_remove", function () {
      update();
      if (instance.isFocused) window.setTimeout(openChosen, 0);
    });
    instance.on("focus", function () { window.setTimeout(openChosen, 0); });
    instance.on("blur", closeChosen);
    instance.on("dropdown_open", function () {
      forced = false;
      if (many()) holdWidth();
      wrapper.classList.add("is-open");
      fillChosen();
      sizeDropdown(instance);
    });
    instance.on("dropdown_close", function () {
      announce(null);
      if (instance.isFocused) {
        window.setTimeout(openChosen, 0);
      } else {
        closeChosen();
      }
    });
    update();
  }

  // Fields that hold sections count them in their label and offer every
  // section (All) or only the first chosen (One; None in the grid's picture
  // field, which can be left empty). In a field grouped by
  // section (one item per group), All adds each missing group's first option.
  var COUNTED = [
    "spatial_projection_sections",
    "cv-pick-spatial",
    "cv-pick-proj",
    "cv-pick-bg",
    "spatial_projection_grid_background_images"
  ];
  function countTools(select, instance) {
    var host = select.closest(".form-group, .cv-ctl");
    var label = host && host.querySelector("label");
    if (!label) return;
    // The pictures of the grid can all be taken away: None; the sections keep
    // One.
    var canBeEmpty = select.id === "spatial_projection_grid_background_images" ||
      select.id === "cv-pick-bg";
    var tools = label.querySelector(".cv-sections-tools");
    if (!tools) {
      tools = document.createElement("span");
      tools.className = "cv-sections-tools";
      var second = canBeEmpty ? ["none", "None"] : ["one", "One"];
      tools.innerHTML = '<span class="cv-sections-count"></span>' +
        '<button type="button" data-sections="all">All</button>' +
        '<button type="button" data-sections="' + second[0] + '">' + second[1] + '</button>';
      label.appendChild(tools);
    }
    var groupOf = function (value) {
      var option = instance.options[value];
      return option && option.optgroup != null ? String(option.optgroup) : value;
    };
    var units = function () {
      var seen = {};
      Object.keys(instance.options).forEach(function (value) { seen[groupOf(value)] = true; });
      return Object.keys(seen).length;
    };
    var update = function () {
      var total = units();
      var chosen = instance.items.length;
      var cap = panelCap();
      // None is always there; the other fields' All and One are shown when
      // there is more than one thing to choose.
      tools.style.display = total < (canBeEmpty ? 1 : 2) ? "none" : "";
      tools.querySelector(".cv-sections-count").textContent = chosen + " of " + total;
      var all = tools.querySelector('[data-sections="all"]');
      all.disabled = chosen >= total || (cap > 0 && chosen >= cap);
      all.title = cap > 0 ? "Without a GPU only " + cap + " are shown at a time" : "";
      var one = tools.querySelector('[data-sections="one"]');
      if (one) one.disabled = chosen <= 1;
      var none = tools.querySelector('[data-sections="none"]');
      if (none) none.disabled = chosen < 1;
    };
    // The label's click would open the field: the tools keep their clicks.
    tools.onclick = function (event) {
      var button = event.target.closest && event.target.closest("button[data-sections]");
      event.preventDefault();
      event.stopPropagation();
      if (!button || button.disabled) return;
      if (button.getAttribute("data-sections") === "all") {
        var chosen = instance.items.slice();
        var groups = {};
        chosen.forEach(function (value) { groups[groupOf(value)] = true; });
        // In the list's order, after those already chosen.
        Object.keys(instance.options)
          .sort(function (a, b) { return instance.options[a].$order - instance.options[b].$order; })
          .forEach(function (value) {
            var group = groupOf(value);
            if (groups[group]) return;
            groups[group] = true;
            chosen.push(value);
          });
        instance.setValue(chosen);
      } else if (button.getAttribute("data-sections") === "none") {
        instance.setValue([]);
      } else if (instance.items.length) {
        instance.setValue([instance.items[0]]);
      }
    };
    instance.on("change", update);
    instance.on("option_add", update);
    select._cerebroCountUpdate = update;
    update();
  }

  // Fields of genes: with more than one chosen, a None takes them all away.
  var CLEARABLE = ["expression_genes_input", "coordviews_gene"];
  function clearTool(select, instance) {
    var host = select.closest(".form-group, .cv-ctl");
    var label = host && host.querySelector("label");
    if (!label || label.querySelector(".cv-sections-tools")) return;
    var tools = document.createElement("span");
    tools.className = "cv-sections-tools";
    tools.innerHTML = '<span class="cv-sections-count"></span>' +
      '<button type="button" data-sections="none">None</button>';
    label.appendChild(tools);
    var update = function () {
      var n = instance.items.length;
      tools.style.display = n < 2 ? "none" : "";
      tools.querySelector(".cv-sections-count").textContent = n + " chosen";
    };
    tools.onclick = function (event) {
      var button = event.target.closest && event.target.closest("button[data-sections]");
      event.preventDefault();
      event.stopPropagation();
      if (button && !button.disabled) instance.clear();
    };
    instance.on("change", update);
    update();
  }

  // A browser without a GPU shows 2 panels at a time (cell_points_gpu.js): the
  // fields that choose panels take no more, and All is off, until the reader
  // lifts the limit. cv-pick-* are trimmed together by cell_views.js (the
  // embeddings and the sections share the limit); the Spatial field is
  // trimmed here, its change reaching the server like any other.
  var CAPPED = ["spatial_projection_sections", "cv-pick-spatial", "cv-pick-proj"];
  function panelCap() {
    return window.CerebroPanelCap ? window.CerebroPanelCap.cap() : 0;
  }
  function applyCap(select) {
    var instance = select && select.selectize;
    if (!instance) return;
    var cap = panelCap();
    instance.settings.maxItems = cap || null;
    if (cap && select.id === "spatial_projection_sections" && instance.items.length > cap) {
      instance.setValue(instance.items.slice(0, cap));
    }
    if (select._cerebroCountUpdate) select._cerebroCountUpdate();
  }
  if (window.CerebroPanelCap) {
    window.CerebroPanelCap.onChange(function () {
      CAPPED.forEach(function (id) { applyCap(document.getElementById(id)); });
    });
  }

  function enhanceAll(root) {
    if (root !== document && (!root || root.nodeType !== Node.ELEMENT_NODE)) {
      return;
    }
    Array.prototype.forEach.call(root.querySelectorAll("select"), enhance);
    if (root.matches && root.matches("select")) enhance(root);
  }

  var pendingRoots = new Set();
  var pendingTimer = null;
  function schedule(root) {
    if (root !== document && (!root || root.nodeType !== Node.ELEMENT_NODE)) return;
    if (
      root !== document &&
      !(root.matches("select") || root.querySelector("select"))
    ) {
      return;
    }
    pendingRoots.add(root);
    if (pendingTimer) return;
    pendingTimer = window.setTimeout(function () {
      var roots = Array.from(pendingRoots);
      pendingRoots.clear();
      pendingTimer = null;
      roots.forEach(enhanceAll);
    }, 0);
  }

  document.addEventListener("DOMContentLoaded", function () { schedule(document); });
  document.addEventListener("shiny:connected", function () { schedule(document); });
  document.addEventListener("shiny:value", function (event) { schedule(event.target); });
  new MutationObserver(function (mutations) {
    mutations.forEach(function (mutation) {
      if (mutation.type === "attributes") {
        schedule(mutation.target);
        return;
      }
      Array.prototype.forEach.call(mutation.addedNodes, schedule);
    });
  }).observe(document.documentElement, {
    childList: true,
    subtree: true,
    attributes: true,
    attributeFilter: ["class"]
  });
}());
