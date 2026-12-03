// Toolbar dropdowns are as wide as what they hold. Each field (single or
// multiple choice, selectize or native) takes the width of its longest option
// or of its label, whichever is wider, between FIELD_MIN and FIELD_MAX;
// custom.css reads it as --cerebro-fit-width. A list too long to measure, or
// one the server fills as the user types (genes), is as wide as what it shows:
// its value, or its chips and room to type one more, from FIELD_MIN up.
(function () {
  "use strict";
  var FIELD_MIN = 140, FIELD_MAX = 320, MULTI_MAX = 360;
  var OPEN_SINGLE_MAX = 240, TYPING_ROOM = 72, MEASURE_LIMIT = 300;
  var HOSTS = ".cerebro-viz-toolbar, .coordviews-page .cv-topbar, " +
    ".cerebro-result-controls, .cerebro-groups-controls, .cn-figure-card";
  var probe = null;
  var tracked = typeof WeakSet === "function" ? new WeakSet() : null;

  function textWidth(text, font) {
    probe = probe || document.createElement("canvas").getContext("2d");
    probe.font = font;
    return probe.measureText(String(text == null ? "" : text)).width;
  }
  function px(style, name) { return parseFloat(style[name]) || 0; }

  function field(select) {
    return select.closest(".cv-ctl") || select.closest(".form-group") || null;
  }
  function labels(select) {
    var instance = select.selectize;
    if (instance) {
      var labelField = instance.settings.labelField || "text";
      return Object.keys(instance.options).map(function (key) {
        return instance.options[key][labelField];
      });
    }
    return Array.prototype.map.call(select.options, function (option) {
      return option.textContent;
    });
  }
  function openList(select) {
    var instance = select.selectize;
    var count = instance ? Object.keys(instance.options).length : select.options.length;
    return /(genes_input|_gene|_gene_[rgb]|feature_to_display)$/.test(select.id || "") ||
      count > MEASURE_LIMIT ||
      !!(instance && instance.settings.load);
  }

  function fit(select) {
    var box = field(select);
    if (!box || !box.closest(HOSTS)) return;
    var multiple = select.multiple;
    var instance = select.selectize;
    var shown = instance ? instance.$control[0] : select;
    if (!shown || !shown.getClientRects().length) return;
    if (openList(select)) { fitOpen(select, box, shown, multiple); return; }
    var texts = labels(select);
    var label = box.querySelector("label");
    // Measured once per set of options and label (see scan()).
    var key = texts.length + "\u0001" + texts.join("\u0002") + "\u0001" +
      (label ? label.textContent : "");
    if (select._cerebroFitKey === key && box.style.getPropertyValue("--cerebro-fit-width")) return;
    select._cerebroFitKey = key;
    var style = getComputedStyle(shown);
    var font = style.font || (style.fontSize + " " + style.fontFamily);
    // Two-line options ("name|explanation", HLA & TCR motifs): the field shows
    // the name only, so it is as wide as the longest name; the open list
    // needs room for the explanation line too (--cerebro-fit-list).
    var twoLine = !!(instance && instance.$control[0].querySelector("[data-two-line]"));
    var detailFont = "11px " + style.fontFamily;
    var longest = 0, detail = 0;
    texts.forEach(function (text) {
      if (!twoLine) {
        longest = Math.max(longest, textWidth(text, font));
        return;
      }
      var parts = String(text == null ? "" : text).split("|");
      longest = Math.max(longest, textWidth(parts[0], font));
      if (parts[1]) detail = Math.max(detail, textWidth(parts[1], detailFont));
    });
    // Padding, border and the caret around the text (toolbars already pad the
    // right for the caret); a chosen value of a multiple field is a chip with
    // its own padding and remove button.
    var padRight = px(style, "paddingRight");
    var chrome = px(style, "paddingLeft") + padRight +
      px(style, "borderLeftWidth") + px(style, "borderRightWidth") +
      // A multiple field shows its first chip and, with more, a count badge
      // (multiselect.js): room for both.
      (multiple ? 40 + 44 : padRight >= 28 ? 6 : 26);
    var labelWidth = 0;
    if (label && label.getClientRects().length) {
      var labelStyle = getComputedStyle(label);
      labelWidth = textWidth(label.textContent.trim(), labelStyle.font) + 4;
    }
    var width = Math.ceil(Math.max(longest + chrome, labelWidth));
    width = Math.max(FIELD_MIN, Math.min(multiple ? MULTI_MAX : FIELD_MAX, width));
    box.style.setProperty("--cerebro-fit-width", width + "px");
    if (twoLine) {
      // The option's own padding (10 px a side) around the explanation.
      var list = Math.ceil(Math.min(FIELD_MAX, Math.max(width, detail + 24)));
      box.style.setProperty("--cerebro-fit-list", list + "px");
    } else {
      box.style.removeProperty("--cerebro-fit-list");
    }
  }

  // A list that cannot be measured whole: as wide as what it shows now. A
  // single one, its value (or placeholder); a multiple one, its chips and room
  // to type the next, growing as genes are added (custom.css eases it).
  function fitOpen(select, box, shown, multiple) {
    var instance = select.selectize;
    var style = getComputedStyle(shown);
    var font = style.font || (style.fontSize + " " + style.fontFamily);
    var frame = px(style, "paddingLeft") + px(style, "paddingRight") +
      px(style, "borderLeftWidth") + px(style, "borderRightWidth");
    var placeholder = (instance && instance.settings.placeholder) ||
      select.getAttribute("placeholder") || "Select...";
    var chosen = [];
    if (instance) {
      var labelField = instance.settings.labelField || "text";
      chosen = instance.items.map(function (value) {
        var option = instance.options[value];
        return option ? option[labelField] : value;
      });
    }
    var label = box.querySelector("label");
    var labelWidth = label && label.getClientRects().length
      ? textWidth(label.textContent.trim(), getComputedStyle(label).font) + 4 : 0;
    var width;
    if (multiple) {
      // multiselect.js shows the first chip and, for more, a count badge
      // ("3+"): the field is as wide as what it shows, not every chip.
      var first = chosen.length ? textWidth(chosen[0], font) + 32 : 0;
      var rest = chosen.length > 1 ? 44
        : chosen.length ? TYPING_ROOM / 2
        : Math.max(TYPING_ROOM, textWidth(placeholder, font) + 8);
      width = Math.min(MULTI_MAX, frame + first + rest);
    } else {
      var shownText = chosen.length ? chosen[0] : placeholder;
      width = Math.min(OPEN_SINGLE_MAX, frame + textWidth(shownText, font) + 6);
    }
    width = Math.max(FIELD_MIN, Math.ceil(Math.max(width, labelWidth)));
    box.classList.toggle("cerebro-fit-grows", !!multiple);
    box.style.setProperty("--cerebro-fit-width", width + "px");
  }

  // A field whose options change (another data set, a choice upstream) fits
  // again; selectize reports its own changes.
  function track(select) {
    if (!tracked || tracked.has(select)) return;
    tracked.add(select);
    var instance = select.selectize;
    if (instance && instance.on) {
      var again = function () { schedule(); };
      instance.on("option_add", again);
      instance.on("option_remove", again);
      instance.on("option_clear", again);
      instance.on("initialize", again);
      // An open list follows what it shows.
      if (openList(select)) {
        instance.on("item_add", again);
        instance.on("item_remove", again);
        instance.on("clear", again);
      }
    }
  }

  var frame = 0;
  function scan() {
    frame = 0;
    Array.prototype.forEach.call(
      document.querySelectorAll(".tab-pane.active select, .coordviews-page select"),
      function (select) {
        if (!select.closest(HOSTS)) return;
        track(select);
        fit(select);
      }
    );
  }
  function schedule() {
    if (!frame) frame = window.requestAnimationFrame(scan);
  }

  function start() {
    schedule();
    // Only additions that bring a dropdown (a re-rendered toolbar, a page's
    // controls) start a pass; tooltips and plots change the page constantly.
    new MutationObserver(function (records) {
      for (var r = 0; r < records.length; r++) {
        var added = records[r].addedNodes;
        for (var n = 0; n < added.length; n++) {
          var node = added[n];
          if (node.nodeType === 1 && (node.tagName === "SELECT" ||
              (node.querySelector && node.querySelector("select")))) {
            schedule();
            return;
          }
        }
      }
    }).observe(document.body, { childList: true, subtree: true });
    if (window.jQuery) {
      window.jQuery(document).on("shown.bs.tab.cerebroFit shiny:bound.cerebroFit", schedule);
    }
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(schedule);
  }
  if (document.body) start();
  else document.addEventListener("DOMContentLoaded", start);
}());
