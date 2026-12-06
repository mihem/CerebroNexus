// Stored-result pages (Marker genes, Most expressed genes, Enriched pathways):
// the heading's full-screen button and the subgroup rail of the overview. One delegated
// listener each, so buttons and rails drawn later by the server need no setup.
// Marker genes keeps its own page script for the rest of its page.
(function () {
  'use strict';

  function buttons() {
    return document.querySelectorAll('[data-cerebro-fullscreen]');
  }
  function target(button) {
    return document.getElementById(button.getAttribute('data-cerebro-fullscreen'));
  }

  // Full screen, or the page filling the window where the browser does not
  // give full screen: some embedded browsers report it available but never
  // answer the request (nor refuse it), so the button seemed to do nothing.
  var maximized = null;
  var fallbackTimer = null;
  var FALLBACK_MS = 300;
  function active() { return document.fullscreenElement || maximized; }
  // Full screen of a page one of these buttons opened.
  function own(el) {
    return !!el && !!el.id &&
      !!document.querySelector('[data-cerebro-fullscreen="' + el.id + '"]');
  }
  function changed() {
    sync();
    window.dispatchEvent(new CustomEvent('cerebro:page-fullscreen', {
      detail: { page: active() && active().id }
    }));
    if (window.jQuery && jQuery.fn.dataTable) {
      setTimeout(function () {
        jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
      }, 0);
    }
  }
  function maximize(page) {
    clearTimeout(fallbackTimer);
    if (maximized === page) return;
    if (maximized) maximized.classList.remove('cn-page-maximized');
    maximized = page;
    if (page) page.classList.add('cn-page-maximized');
    document.documentElement.classList.toggle('cn-has-maximized-page', !!page);
    changed();
  }
  function exit() {
    clearTimeout(fallbackTimer);
    if (document.fullscreenElement) document.exitFullscreen().catch(function () {});
    maximize(null);
  }
  function enter(page) {
    if (!document.fullscreenEnabled || !page.requestFullscreen) {
      maximize(page);
      return;
    }
    page.requestFullscreen().catch(function () { maximize(page); });
    fallbackTimer = setTimeout(function () {
      if (document.fullscreenElement !== page) maximize(page);
    }, FALLBACK_MS);
  }
  function toggle(button) {
    var page = target(button);
    if (!page) return;
    if (active()) exit(); else enter(page);
  }
  window.CerebroPageFullscreen = Object.freeze({ active: active, exit: exit });

  function sync() {
    var on = active();
    buttons().forEach(function (button) {
      var pressed = !!on && on === target(button);
      button.setAttribute('aria-pressed', pressed ? 'true' : 'false');
      var icon = button.querySelector('i');
      if (icon) {
        icon.classList.toggle('fa-expand', !pressed);
        icon.classList.toggle('fa-compress', pressed);
      }
    });
  }

  function selectLevel(id, level) {
    var select = document.getElementById(id);
    if (!select) return;
    if (select.selectize) {
      select.selectize.setValue(level);
    } else if (window.jQuery) {
      jQuery(select).val(level).trigger('change');
    }
  }

  document.addEventListener('click', function (event) {
    var button = event.target.closest('[data-cerebro-fullscreen]');
    if (button) { toggle(button); return; }
    var level = event.target.closest('.cn-result-rail-btn');
    var rail = level && level.closest('.cn-result-rail[data-select]');
    if (!rail) return;
    rail.querySelectorAll('.cn-result-rail-btn').forEach(function (b) {
      b.classList.toggle('is-active', b === level);
      b.setAttribute('aria-pressed', b === level ? 'true' : 'false');
    });
    selectLevel(rail.getAttribute('data-select'), level.getAttribute('data-level'));
  });

  document.addEventListener('fullscreenchange', function () {
    // Full screen came after all (a slow answer): it replaces the fallback.
    if (document.fullscreenElement && maximized) {
      maximized.classList.remove('cn-page-maximized');
      maximized = null;
      document.documentElement.classList.remove('cn-has-maximized-page');
    }
    changed();
  });
  document.addEventListener('keydown', function (event) {
    if (event.key === 'Escape' && maximized) exit();
  });
  sync();

  // Modals live outside the page, so they would open behind it.
  if (window.jQuery) {
    jQuery(document).on('show.bs.modal', function () {
      if (own(active())) exit();
    });
  }
})();

// A result table's tools in one row: its switches (number format, colours,
// all subgroups) between the table's own Column visibility / Download
// buttons and its search, instead of three rows. The table draws those two
// itself (DataTables), so they move into the switches' row once it has
// drawn; a table drawn again brings new ones, which replace the old.
(function () {
  'use strict';
  var SWITCHES = '.cn-result-switches, .cn-table-switches';
  function switchesFor(wrapper) {
    var pane = wrapper.closest('.tab-pane');
    for (var node = wrapper.parentElement; node && node !== pane; node = node.parentElement) {
      var found = node.querySelector(SWITCHES);
      if (found && !found.contains(wrapper)) return found;
    }
    return null;
  }
  function gather(event, settings) {
    var wrapper = settings && settings.nTableWrapper;
    if (!wrapper || !wrapper.closest) return;
    var row = switchesFor(wrapper);
    if (!row) return;
    var buttons = wrapper.querySelector('.dt-buttons');
    var search = wrapper.querySelector('.dataTables_filter');
    if (!buttons && !search) return;
    Array.prototype.forEach.call(
      row.querySelectorAll(':scope > .dt-buttons, :scope > .dataTables_filter'),
      function (old) { old.remove(); }
    );
    row.classList.add('cn-table-toolbar');
    if (buttons) row.insertBefore(buttons, row.firstChild);
    if (search) row.appendChild(search);
  }
  if (window.jQuery) window.jQuery(document).on('init.dt', gather);
})();
