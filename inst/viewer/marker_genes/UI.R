##----------------------------------------------------------------------------##
## Tab: Marker genes
##----------------------------------------------------------------------------##

## Gene panel beside the table. Static: the page script below fills it from the
## overview's JSON when a volcano point or a table row is clicked.
marker_genes_panel <- tags$aside(
  id = "marker_genes_panel",
  class = "cn-mk-panel",
  `aria-label` = "Gene details",
  `aria-live` = "polite",
  div(class = "cn-mk-panel-inner")
)

marker_genes_script <- tags$script(HTML(
  "
(function () {
  var TAB = 'shiny-tab-markerGenes';
  var SELECT = 'marker_genes_table_select_group_level';
  var openKey = null;
  var dataNode = null;
  var data = null;

  function root() { return document.getElementById(TAB); }
  function layout() { var r = root(); return r && r.querySelector('.cerebro-result-layout'); }
  function panel() { return document.getElementById('marker_genes_panel'); }

  function readData() {
    var r = root();
    var node = r && r.querySelector('.cn-mk-data');
    if (node !== dataNode) {
      dataNode = node;
      data = null;
      if (node) {
        try { data = JSON.parse(node.textContent); } catch (e) { data = null; }
        if (data) {
          data.fraction = data.rows.every(function (row) {
            return !('pct1' in row) || row.pct1 <= 1;
          });
        }
      }
    }
    return data;
  }
  function rowByKey(key) {
    var d = readData();
    if (!d) return null;
    for (var i = 0; i < d.rows.length; i++) if (d.rows[i].key === key) return d.rows[i];
    return null;
  }

  // The table's own header (the group band is a separate thead before it).
  function tableHead() {
    var r = root();
    return r && (
      r.querySelector('#marker_genes_table .dataTables_scrollHead thead:not(.cn-colgroup-head)') ||
      r.querySelector('#marker_genes_table table.dataTable thead:not(.cn-colgroup-head)')
    );
  }
  // The row of column names, not the filter row (its cells are <td>) below it.
  function namesRow(head) {
    if (!head) return null;
    var rows = head.children;
    for (var i = 0; i < rows.length; i++) if (rows[i].querySelector('th')) return rows[i];
    return null;
  }
  // Headers show a column's name with spaces for underscores (prettifyTable()).
  function shown(name) { return String(name == null ? '' : name).replace(/_/g, ' ').trim(); }
  function headerNames() {
    var row = namesRow(tableHead());
    if (!row) return [];
    return Array.prototype.map.call(row.children, function (th) { return th.textContent.trim(); });
  }
  // The key of a table row: its gene, and its group when the table is grouped.
  function keyOfRow(tr) {
    var d = readData();
    if (!d || !tr || !tr.children.length) return null;
    var names = headerNames();
    var gi = names.indexOf(shown(d.columns.gene));
    if (gi < 0 || !tr.children[gi]) return null;
    var gene = tr.children[gi].textContent.trim();
    if (!d.group_column) return gene;
    var ci = names.indexOf(shown(d.group_column));
    if (ci >= 0 && tr.children[ci]) return tr.children[ci].textContent.trim() + '\\t' + gene;
    for (var i = 0; i < d.rows.length; i++) if (d.rows[i].gene === gene) return d.rows[i].key;
    return null;
  }

  // A band above the column names groups them. It follows the visible
  // columns, in their current order. It is a thead of its own before the
  // table's header: DataTables and ColReorder work on every row of their
  // header (sizing copies, moving the n-th cell of each row), so a row added
  // there breaks column visibility and reordering.
  function markerColumnGroup(name) {
    name = name.toLowerCase();
    if (/adj|surface/.test(name)) return 'Significance & localization';
    if (/^pct|pct[.]|percent/.test(name)) return 'Detection frequency';
    if (/p[_ ]?val|log|fc/.test(name)) return 'Statistics';
    return 'Identification';
  }
  function markerColumnGroups() {
    var r = root();
    var head = tableHead();
    var bands = r ? r.querySelectorAll('#marker_genes_table thead.cn-colgroup-head') : [];
    var names = namesRow(head);
    var spans = [];
    if (names) {
      Array.prototype.forEach.call(names.children, function (th) {
        var g = markerColumnGroup(th.textContent.trim());
        var last = spans[spans.length - 1];
        if (last && last.g === g) last.n++; else spans.push({ g: g, n: 1 });
      });
    }
    var key = spans.map(function (s) { return s.g + ':' + s.n; }).join('|');
    if (bands.length === 1 && head && head.previousElementSibling === bands[0] &&
        bands[0].getAttribute('data-key') === key) return;
    Array.prototype.forEach.call(bands, function (b) { b.parentNode.removeChild(b); });
    if (!spans.length) return;
    var band = document.createElement('thead');
    band.className = 'cn-colgroup-head';
    band.setAttribute('data-key', key);
    var tr = document.createElement('tr');
    tr.className = 'cn-colgroup';
    spans.forEach(function (s) {
      var th = document.createElement('th');
      th.colSpan = s.n;
      th.appendChild(el('span', 'cn-colgroup-label', s.g));
      tr.appendChild(th);
    });
    band.appendChild(tr);
    head.parentNode.insertBefore(band, head);
  }

  function fmtP(x) { return x === 0 ? '0' : Number(x).toExponential(2); }
  function fmtPct(x, fraction) { return (fraction ? x * 100 : x).toFixed(2) + '%'; }
  function el(tag, cls, text) {
    var node = document.createElement(tag);
    if (cls) node.className = cls;
    if (text != null) node.textContent = text;
    return node;
  }

  function adjustTables() {
    setTimeout(function () {
      if (window.jQuery && jQuery.fn.dataTable) {
        jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
      }
    }, 280);
  }

  function markSelection() {
    var r = root();
    if (!r) return;
    r.querySelectorAll('.cn-mk-pt.is-selected').forEach(function (p) { p.classList.remove('is-selected'); });
    r.querySelectorAll('#marker_genes_table tr.cn-mk-row-selected').forEach(function (tr) {
      tr.classList.remove('cn-mk-row-selected');
    });
    if (!openKey) return;
    r.querySelectorAll('.cn-mk-pt').forEach(function (p) {
      if (p.getAttribute('data-key') === openKey) p.classList.add('is-selected');
    });
    r.querySelectorAll('#marker_genes_table .dataTables_scrollBody tbody tr').forEach(function (tr) {
      if (keyOfRow(tr) === openKey) tr.classList.add('cn-mk-row-selected');
    });
  }

  function close() {
    if (!openKey) return;
    openKey = null;
    var l = layout();
    if (l) l.classList.remove('is-inspecting');
    markSelection();
    adjustTables();
  }

  function open(key) {
    var d = readData();
    var row = rowByKey(key);
    var p = panel();
    if (!d || !row || !p) return;
    var wasOpen = !!openKey;
    openKey = key;
    var inner = p.querySelector('.cn-mk-panel-inner');
    inner.textContent = '';

    var head = el('div', 'cn-mk-panel-head');
    var title = el('div');
    title.appendChild(el('div', 'cn-mk-panel-gene', row.gene));
    var meta = [];
    if (d.group_column && row.group != null) meta.push(d.group_column + ': ' + row.group);
    meta.push('rank ' + row.rank + ' of ' + d.total + ' by ' + d.columns.padj);
    title.appendChild(el('div', 'cn-mk-panel-meta', meta.join(' \\u00b7 ')));
    head.appendChild(title);
    var x = el('button', 'cn-mk-panel-close', '\\u00d7');
    x.type = 'button';
    x.setAttribute('aria-label', 'Close gene panel');
    head.appendChild(x);
    inner.appendChild(head);

    var stats = el('div', 'cn-mk-panel-stats');
    [[d.columns.logfc, Number(row.logfc).toFixed(3)], [d.columns.padj, fmtP(row.padj)]].forEach(function (s) {
      var box = el('div', 'cn-mk-panel-stat');
      box.appendChild(el('span', 'cn-mk-panel-stat-label', s[0]));
      box.appendChild(el('span', 'cn-mk-panel-stat-value', s[1]));
      stats.appendChild(box);
    });
    inner.appendChild(stats);

    if ('pct1' in row || 'pct2' in row) {
      var pct = el('div', 'cn-mk-panel-pct');
      [['pct1', d.columns.pct1], ['pct2', d.columns.pct2]].forEach(function (pair) {
        if (!(pair[0] in row)) return;
        var value = row[pair[0]];
        var share = d.fraction ? value : value / 100;
        var line = el('div', 'cn-mk-pct-row');
        line.appendChild(el('span', 'cn-mk-pct-label', pair[1]));
        var track = el('span', 'cn-mk-pct-track');
        var fill = el('span', 'cn-mk-pct-fill ' + pair[0]);
        fill.style.width = Math.max(0, Math.min(1, share)) * 100 + '%';
        track.appendChild(fill);
        line.appendChild(track);
        line.appendChild(el('span', 'cn-mk-pct-value', fmtPct(value, d.fraction)));
        pct.appendChild(line);
      });
      inner.appendChild(pct);
    }
    if ('surface' in row) {
      inner.appendChild(el('div', 'cn-mk-panel-flag', d.columns.surface + ': ' + row.surface));
    }
    var go = el('button', 'btn btn-primary btn-sm cn-mk-open-gene', 'Show in Gene expression');
    go.type = 'button';
    go.setAttribute('data-gene', row.gene);
    inner.appendChild(go);

    var l = layout();
    if (l) l.classList.add('is-inspecting');
    markSelection();
    if (!wasOpen) adjustTables();
  }

  // Full screen takes the whole page, so its heading (and this button to
  // leave again) and the method controls stay in view.
  function toggleFullscreen() {
    var r = root();
    if (!r) return;
    if (document.fullscreenElement) document.exitFullscreen();
    else if (r.requestFullscreen) r.requestFullscreen().catch(function () {});
  }
  function syncFullscreen() {
    var button = document.getElementById('marker_genes_fullscreen');
    if (!button) return;
    if (!document.fullscreenEnabled) { button.style.display = 'none'; return; }
    var on = !!document.fullscreenElement && document.fullscreenElement === root();
    button.setAttribute('aria-pressed', on ? 'true' : 'false');
    var icon = button.querySelector('i');
    if (icon) {
      icon.classList.toggle('fa-expand', !on);
      icon.classList.toggle('fa-compress', on);
    }
  }

  // The volcano as a PNG: the inline SVG with its CSS-given look copied onto
  // each element, drawn at twice its size on the well's background.
  var EXPORT_STYLES = ['fill', 'fill-opacity', 'stroke', 'stroke-width', 'stroke-opacity',
    'stroke-dasharray', 'opacity', 'visibility', 'display', 'font-family', 'font-size', 'font-weight',
    'font-style', 'r'];
  function volcano() { var r = root(); return r && r.querySelector('.cn-mk-volcano-svg'); }
  function syncExport() {
    var button = document.getElementById('marker_genes_export');
    if (button) button.disabled = !volcano();
  }

  // The server draws the volcano for a 720 x 220 box; the well is as tall as
  // the figures beside it (or full screen), so the plot is laid out again at
  // the size CSS gives it, from the data values each element carries: points
  // stay round and text keeps its size instead of the picture being scaled.
  function layoutVolcano() {
    var svg = volcano();
    if (!svg || !svg.getAttribute('data-x-range')) return;
    var w = svg.clientWidth, h = svg.clientHeight;
    if (w < 60 || h < 60) return;
    var xr = svg.getAttribute('data-x-range').split(' ').map(Number);
    var ymax = Number(svg.getAttribute('data-y-max'));
    var m = svg.getAttribute('data-margin').split(' ').map(Number); // t r b l
    if (xr.length !== 2 || !(xr[1] > xr[0]) || !(ymax > 0) || m.length !== 4) return;
    var right = w - m[1], bottom = h - m[2];
    function px(v) { return m[3] + (v - xr[0]) / (xr[1] - xr[0]) * (right - m[3]); }
    function py(v) { return bottom - v / ymax * (bottom - m[0]); }
    function num(el, name) { return Number(el.getAttribute(name)); }
    function set(el, name, value) { el.setAttribute(name, value.toFixed(1)); }
    svg.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
    svg.querySelectorAll('.cn-mk-pt').forEach(function (el) {
      set(el, 'cx', px(num(el, 'data-vx')));
      set(el, 'cy', py(num(el, 'data-vy')));
    });
    // Labels in the server's order (most significant first); one that would
    // overlap a label already placed at this size is hidden.
    var placed = [];
    svg.querySelectorAll('.cn-mk-pt-label').forEach(function (el) {
      var x = px(num(el, 'data-vx'));
      // A label that would run past the right edge sits left of its point.
      var flip = x + 5 + 7 * el.textContent.length > right;
      set(el, 'x', flip ? x - 5 : x + 5);
      set(el, 'y', py(num(el, 'data-vy')) - 4);
      el.setAttribute('text-anchor', flip ? 'end' : 'start');
      el.style.display = '';
      var box = el.getBBox();
      var clash = placed.some(function (b) {
        return box.x < b.x + b.width + 2 && b.x < box.x + box.width + 2 &&
          box.y < b.y + b.height && b.y < box.y + box.height;
      });
      if (clash) el.style.display = 'none'; else placed.push(box);
    });
    svg.querySelectorAll('.cn-mk-axis, .cn-mk-grid').forEach(function (el) {
      var y = py(num(el, 'data-vy'));
      set(el, 'x1', m[3]); set(el, 'x2', right); set(el, 'y1', y); set(el, 'y2', y);
    });
    svg.querySelectorAll('.cn-mk-tick[data-vx]').forEach(function (el) {
      set(el, 'x', px(num(el, 'data-vx'))); set(el, 'y', bottom + 15);
    });
    svg.querySelectorAll('.cn-mk-tick[data-vy]').forEach(function (el) {
      set(el, 'x', m[3] - 6); set(el, 'y', py(num(el, 'data-vy')) + 3);
    });
    var xTitle = svg.querySelector('[data-axis=x]');
    if (xTitle) { set(xTitle, 'x', (m[3] + right) / 2); set(xTitle, 'y', h - 4); }
    var yTitle = svg.querySelector('[data-axis=y]');
    if (yTitle) {
      var middle = (m[0] + bottom) / 2;
      set(yTitle, 'y', middle);
      yTitle.setAttribute('transform', 'rotate(-90 14 ' + middle.toFixed(1) + ')');
    }
  }
  var volcanoObserver = window.ResizeObserver ? new ResizeObserver(function () {
    window.requestAnimationFrame(layoutVolcano);
  }) : null;
  function watchVolcano() {
    var svg = volcano();
    if (!svg) return;
    if (volcanoObserver && !svg.getAttribute('data-observed')) {
      svg.setAttribute('data-observed', 'true');
      volcanoObserver.observe(svg);
    }
    layoutVolcano();
  }
  function exportVolcano() {
    var svg = volcano();
    if (!svg) return;
    var rect = svg.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    var copy = svg.cloneNode(true);
    var src = svg.querySelectorAll('*'), dst = copy.querySelectorAll('*');
    for (var i = 0; i < src.length; i++) {
      var cs = getComputedStyle(src[i]);
      dst[i].setAttribute('style', EXPORT_STYLES.map(function (p) {
        var value = cs.getPropertyValue(p);
        return value ? p + ':' + value : '';
      }).filter(Boolean).join(';'));
    }
    // Labels may run past the viewBox (the SVG shows its overflow): widen the
    // picture to everything drawn, plus a small margin.
    var vb = svg.viewBox.baseVal, box = svg.getBBox(), pad = 4;
    var x0 = Math.min(vb.x, box.x) - pad, y0 = Math.min(vb.y, box.y) - pad;
    var x1 = Math.max(vb.x + vb.width, box.x + box.width) + pad;
    var y1 = Math.max(vb.y + vb.height, box.y + box.height) + pad;
    var unit = rect.width / vb.width;
    var width = (x1 - x0) * unit, height = (y1 - y0) * unit;
    copy.setAttribute('viewBox', [x0, y0, x1 - x0, y1 - y0].join(' '));
    copy.setAttribute('width', width);
    copy.setAttribute('height', height);
    var well = svg.closest('.cn-mk-volcano') || document.body;
    var background = getComputedStyle(well).backgroundColor;
    if (!background || background === 'transparent' || background === 'rgba(0, 0, 0, 0)') {
      background = '#fff';
    }
    var active = root().querySelector('.cn-mk-rail-btn.is-active');
    var level = active && active.getAttribute('data-level');
    var name = 'marker_genes' + (level ? '_' + level.replace(/[^A-Za-z0-9_]+/g, '_') : '') + '.png';
    var url = URL.createObjectURL(new Blob(
      [new XMLSerializer().serializeToString(copy)],
      { type: 'image/svg+xml;charset=utf-8' }
    ));
    var img = new Image();
    img.onload = function () {
      var scale = 2, canvas = document.createElement('canvas');
      canvas.width = Math.ceil(width * scale);
      canvas.height = Math.ceil(height * scale);
      var ctx = canvas.getContext('2d');
      ctx.fillStyle = background;
      ctx.fillRect(0, 0, canvas.width, canvas.height);
      ctx.scale(scale, scale);
      ctx.drawImage(img, 0, 0, width, height);
      URL.revokeObjectURL(url);
      canvas.toBlob(function (png) {
        if (!png) return;
        var link = document.createElement('a');
        link.href = URL.createObjectURL(png);
        link.download = name;
        document.body.appendChild(link);
        link.click();
        link.parentNode.removeChild(link);
        setTimeout(function () { URL.revokeObjectURL(link.href); }, 1000);
      }, 'image/png');
    };
    img.onerror = function () { URL.revokeObjectURL(url); };
    img.src = url;
  }

  function showGene(gene) {
    var attempts = 0;
    (function apply() {
      var element = document.getElementById('expression_genes_input');
      var selectize = element && element.selectize;
      if (!window.CerebroGeneSelector || !window.CerebroGeneSelector.ready(selectize)) {
        if (++attempts < 600) setTimeout(apply, 50);
        return;
      }
      var option = {};
      option[selectize.settings.valueField] = gene;
      option[selectize.settings.labelField] = gene;
      selectize.addOption(option);
      selectize.setValue([gene]);
    })();
  }

  function selectLevel(level) {
    var select = document.getElementById(SELECT);
    if (!select) return;
    if (select.selectize) {
      select.selectize.setValue(level);
    } else if (window.jQuery) {
      jQuery(select).val(level).trigger('change');
    }
  }

  document.addEventListener('click', function (event) {
    var r = root();
    if (!r || !r.contains(event.target)) return;
    if (event.target.closest('#marker_genes_fullscreen')) { toggleFullscreen(); return; }
    if (event.target.closest('#marker_genes_export')) { exportVolcano(); return; }
    var rail = event.target.closest('.cn-mk-rail-btn');
    if (rail) {
      r.querySelectorAll('.cn-mk-rail-btn').forEach(function (b) {
        b.classList.toggle('is-active', b === rail);
        b.setAttribute('aria-pressed', b === rail ? 'true' : 'false');
      });
      close();
      selectLevel(rail.getAttribute('data-level'));
      return;
    }
    var point = event.target.closest('.cn-mk-pt');
    if (point) {
      var key = point.getAttribute('data-key');
      key === openKey ? close() : open(key);
      return;
    }
    if (event.target.closest('.cn-mk-panel-close')) { close(); return; }
    var go = event.target.closest('.cn-mk-open-gene');
    if (go && window.Shiny) {
      var gene = go.getAttribute('data-gene');
      if (document.fullscreenElement) document.exitFullscreen();
      // The server opens the tab; the gene goes in once that tab's selector
      // has its gene list (it is built the first time the tab opens).
      Shiny.setInputValue(
        'marker_genes_open_gene',
        { gene: gene, at: Date.now() },
        { priority: 'event' }
      );
      showGene(gene);
      return;
    }
    var tr = event.target.closest('#marker_genes_table .dataTables_scrollBody tbody tr');
    if (tr) {
      var rowKey = keyOfRow(tr);
      if (rowKey) rowKey === openKey ? close() : open(rowKey);
    }
  });

  // Hovering a table row lights its point in the strip.
  document.addEventListener('mouseover', function (event) {
    var r = root();
    if (!r || !r.contains(event.target)) return;
    var tr = event.target.closest('#marker_genes_table .dataTables_scrollBody tbody tr');
    var key = tr ? keyOfRow(tr) : null;
    r.querySelectorAll('.cn-mk-pt').forEach(function (p) {
      p.classList.toggle('is-hover', !!key && p.getAttribute('data-key') === key);
    });
  });

  // Tables measure their columns again once the page has its new size.
  document.addEventListener('fullscreenchange', function () {
    syncFullscreen();
    adjustTables();
    layoutVolcano();
  });
  syncFullscreen();

  document.addEventListener('keydown', function (event) {
    if (event.key === 'Escape' && openKey) close();
  });

  if (window.jQuery) {
    // Modals live outside the page, so they would open behind full screen.
    jQuery(document).on('show.bs.modal', function () {
      if (document.fullscreenElement) document.exitFullscreen();
    });
    // A new overview (other subgroup, method or data set) keeps the panel only
    // while its row is still there; a redrawn table page gets its mark back.
    jQuery(document).on('shiny:value', function (event) {
      if (event.name !== 'marker_genes_overview_UI') return;
      setTimeout(function () {
        if (openKey && !rowByKey(openKey)) close(); else markSelection();
        syncExport();
        watchVolcano();
      }, 0);
    });
    jQuery(document).on(
      'draw.dt column-visibility.dt column-reorder.dt column-sizing.dt',
      function () {
        setTimeout(function () { markerColumnGroups(); markSelection(); }, 0);
      }
    );
  }
})();
"
))

tab_marker_genes <- tabItem(
  tabName = "markerGenes",
  shinyjs::inlineCSS(
    "
    #marker_genes_table .table th {
      text-align: center;
    }
    "
  ),
  cerebroResultPage(
    "Marker genes",
    "marker_genes_select_method_and_table_UI",
    "marker_genes_table_or_text_UI",
    "marker_genes_info",
    overview_id = "marker_genes_overview_UI",
    aside = marker_genes_panel,
    actions = tagList(
      tags$button(
        type = "button",
        class = "btn btn-default",
        id = "marker_genes_export",
        title = "Download the volcano plot as PNG",
        disabled = NA,
        icon("download"),
        "Export view"
      ),
      tags$button(
        type = "button",
        class = "btn btn-default",
        id = "marker_genes_fullscreen",
        title = "Full screen",
        `aria-label` = "Full screen",
        `aria-pressed` = "false",
        icon("expand")
      )
    )
  ),
  marker_genes_script
)
