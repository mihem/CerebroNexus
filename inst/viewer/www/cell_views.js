/* ==========================================================================
   Shared cell-view Canvas engine.

   Every modality is just a named 2-D layout of the SAME cells:
     umap    = expression embedding
     spatial = physical coordinates
     clone   = (clone expansion-rank, within-clone index)
   The engine renders one specialist view or N linked panels, each showing one
   "space", over a shared selection set keyed on CELL INDEX. Because selection
   is by cell index,
   brushing in any panel highlights the same cells in every other panel —
   across modalities — with no special-casing. This is the coordination fabric
   the paper claims, generalised so the immune repertoire is a first-class
   space (which a generic viewer cannot express).

   One full R->JS handoff per dataset (Shiny message "coordviews_data"); later
   palette edits travel as a small "coordviews_colors" patch. All interaction
   (brush, highlight, readout) is client-side and instant.

   All ids are `cv-`-prefixed; all styles scoped under `.coordviews-page`.
   ========================================================================== */
(function () {
  'use strict';

  // Shared by Spatial and Linked views; helpers never mutate saved presets.
  var backgrounds = window.CerebroBackgroundModel;
  var spatialImages = backgrounds.images, currentImage = backgrounds.currentImage;
  var backgroundStateKey = backgrounds.stateKey, imgKey = backgrounds.imageKey;
  var presetState = backgrounds.presetState, imageRenderState = backgrounds.renderState;

  var D = null;                 // the data bundle
  var linkedBundle = null;      // cached while a dedicated page owns the canvas
  // Specialist payloads and requests are scoped to one exact server-session
  // dataset load. A page id alone is not an identity: every data set has a
  // `spatial_projection`, and a late response from the previous one must never
  // be allowed to recreate that cache entry after a switch.
  var singleViews = {};
  var singleRequests = new Set();
  // The views this page has asked the server for, by singleRequestKey(): a
  // frame that came unasked (the Projection's, prepared while Data info is
  // read) is drawn from what the page kept, and asked for once when shown.
  var singleAsked = new Set();
  var singleResourceDescriptors = new Map();
  var singleDefaultResourceNames = new Map();
  var singleCategoryResourceDescriptors = new Map();
  var singleActive = null;      // plot id currently using the shared surface
  var singleIndexCells = null;  // cells array behind the cached barcode index
  var singleIndexMap = null;
  // Last barcode (core aux) message per view. A render whose cells match a
  // delivered one names it in data.aux_reuse, so it is not downloaded again.
  var singleAuxCache = {};
  var singleSpaceIds = [];      // one space, or one per gene in multi-panel mode
  // Every section panel of a Spatial grid frame, in frame order; empty for
  // any other view. singleSpaceIds holds the ones shown, in the order shown.
  var singleGridSpaces = [];
  var singleGridExtras = [];    // the grid frame's other panels (its embedding)
  var gridSyncing = false;      // a synced zoom is being copied to the others
  var singleSpaceModes = {};    // space id -> categorical/continuous colour mode
  var singleColorCache = new Map();
  var SINGLE_COLOR_CACHE_LIMIT = 4;
  var surfaceHome = null;       // original Linked Views panel/legend locations
  var linkedState = null;       // Linked workspace state while a single page owns the surface
  var pendingColorPatch = null; // palette received before its dataset bundle
  var progressiveRequestedKey = null;
  // The progressive primary bundle whose supplement has been asked for before
  // it is drawn (onBinaryData()): its frame stays concealed until the
  // supplement is merged, so it is drawn once, with the supplement.
  var awaitingSupplement = null;
  var assetCache = Object.create(null);
  var pendingAssets = new Set();
  var pendingCloneDetails = new Set();
  var pendingCloneSupplement = null;
  var deferredLinkedSupplements = [];
  var transportMetrics = {};
  var linkedRequestTiming = {};
  var singleTiming = Object.create(null);
  var panels = [];              // [{key, canvas, ctx, spaceId, W, H, sx, sy, lasso, drag, moved}]
  var gpuAcceleration = true;   // session preference, independent of data/page
  var sel = null;               // Set of selected cell indices (null = none)
  var selectionSource = null;   // label of the lens that created the active cohort
  var selectionSourceSpace = null; // space id of the lens that created it
  var pick = null;              // hovered/clicked cell index
  // Panel + cell of a PINNED tooltip: the one a click left in place, carrying the
  // Details and Close buttons. {null, null} when no tooltip is pinned.
  var pinnedTip = { panel: null, cell: null };
  // Cell under the cursor, wherever it is. The whole point of linked views is that
  // a cell is the SAME cell in every panel, so pointing at it in one has to mark it
  // in the others -- that is how the eye carries a position in the embedding over
  // to a position in tissue. Null when the cursor is not on a cell.
  var hoverCell = null;
  var hoverPanel = null;
  var cellTooltipsOn = true;
  var linkedHoverOn = true;
  var linkedBackgroundsOn = true;
  // The gene a reply is still wanted for. Set when one is asked for and cleared by
  // the reply, so a late answer for a gene the user has moved on from is dropped
  // rather than drawn under the current gene's name.
  var geneWanted = null;
  // Alignment is a property of a (section, background image) PAIR, not of the
  // workspace. One shared imgState meant the numbers followed the user from one
  // slide to another, which is how a calibration ended up describing an image it
  // was never made for. Keyed `section|imageId`; cleared with the data set, since
  // the ids belong to the object that produced them.
  var imgStates = {};
  // The background-image editor is one piece of markup mounted once per page
  // that has one, its element ids carrying the page's prefix. The engine drives
  // whichever editor belongs to the page on screen.
  function imgPrefix() { return singleActive === 'spatial_projection' ? 'sp' : 'cv'; }
  var IMG_ID_PATTERN = /^(cv|sp)-img-/;
  function imgId(name) { return imgPrefix() + '-img-' + name; }
  function bgId(name) { return imgPrefix() + '-bg-' + name; }
  function imageBarEl() {
    return $(imgPrefix() === 'sp' ? 'spatial_projection_image_ui' : 'coordviews_image_ui');
  }
  // Which background each section was last showing, so returning to a section
  // returns the view of it the user left, not merely its alignment. Keyed by
  // section name; cleared with the data set.
  var imgChoice = {};
  // The data set the current state belongs to. Compared against the incoming
  // bundle's identity to tell a new data set from a re-sent one.
  var dataShown = null;
  var wireToken = 0;
  // Guards the async decode: a fast switch could have an earlier image finish
  // loading after a later one and paint itself over the current choice.
  var imgToken = 0;
  // The visible spatial sections are independent spaces. Selection, colour and
  // filters are global; image choice/alignment stay on their own section. One of
  // them is active so the single alignment bar has an unambiguous target.
  var selectedSpatial = [];
  var activeSpatialId = null;
  var backgroundScopePulse = false;
  var spatialTemplate = null;
  // Panel key currently promoted as the primary lens, or null for equal overview.
  // Context lenses stay present and coordinated while the primary grows.
  var focusPanel = null;
  var selectMode = 'lasso';     // drag-select mode: 'lasso' (freeform) or 'box'
  // A small or touch screen scrolls the page under a finger on a plot, always
  // (touchDrag is false): the toolbar there is one button that opens the tools,
  // and a swipe down the page must not draw a lasso. Choosing a tool arms one-
  // finger drags (touchDrag); a box or lasso that has been drawn puts the page
  // back to scrolling, and pan or rotate stay armed until chosen again.
  var compactScreen = window.matchMedia
    ? window.matchMedia('(max-width: 768px), (pointer: coarse)') : null;
  var touchDrag = !(compactScreen && compactScreen.matches);
  function isCompact() { return !!(compactScreen && compactScreen.matches); }
  // Only a finger scrolls the page under a plot. A mouse in a narrow window
  // (which still gets the compact toolbar) drags as it always did, so there the
  // chosen tool stays highlighted.
  var coarsePointer = window.matchMedia ? window.matchMedia('(pointer: coarse)') : null;
  function isCoarse() { return !!(coarsePointer && coarsePointer.matches); }
  function markTouchDrag() {
    var root = document.documentElement;
    if (root) root.classList.toggle('cv-touch-drag', touchDrag);
  }
  function setTouchDrag(on) {
    touchDrag = !!on;
    markTouchDrag();
    syncModeButtons();
  }
  function closeToolbars(except) {
    Array.prototype.forEach.call(document.querySelectorAll('.cv-panebar.cv-bar-open'),
      function (bar) {
        if (bar === except) return;
        bar.classList.remove('cv-bar-open');
        setToolbarExpanded(bar, false);
      });
  }
  // The Tools button is in the pane's header or over its plot (barToggle()).
  function paneOf(bar) { return bar.closest('.cv-pane'); }
  function setToolbarExpanded(bar, open) {
    var pane = paneOf(bar);
    Array.prototype.forEach.call((pane || bar).querySelectorAll('.cv-bar-toggle'),
      function (b) { b.setAttribute('aria-expanded', open ? 'true' : 'false'); });
  }
  function barToggle(bar) {
    var pane = paneOf(bar);
    var all = (pane || bar).querySelectorAll('.cv-bar-toggle');
    for (var i = 0; i < all.length; i++) if (all[i].getClientRects().length) return all[i];
    return bar.querySelector('.cv-bar-toggle');
  }
  // Place the opened tools where they fit: under the button when the screen has
  // room below, over it when it does not, flush with the button's right edge
  // unless that runs off the left. Measured on every opening, against what the
  // screen shows now (the visual viewport, so a pinch-zoomed page counts).
  function placeToolbar(bar) {
    var panel = bar.querySelector('.cv-bar-items');
    var toggle = barToggle(bar);
    if (!panel || !toggle) return;
    panel.style.left = panel.style.top = panel.style.maxHeight = '';
    var vv = window.visualViewport, M = 8, GAP = 6;
    var x0 = vv ? vv.offsetLeft : 0, y0 = vv ? vv.offsetTop : 0;
    var x1 = x0 + (vv ? vv.width : window.innerWidth);
    var y1 = y0 + (vv ? vv.height : window.innerHeight);
    var t = toggle.getBoundingClientRect(), b = bar.getBoundingClientRect();
    var w = panel.offsetWidth, h = panel.offsetHeight;
    var left = t.right - w;
    if (left < x0 + M) left = t.left;
    left = Math.max(x0 + M, Math.min(left, x1 - M - w));
    var below = y1 - M - (t.bottom + GAP), above = t.top - GAP - (y0 + M);
    var top;
    if (h <= below) top = t.bottom + GAP;
    else if (h <= above) top = t.top - GAP - h;
    else if (below >= above) { top = t.bottom + GAP; panel.style.maxHeight = Math.max(80, below) + 'px'; }
    else { top = t.top - GAP - Math.min(h, above); panel.style.maxHeight = Math.max(80, above) + 'px'; }
    panel.style.left = (left - b.left) + 'px';
    panel.style.top = (top - b.top) + 'px';
  }
  var toolbarOpenedAt = 0;   // a scroll the opening itself causes must not close it
  function toggleToolbar(bar) {
    var open = !bar.classList.contains('cv-bar-open');
    closeToolbars(open ? bar : null);
    bar.classList.toggle('cv-bar-open', open);
    setToolbarExpanded(bar, open);
    if (open) { placeToolbar(bar); toolbarOpenedAt = Date.now(); }
  }
  function placeOpenToolbars() {
    Array.prototype.forEach.call(document.querySelectorAll('.cv-panebar.cv-bar-open'), placeToolbar);
  }
  // ---- where the Tools button sits ------------------------------------------
  // In the pane's header, right of Enlarge, while the title still fits whole
  // there (the button is then fixed). Otherwise it floats over the plot's top
  // right corner, and there it can be dragged out of the way of the data.
  function fitBarToggle(pane) {
    var head = pane && pane.querySelector('.cv-pane-head');
    var title = head && head.querySelector('.cv-ptitle');
    if (!title) return;
    if (!isCompact()) { pane.classList.remove('cv-bar-in-head'); return; }
    var was = pane.classList.contains('cv-bar-in-head');
    pane.classList.add('cv-bar-in-head');
    var fits = title.scrollWidth <= title.clientWidth + 1;
    if (!fits) pane.classList.remove('cv-bar-in-head');
    if (was !== fits) {
      var bar = pane.querySelector('.cv-panebar');
      if (bar && bar.classList.contains('cv-bar-open')) placeToolbar(bar);
    }
  }
  var fitFrame = 0;
  function fitBarToggles() {
    if (fitFrame) return;
    fitFrame = requestAnimationFrame(function () {
      fitFrame = 0;
      Array.prototype.forEach.call(document.querySelectorAll('.cv-pane'), fitBarToggle);
    });
  }
  var headObserver = null, observedHeads = typeof WeakSet === 'function' ? new WeakSet() : null;
  function observeBarHeads() {
    if (!window.ResizeObserver || !observedHeads) return;
    if (!headObserver) headObserver = new ResizeObserver(fitBarToggles);
    Array.prototype.forEach.call(document.querySelectorAll('.cv-pane-head'), function (head) {
      if (observedHeads.has(head)) return;
      observedHeads.add(head);
      headObserver.observe(head);
      var title = head.querySelector('.cv-ptitle');
      if (title) headObserver.observe(title);
    });
    fitBarToggles();
  }
  // Dragging the floating button. A drag ends in a click, which is not a tap.
  document.addEventListener('pointerdown', function (e) {
    var toggle = e.target && e.target.closest && e.target.closest('.cv-panebar .cv-bar-toggle');
    if (!toggle || !isCompact() || !e.isPrimary) return;
    var bar = toggle.closest('.cv-panebar'), wrap = bar.parentElement;
    if (!wrap) return;
    var start = {
      x: e.clientX, y: e.clientY, id: e.pointerId, moved: false,
      top: bar.offsetTop, right: wrap.clientWidth - bar.offsetLeft - bar.offsetWidth
    };
    function move(ev) {
      if (ev.pointerId !== start.id) return;
      var dx = ev.clientX - start.x, dy = ev.clientY - start.y;
      if (!start.moved && Math.hypot(dx, dy) < 6) return;
      if (!start.moved) { start.moved = true; closeToolbars(null); bar.classList.add('cv-bar-dragging'); }
      bar._cvDragged = true;
      var top = Math.max(0, Math.min(start.top + dy, wrap.clientHeight - bar.offsetHeight));
      var right = Math.max(0, Math.min(start.right - dx, wrap.clientWidth - bar.offsetWidth));
      bar.style.top = top + 'px'; bar.style.right = right + 'px';
    }
    function end(ev) {
      if (ev.pointerId !== start.id) return;
      window.removeEventListener('pointermove', move);
      window.removeEventListener('pointerup', end);
      window.removeEventListener('pointercancel', end);
      bar.classList.remove('cv-bar-dragging');
      if (start.moved) setTimeout(function () { bar._cvDragged = false; }, 60);
    }
    window.addEventListener('pointermove', move);
    window.addEventListener('pointerup', end);
    window.addEventListener('pointercancel', end);
  });
  function keepBarsInside() {
    Array.prototype.forEach.call(document.querySelectorAll('.cv-panebar'), function (bar) {
      var wrap = bar.parentElement;
      if (!wrap || !bar.style.top) return;
      bar.style.top = Math.max(0, Math.min(parseFloat(bar.style.top), wrap.clientHeight - bar.offsetHeight)) + 'px';
      bar.style.right = Math.max(0, Math.min(parseFloat(bar.style.right) || 0, wrap.clientWidth - bar.offsetWidth)) + 'px';
    });
  }
  if (compactScreen) {
    var onCompactChange = function () {
      touchDrag = !compactScreen.matches;
      if (!compactScreen.matches) closeToolbars(null);
      markTouchDrag(); syncModeButtons(); fitBarToggles();
    };
    if (compactScreen.addEventListener) compactScreen.addEventListener('change', onCompactChange);
    else if (compactScreen.addListener) compactScreen.addListener(onCompactChange);
  }
  markTouchDrag();
  // A press anywhere but the open toolbar puts it away, and so does scrolling
  // the page (the button moves, the opened tools would be left behind).
  document.addEventListener('pointerdown', function (e) {
    var target = e.target && e.target.closest ? e.target : null;
    var bar = target && target.closest('.cv-panebar');
    // The header's button belongs to the bar of its own pane.
    if (!bar && target && target.closest('.cv-head-toggle')) {
      var headPane = target.closest('.cv-pane');
      bar = headPane && headPane.querySelector('.cv-panebar');
    }
    closeToolbars(bar);
  }, true);
  document.addEventListener('scroll', function (e) {
    if (e.target && e.target.closest && e.target.closest('.cv-bar-items')) return;
    if (Date.now() - toolbarOpenedAt < 300) return;
    closeToolbars(null);
  }, { capture: true, passive: true });
  window.addEventListener('resize', function () { keepBarsInside(); placeOpenToolbars(); fitBarToggles(); });
  if (window.visualViewport) window.visualViewport.addEventListener('resize', placeOpenToolbars);
  // Trekker controls brought into Linked views (only when D.trekker is present):
  var dissolvePct = 0;          // % of least-confident nuclei to dissolve
  var dissolveThresh = null;    // conf value below which cells are hidden
  var evidenceOn = false;       // ring nuclei that carry positioning evidence
  var nicheRadius = 250;        // µm radius for the picked-nucleus niche readout
  var nicheSet = null;          // cell indices inside the picked nucleus's niche
  var colorBy = null;           // group name
  var DEFAULT_POINT_SIZE = 4;   // the size a view starts with when nothing configures one
  var ps = DEFAULT_POINT_SIZE;  // point diameter in CSS pixels
  var pointOpacity = 1;         // base draw opacity (no-selection view)
  var bordersOn = false;        // outline cell points in the active view
  var pictureOutlineOn = true;  // light outline on points over a dark picture
  var keepPlotsSquare = false;  // fluid rectangles use the workspace by default
  // A live user edit overrides Builder's per-spatial-section starting values.
  var pointSizeEdited = false;
  var pointOpacityEdited = false;
  var hidden = new Set();       // hidden level indices for the active group
  // Every selected embedding is an independent panel. Colour/filter/selection
  // state remains global, while viewport and 3-D rotation live on the panel.
  var selectedProjections = [];
  // The panels a page may show at once: 2 in a browser with no GPU until the
  // reader lifts the limit (CerebroPanelCap, cell_points_gpu.js); 0 for no limit.
  function panelCap() {
    return window.CerebroPanelCap ? window.CerebroPanelCap.cap() : 0;
  }
  var pctShow = 100;            // % of cells to render
  // The reader set "% of cells": every panel shows it, a section with an
  // author's own percentage too (panelPctMask()).
  var pctEdited = false;
  var sharedScatter = null;
  var scatterUserEdit = null;
  var scatterControlFields = {
    'cv-ps': 'point_size', 'cv-opacity': 'point_opacity',
    'cv-pct': 'percentage_cells_to_show',
    'ir_d_point_size': 'point_size', 'ir_d_alpha': 'point_opacity',
    'ir_d_percentage_cells_to_show': 'percentage_cells_to_show'
  };
  ['overview_projection', 'expression_projection', 'trajectory'].forEach(function (prefix) {
    ['point_size', 'point_opacity', 'percentage_cells_to_show'].forEach(function (field) {
      scatterControlFields[prefix + '_' + field] = field;
    });
  });
  // Spatial keeps its own point settings per section/ROI (never shared).
  var spatialPointFields = {
    'spatial_projection_point_size': 'point_size',
    'spatial_projection_point_opacity': 'point_opacity'
  };
  function sharedScatterValues() {
    return sharedScatter && sameDatasetContext(sharedScatter.dataset_context,
      currentDatasetContext()) ? sharedScatter.values : null;
  }
  function syncSharedScatter() {
    var values = sharedScatterValues();
    if (!values) return;
    if (linkedBundle) {
      linkedBundle.default_point_size = values.point_size;
      linkedBundle.default_point_opacity = values.point_opacity;
      linkedBundle.default_percentage_cells_to_show = values.percentage_cells_to_show;
    }
    if (linkedState && linkedState.view) Object.assign(linkedState.view.display, {
      point_size: values.point_size, point_opacity: values.point_opacity,
      percentage_cells: values.percentage_cells_to_show
    });
    // Spatial has its own section/ROI settings. Never apply projection edits.
    if (singleActive === 'spatial_projection') return;
    ps = values.point_size; pointOpacity = values.point_opacity;
    // Every caller built the mask for the current cells; an echo of the
    // drawn value keeps it.
    if ((!singleActive || singleClientPercentage()) &&
        pctShow !== values.percentage_cells_to_show) {
      pctShow = values.percentage_cells_to_show;
      pctEdited = true;
      rebuildPctMask();
    }
  }
  // Single views whose frame carries every cell and leaves "% of cells" to
  // the browser (Overview with a Viewer Pack).
  function singleClientPercentage() {
    var view = singleActive && singleView(singleActive);
    return !!(view && view.data && view.data.client_percentage);
  }
  // The IR display sliders set the shared scatter settings only for the
  // Clonal UMAP; on Paired Scatter they restyle that plot alone.
  function sharedScatterControl(id) {
    if (!/^ir_d_/.test(id)) return true;
    var inputs = window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$inputValues;
    var tab = inputs ? inputs.ir_tabs : null;
    return !tab || tab === 'Clonal UMAP';
  }
  var lastScatterEdit = 0, lastScatterEditContext = null;
  // The data set in which the reader moved a point-size slider: from then on
  // the size is theirs, also when it is the default's value.
  var pointSizeUserContext = null;
  function publishScatterEdit(field, value) {
    if (!field || !currentDatasetContext()) return;
    lastScatterEdit = Date.now();
    lastScatterEditContext = currentDatasetContext();
    if (field === 'point_size') pointSizeUserContext = lastScatterEditContext;
    var known = sharedScatterValues();
    var values = Object.assign({}, known || {});
    values[field] = value;
    if (known) sharedScatter = {dataset_context: currentDatasetContext(), values: values};
    Shiny.setInputValue('viewer_scatter_edit', {
      dataset_context: currentDatasetContext(), values: values,
      nonce: Date.now()
    }, {priority: 'event'});
  }
  var pctMask = null;           // Uint8Array subsample mask, or null (all shown)
  var groupFilter = {};         // groupName -> Set(allowed level idx); absent = all
  var spaceById = {};
  var resizeObserver = null;    // fires when the tab becomes visible / resizes
  var resizeObserverFrame = 0;
  var focusResizeTimer = null;
  var focusAnimating = false;
  // Each spatial instance owns `_imgEl`, `_imgReady`, `_imgState` and its image
  // identity. The alignment bar edits only activeSpatialId.

  function datasetContextApi() {
    return window.CerebroDatasetContext || null;
  }
  function currentDatasetContext() {
    var api = datasetContextApi();
    return api && api.current ? api.current() : null;
  }
  function currentDatasetContextKey() {
    var api = datasetContextApi();
    return api && api.key ? api.key(currentDatasetContext()) : '';
  }
  // Views are requested while their context is still pending. A frame that
  // arrives before the context is ready (the server already had the dataset,
  // as after a reconnect) cannot be drawn: forget its request, so the view is
  // requested again once the context is ready.
  function releaseEarlySingleRequest(message) {
    var api = datasetContextApi();
    if (!message || !message.id || !api || api.phase() !== 'pending' ||
        api.key(message.dataset_context) !== currentDatasetContextKey()) return;
    singleRequests.delete(singleRequestKey(message.id, message.dataset_context));
  }
  function datasetMessageFresh(message) {
    var api = datasetContextApi();
    return !!(api && api.accepts && api.accepts(message));
  }
  function sameDatasetContext(left, right) {
    var api = datasetContextApi();
    return !!(api && api.same && api.same(left, right));
  }
  function singleCacheKey(id, context) {
    var api = datasetContextApi();
    var contextKey = api && api.key
      ? api.key(context || currentDatasetContext()) : '';
    return id && contextKey ? contextKey + '\u0000' + id : '';
  }
  function singleView(id, context) {
    var cacheKey = singleCacheKey(id, context);
    return cacheKey ? singleViews[cacheKey] : null;
  }
  function singleRequestKey(id, context) {
    return singleCacheKey(id, context);
  }
  var canonicalIdentity = backgrounds.canonicalIdentity;

  // Categorical fallback palette (mirrors the app).
  var PAL = ['#636EFA', '#EF553B', '#00CC96', '#AB63FA', '#FFA15A', '#19D3F3',
    '#FF6692', '#B6E880', '#FF97FF', '#FECB52', '#2f6fd6', '#f97316',
    '#16a34a', '#9a5cd0', '#e05780', '#38b2ac', '#d97706', '#7bb0e8'];

  function updateCanvasDescription(p) {
    if (!p || !p.canvas || !p.description) return;
    var space = p.spaceId && spaceById[p.spaceId];
    var label = String((space && space.label) || 'Cell');
    var pointCount = D && Number(D.n) || 0;
    var selectedCount = sel ? sel.size : 0;
    var description = label + ' view with ' + pointCount + ' points; ' +
      selectedCount + ' selected.';
    p.canvas.setAttribute('role', 'img');
    p.canvas.setAttribute('aria-label', label + ' cell view');
    if (p.description.textContent !== description) {
      p.description.textContent = description;
    }
  }

  function prepareCanvasSemantics(p) {
    // Cloned panels inherit the original canvas' attributes. A description
    // belongs to this canvas, never to the panel it was cloned from.
    var descriptionId = p.canvas.id.replace(/^cv-cv-/, 'cv-description-');
    var description = document.getElementById(descriptionId);
    if (description && description.parentNode !== p.canvas.parentNode) description = null;
    if (!description) {
      description = document.createElement('span');
      description.id = descriptionId;
      description.className = 'sr-only';
      p.canvas.parentNode.insertBefore(description, p.canvas.nextSibling);
    }
    p.canvas.setAttribute('aria-describedby', descriptionId);
    p.description = description;
    if (p.mini) p.mini.setAttribute('aria-hidden', 'true');
    updateCanvasDescription(p);
  }

  // RGB co-expression: cells whose max channel is <= RGB_MIN form a light-grey
  // substrate; the rest blend FROM that grey toward their full-brightness hue by
  // intensity (max/255), so weak co-expression stays faint (≈grey). Cells above
  // threshold in all three channels are black so triple co-expression remains
  // visible on the white canvas. One threshold shared by colour and layering.
  var RGB_MIN = 28;
  var RGB_GREY_RGB = [217, 219, 222];
  var RGB_GREY = 'rgb(' + RGB_GREY_RGB.join(',') + ')';

  // Viridis anchors for continuous (single-gene) colouring.
  var VIR = [[68, 1, 84], [72, 40, 120], [62, 73, 137], [49, 104, 142],
    [38, 130, 142], [31, 158, 137], [53, 183, 121], [110, 206, 88],
    [181, 222, 43], [253, 231, 37]];
  function viridis(t) {
    t = Math.max(0, Math.min(1, t));
    var s = t * (VIR.length - 1), i = Math.floor(s), f = s - i;
    var a = VIR[i], b = VIR[Math.min(i + 1, VIR.length - 1)];
    return [Math.round(a[0] + (b[0] - a[0]) * f),
      Math.round(a[1] + (b[1] - a[1]) * f),
      Math.round(a[2] + (b[2] - a[2]) * f)];
  }
  // Continuous colouring builds a CSS colour per cell per draw; on a large data
  // set that is hundreds of thousands of string allocations per frame, on the
  // lasso-drag path. The ramp only has 256 distinct steps, so build them once.
  var VIR_CSS = (function () {
    var out = new Array(256);
    for (var k = 0; k < 256; k++) {
      var c = viridis(k / 255);
      out[k] = 'rgb(' + c[0] + ',' + c[1] + ',' + c[2] + ')';
    }
    return out;
  })();
  function viridisCss(t) {
    var k = Math.round(Math.max(0, Math.min(1, t)) * 255);
    return VIR_CSS[k];
  }
  var SINGLE_SCALES = {
    YlGnBu: ['#ffffd9', '#c7e9b4', '#41b6c4', '#225ea8', '#081d58'],
    YlOrRd: ['#ffffcc', '#fed976', '#fd8d3c', '#e31a1c', '#800026'],
    Blues: ['#f7fbff', '#c6dbef', '#6baed6', '#2171b5', '#08306b'],
    Greens: ['#f7fcf5', '#c7e9c0', '#74c476', '#238b45', '#00441b'],
    Reds: ['#fff5f0', '#fcbba1', '#fb6a4a', '#cb181d', '#67000d'],
    RdBu: ['#67001f', '#d6604d', '#f7f7f7', '#4393c3', '#053061'],
    Viridis: ['#440154', '#3b528b', '#21918c', '#5ec962', '#fde725']
  };
  function rgbChannels(color) {
    var value = cssColor(color, '#888888');
    if (value[0] === '#') {
      if (value.length === 4) value = '#' + value[1] + value[1] + value[2] +
        value[2] + value[3] + value[3];
      return [parseInt(value.slice(1, 3), 16), parseInt(value.slice(3, 5), 16),
        parseInt(value.slice(5, 7), 16)];
    }
    var match = value.match(/[\d.]+/g);
    return match ? match.slice(0, 3).map(Number) : [136, 136, 136];
  }
  function singlePalette(scale, reverse) {
    var raw = typeof scale === 'string' ? SINGLE_SCALES[scale] : scale;
    if (!Array.isArray(raw) || !raw.length) return null;
    var stops = Array.isArray(raw[0]) ? raw.map(function (item) {
      return [Number(item[0]), item[1]];
    }) : raw.map(function (color, index) {
      return [index / Math.max(1, raw.length - 1), color];
    });
    if (reverse) stops = stops.map(function (item) {
      return [1 - item[0], item[1]];
    }).sort(function (a, b) { return a[0] - b[0]; });
    var out = new Array(256), right = 1;
    for (var i = 0; i < 256; i++) {
      var t = i / 255;
      while (right < stops.length - 1 && t > stops[right][0]) right++;
      var left = stops[Math.max(0, right - 1)], next = stops[right];
      var span = next[0] - left[0], local = span > 0 ? (t - left[0]) / span : 0;
      var a = rgbChannels(left[1]), b = rgbChannels(next[1]);
      out[i] = 'rgb(' + [0, 1, 2].map(function (channel) {
        return Math.round(a[channel] + (b[channel] - a[channel]) * local);
      }).join(',') + ')';
    }
    return out;
  }

  function $(id) { return document.getElementById(id); }
  // Level names, column names and clonotype labels all come from the data set,
  // so everything interpolated into innerHTML goes through here.
  function esc(s) {
    return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;')
      .replace(/>/g, '&gt;').replace(/"/g, '&quot;').replace(/'/g, '&#39;');
  }
  // Colours reach a `style` attribute rather than a text node, and they are as
  // data-driven as the labels are: the group colours are seeded from the object
  // and only then made editable in Colour management. Escaping is the wrong tool
  // here -- `red;position:fixed;inset:0` never leaves the attribute, so nothing
  // needs quoting for it to append declarations of its own -- so a value that is
  // not a colour is replaced by one that is.
  //
  // The browser's own parser is the authority, but it has to be the RIGHT
  // parser. `CSS.supports('color', x)` answers "is this a legal value for the
  // CSS color property", which is a wider question: the CSS-wide keywords
  // (inherit, initial, unset, revert) and var(--x) all pass it and none of them
  // is a colour a canvas can paint. The strictest consumer here is the canvas,
  // so ask the canvas.
  //
  // Assigning an unparsable value to fillStyle is a no-op -- it keeps whatever
  // was there -- which is also the failure being defended against. Two different
  // sentinels turn that silence into an answer: a refused value reads back as
  // whichever sentinel preceded it, so the two reads disagree. One sentinel
  // could not tell a refusal apart from a colour that happens to equal it.
  var _colCtx = (function () {
    try {
      var el = document.createElement('canvas');
      el.width = 1; el.height = 1;
      return el.getContext('2d');
    } catch (e) { return null; }
  })();
  // Parsed colours by input string ('' when the canvas rejects it): per-cell
  // colours repeat, and each parse sets fillStyle four times.
  var cssColorCache = new Map();
  function cssColor(c, fallback) {
    var s = String(c == null ? '' : c).trim();
    var fb = fallback || '#888888';
    if (!_colCtx) {
      return /^#([0-9a-f]{3}|[0-9a-f]{4}|[0-9a-f]{6}|[0-9a-f]{8})$/i.test(s)
        ? s : fb;
    }
    var parsed = cssColorCache.get(s);
    if (parsed === undefined) {
      _colCtx.fillStyle = '#000000'; _colCtx.fillStyle = s;
      var a = _colCtx.fillStyle;
      _colCtx.fillStyle = '#ffffff'; _colCtx.fillStyle = s;
      parsed = a === _colCtx.fillStyle ? a : '';
      if (cssColorCache.size >= 65536) cssColorCache.clear();
      cssColorCache.set(s, parsed);
    }
    return parsed || fb;
  }
  // Validate every colour once, as the bundle lands, so no consumer has to
  // remember to. The canvas is why this is done here rather than at each sink:
  // it takes a colour per point per frame, which is no place for a parser call.
  function sanitiseColors(bundle) {
    ['groups', 'cat_extra'].forEach(function (k) {
      var m = bundle[k]; if (!m) return;
      Object.keys(m).forEach(function (g) {
        var cols = m[g] && m[g].colors; if (!cols) return;
        for (var i = 0; i < cols.length; i++) cols[i] = cssColor(cols[i]);
      });
    });
  }
  function fmt(n) { return (n == null || isNaN(n)) ? '—' : n.toLocaleString('en-US'); }
  function cellLabel(index) {
    return Array.isArray(D && D.cells) && D.cells[index] != null
      ? String(D.cells[index]) : 'Cell #' + (Number(index) + 1).toLocaleString('en-US');
  }
  // Human-facing label for a group key. Metadata columns keep their own names;
  // the server-synthesised expansion group gets a readable label.
  function groupLabel(g) { return g === 'clone_expansion' ? 'Clone Expansion' : g; }

  // ---- colouring sources ---------------------------------------------------
  // Shared colouring sources used by Linked and specialist cell views:
  //   D.groups    registered grouping variables — colour AND group filters
  //   D.cat_extra specialist categorical modes — colour only (no filter)
  //   D.fields    specialist continuous modes, including Trekker fields
  // Everything that reads a categorical colouring goes through catOf(), so the
  // two categorical sources never have to be special-cased at the call site.
  function catOf(name) {
    if (!D || !name) return null;
    var group = (D.groups && D.groups[name]) ||
      (D.cat_extra && D.cat_extra[name]);
    // Deferred descriptors expose labels before their per-cell codes arrive.
    // Readouts and selection must not treat these descriptors as usable data.
    return group && group.values && group.levels ? group : null;
  }
  // The categorical variable the composition readout summarises by: cell_type
  // when present, else the active categorical colouring, else the first one
  // available. colorBy may be a gene/RGB/field pseudo-mode that is not
  // categorical at all, so it is used only when catOf() resolves it.
  function compGroupName() {
    if (!D) return null;
    // The cells are coloured by it: the card reads like the plot.
    if (catOf(colorBy)) return colorBy;
    if (catOf('cell_type')) return 'cell_type';
    var k = D.groups ? Object.keys(D.groups).filter(catOf) : [];
    if (k.length) return k[0];
    var e = D.cat_extra ? Object.keys(D.cat_extra).filter(catOf) : [];
    return e.length ? e[0] : null;
  }
  // True value behind a field's quantised code (fields travel 0..scale to keep
  // the bundle small; min/max carry the real range).
  function fieldValue(fld, i) {
    if (fld.constantValue != null) return fld.constantValue;
    if (fld.raw && fld.raw[i] != null && !isNaN(fld.raw[i])) return fld.raw[i];
    var q = fld.v[i];
    if (q == null || isNaN(q)) return null;
    return fld.min + (q / (fld.scale || 255)) * (fld.max - fld.min);
  }
  // Compact display of a continuous value: integers plain, small values with
  // enough decimals to be meaningful (percent.mt 3.7, a score 0.042).
  function fmtVal(v) {
    if (v == null) return '—';
    var a = Math.abs(v);
    if (a >= 1000) return Math.round(v).toLocaleString('en-US');
    if (a >= 10) return v.toFixed(1);
    if (a >= 1) return v.toFixed(2);
    return v.toFixed(3);
  }

  // ---- occupancy of the unit box ------------------------------------------
  // Which parts of the box actually hold points, on a coarse lattice, plus a
  // summed-area table over it. The SAT answers "does this view rectangle contain
  // any point?" in four lookups no matter how much of the box the view spans —
  // which is what makes the check affordable on the per-mousemove pan path.
  var OCC = 64;
  function occIdx(v) {
    var i = Math.floor(v * OCC);
    return i < 0 ? 0 : (i > OCC - 1 ? OCC - 1 : i);
  }
  function occSAT(occ) {
    var W = OCC + 1, s = new Int32Array(W * W);
    for (var y = 0; y < OCC; y++) {
      for (var x = 0; x < OCC; x++) {
        s[(y + 1) * W + x + 1] = occ[y * OCC + x] +
          s[y * W + x + 1] + s[(y + 1) * W + x] - s[y * W + x];
      }
    }
    return s;
  }
  // Number of occupied cells in the inclusive lattice rectangle (clipped).
  function occCount(u, gx0, gy0, gx1, gy1) {
    var W = OCC + 1, s = u.sat;
    gx0 = Math.max(0, gx0); gy0 = Math.max(0, gy0);
    gx1 = Math.min(OCC - 1, gx1); gy1 = Math.min(OCC - 1, gy1);
    if (gx1 < gx0 || gy1 < gy0) return 0;
    return s[(gy1 + 1) * W + gx1 + 1] - s[gy0 * W + gx1 + 1] -
      s[(gy1 + 1) * W + gx0] + s[gy0 * W + gx0];
  }
  // Only cells lying ENTIRELY within the view count. A cell the view merely
  // clips can hold its points on the outside of that edge, which is exactly how
  // a "there is data here" answer ends up in front of a blank canvas. Requiring
  // full containment can only err the safe way — toward reporting no data — and
  // the lattice is fine enough (1/64) that even the tightest zoom still contains
  // whole cells.
  function viewHasData(u, cx, cy, span) {
    var h = span / 2;
    return occCount(u,
      Math.ceil((cx - h) * OCC), Math.ceil((cy - h) * OCC),
      Math.floor((cx + h) * OCC) - 1, Math.floor((cy + h) * OCC) - 1) > 0;
  }

  // ---- per-space unit normalisation ---------------------------------------
  // Every 2-D layout fills its fluid canvas by normalising x/y independently.
  // Spatial views recover one physical screen scale when project() letterboxes
  // their unit box; only rotatable 3-D embeddings keep one shared axis scale here.
  // The sections of a grid (cell_views.js, sharedSliceGeometry()) name
  // different cells of one frame: their unit positions share one pair of
  // arrays, each section writing only its own cells. `ok` stays the space's
  // own, and every reader of a position asks it first. A pair per section was
  // 35 MB each: 2 GB for the 59 sections of the Allen atlas.
  function unitArraysOf(space, n) {
    var shared = space._unitArrays;
    return shared && shared.nx.length === n ? shared : null;
  }
  function deferredUnitOf(space) {
    var xr = space.xRange, yr = space.yRange;
    if (space._fitToData || space.z || !Array.isArray(xr) || xr.length !== 2 ||
        !Array.isArray(yr) || yr.length !== 2) return null;
    var x0 = Math.min(Number(xr[0]), Number(xr[1]));
    var x1 = Math.max(Number(xr[0]), Number(xr[1]));
    var y0 = Math.min(Number(yr[0]), Number(yr[1]));
    var y1 = Math.max(Number(yr[0]), Number(yr[1]));
    if (![x0, x1, y0, y1].every(isFinite) || x0 === x1 || y0 === y1) return null;
    var n = space.x.length, dw = x1 - x0, dh = y1 - y0;
    var shared = unitArraysOf(space, n);
    return {
      nx: shared ? shared.nx : new Float32Array(n),
      ny: shared ? shared.ny : new Float32Array(n), nz: null,
      ok: new Uint8Array(n), x0: x0, y0: y0, k: 1 / dw, ky: 1 / dh,
      ox: 0, oy: 0, aspect: dw / dh,
      bx: { x0: 0, x1: 1, y0: 0, y1: 1 },
      occ: new Uint8Array(OCC * OCC), sat: null, cmx: 0.5, cmy: 0.5,
      _pending: { x: space.x, y: space.y }
    };
  }
  function unitOf(space) {
    var xs = space.x, ys = space.y, zs = space.z || null, n = xs.length;
    var xr = space.xRange, yr = space.yRange;
    // A spatial scene lists its cells; every other cell has no position.
    var cells = !zs && space._cells && space._cells.length <= n ? space._cells : null;
    var m = cells ? cells.length : n;
    // A linked spatial lens must use the current section's occupied extent as
    // its initial camera. Builder/editor viewports can still travel with the
    // data as coordinate metadata, but a viewport saved in a differently
    // shaped canvas must not shrink the tissue inside this panel. Dedicated
    // page adapters keep their explicit ranges because those are plot ranges,
    // not linked-workspace camera state.
    var fixedX = !space._fitToData && Array.isArray(xr) && xr.length === 2 &&
      isFinite(Number(xr[0])) && isFinite(Number(xr[1])) &&
      Number(xr[0]) !== Number(xr[1]);
    var fixedY = !space._fitToData && Array.isArray(yr) && yr.length === 2 &&
      isFinite(Number(yr[0])) && isFinite(Number(yr[1])) &&
      Number(yr[0]) !== Number(yr[1]);
    var x0 = fixedX ? Math.min(Number(xr[0]), Number(xr[1])) : Infinity;
    var x1 = fixedX ? Math.max(Number(xr[0]), Number(xr[1])) : -Infinity;
    var y0 = fixedY ? Math.min(Number(yr[0]), Number(yr[1])) : Infinity;
    var y1 = fixedY ? Math.max(Number(yr[0]), Number(yr[1])) : -Infinity;
    for (var c = 0; c < m; c++) {
      var i = cells ? cells[c] : c;
      var xv = xs[i], yv = ys[i];
      if (xv == null || yv == null || isNaN(xv) || isNaN(yv)) continue;
      if (!fixedX) { if (xv < x0) x0 = xv; if (xv > x1) x1 = xv; }
      if (!fixedY) { if (yv < y0) y0 = yv; if (yv > y1) y1 = yv; }
    }
    var dw = (x1 - x0) || 1, dh = (y1 - y0) || 1;
    var kx, ky, ox, oy;
    if (!zs) {
      kx = 1 / dw; ky = 1 / dh; ox = 0; oy = 0;
    } else {
      var k = 1 / Math.max(dw, dh);
      kx = k; ky = k; ox = (1 - dw * k) / 2; oy = (1 - dh * k) / 2;
    }
    var shared = zs ? null : unitArraysOf(space, n);
    var nx = shared ? shared.nx : new Float32Array(n);
    var ny = shared ? shared.ny : new Float32Array(n), ok = new Uint8Array(n);
    // ---- third dimension, when the embedding has one ----------------------
    // Normalised on the SAME scale as x/y (an embedding's axes are comparable,
    // so stretching one would misrepresent the shape), then the whole cloud is
    // scaled to fit inside the unit box's inscribed SPHERE. That is what makes
    // rotation safe: a cube's corners stick out of the box when you turn it, a
    // sphere never does, so no angle can throw points off the panel.
    var nz = null;
    if (zs) {
      var z0 = Infinity, z1 = -Infinity;
      for (i = 0; i < n; i++) {
        var zv = zs[i];
        if (zv == null || isNaN(zv)) continue;
        if (zv < z0) z0 = zv; if (zv > z1) z1 = zv;
      }
      if (!isFinite(z0)) { z0 = 0; z1 = 1; }
      nz = new Float32Array(n);
      var zmid = (z0 + z1) / 2, kz = kx;
      var rmax = 0;
      for (i = 0; i < n; i++) {
        var ax = xs[i], ay = ys[i], az = zs[i];
        if (ax == null || isNaN(ax) || ay == null || isNaN(ay)) continue;
        var ddx = (ax - x0) * kx + ox - 0.5;
        var ddy = (ay - y0) * ky + oy - 0.5;
        var ddz = (az == null || isNaN(az)) ? 0 : (az - zmid) * kz;
        var rr = ddx * ddx + ddy * ddy + ddz * ddz;
        if (rr > rmax) rmax = rr;
      }
      rmax = Math.sqrt(rmax) || 1;
      var shrink = 0.5 / rmax;                     // fit the inscribed sphere
      for (i = 0; i < n; i++) {
        var bx2 = xs[i], by2 = ys[i], bz2 = zs[i];
        if (bx2 == null || isNaN(bx2) || by2 == null || isNaN(by2)) continue;
        nz[i] = ((bz2 == null || isNaN(bz2)) ? 0 : (bz2 - zmid) * kz) * shrink;
      }
      // x/y shrink to match, applied in the main loop below
      space._shrink3 = shrink;
    }
    // Occupancy of a coarse lattice over the unit box, plus the centre of mass —
    // both used by clampView() to keep a panned view on actual data. A bounding
    // box cannot do that job: a UMAP fills its box very unevenly, so a view held
    // at a corner of the BOX can still show nothing at all.
    var occ = new Uint8Array(OCC * OCC), cmx = 0, cmy = 0, cnt = 0;
    var sh = nz ? space._shrink3 : 1;
    for (var cj = 0; cj < m; cj++) {
      var j = cells ? cells[cj] : cj;
      var a = xs[j], b = ys[j];
      if (a == null || isNaN(a) || b == null || isNaN(b)) { ok[j] = 0; continue; }
      // 3-D clouds shrink about the centre so x/y/z share one scale and the
      // whole thing sits inside the sphere that rotation is safe within.
      nx[j] = ((a - x0) * kx + ox - 0.5) * sh + 0.5;
      ny[j] = ((b - y0) * ky + oy - 0.5) * sh + 0.5;
      ok[j] = 1;
      cmx += nx[j]; cmy += ny[j]; cnt++;
      occ[occIdx(ny[j]) * OCC + occIdx(nx[j])] = 1;
    }
    // x0/y0/k/ox/oy let us map ARBITRARY data coords (e.g. image bounds) to the
    // same unit box the points use, so a background image aligns to the cells.
    // `ky` is retained separately because spatial data is normalised per axis,
    // then letterboxed inside its canvas without changing the panel geometry.
    //
    // `bx` is where the DATA actually lies inside the unit box. A 3-D cloud can
    // occupy less than [0,1] after its rotation-safe spherical fit, and clampView()
    // needs that real extent to keep a panned view on the data.
    return { nx: nx, ny: ny, nz: nz, ok: ok,
      x0: x0, y0: y0, k: kx, ky: ky, ox: ox, oy: oy,
      aspect: dw / dh,
      bx: nz
        ? { x0: 0, x1: 1, y0: 0, y1: 1 }   // rotatable: the sphere fills the box
        : { x0: ox, x1: ox + dw * kx, y0: oy, y1: oy + dh * ky },
      occ: occ, sat: occSAT(occ),
      cmx: cnt ? cmx / cnt : 0.5, cmy: cnt ? cmy / cnt : 0.5 };
  }

  // Trekker's endpoints use unrelated coordinate systems. Normalise each one
  // once, then interpolate in their shared unit box; normalising every mixed
  // raw frame would refit the cloud and visually cancel the transition.
  function transitionUnit(from, to, t) {
    var n = from.nx.length, nx = new Float32Array(n), ny = new Float32Array(n);
    var ok = new Uint8Array(n), occ = new Uint8Array(OCC * OCC);
    var cmx = 0, cmy = 0, cnt = 0;
    for (var i = 0; i < n; i++) {
      if (!from.ok[i] || !to.ok[i]) continue;
      nx[i] = from.nx[i] + (to.nx[i] - from.nx[i]) * t;
      ny[i] = from.ny[i] + (to.ny[i] - from.ny[i]) * t;
      ok[i] = 1; cmx += nx[i]; cmy += ny[i]; cnt++;
      occ[occIdx(ny[i]) * OCC + occIdx(nx[i])] = 1;
    }
    return {
      nx: nx, ny: ny, nz: null, ok: ok,
      aspect: from.aspect + (to.aspect - from.aspect) * t,
      bx: { x0: 0, x1: 1, y0: 0, y1: 1 },
      occ: occ, sat: occSAT(occ),
      cmx: cnt ? cmx / cnt : 0.5, cmy: cnt ? cmy / cnt : 0.5
    };
  }

  // Map a unit-box coord (nx, ny in [0,1]) to this panel's screen pixels,
  // applying the panel's optional zoom view (a centred sub-rectangle of the unit
  // box blown up to fill the panel). view=null is the identity — the default,
  // unchanged path. Used by the point loop, image bounds, and axis ticks alike,
  // so a zoomed panel stays internally consistent.
  function unitToScreen(p, nx, ny) {
    var v = p.view, zx, zy;
    if (v) { zx = (nx - v.cx) / v.span + 0.5; zy = (ny - v.cy) / v.span + 0.5; }
    else { zx = nx; zy = ny; }
    return [p._sox + zx * p._SX, p._soy + p._SY - zy * p._SY];
  }
  // Map a data-space (dx, dy) to this panel's screen pixels, using the same
  // transform the points use. Requires project(p) to have run.
  function dataToScreen(p, dx, dy) {
    var u = spaceById[p.spaceId] && spaceById[p.spaceId]._unit;
    if (!u || p._SX == null || p._SY == null) return null;
    var nx = (dx - u.x0) * u.k + u.ox;
    var ny = (dy - u.y0) * u.ky + u.oy;
    return unitToScreen(p, nx, ny);
  }

  // Per-cell RGB channels (0..255) + their max — the one source for both the
  // colour blend and the expressing test.
  function rgbAt(i) {
    var d = D.rgb, r = d && d.r ? d.r[i] : 0, g = d && d.g ? d.g[i] : 0,
      b = d && d.b ? d.b[i] : 0;
    return { r: r, g: g, b: b, m: Math.max(r, g, b) };
  }
  function rgbExpressing(i) { return rgbAt(i).m > RGB_MIN; }
  function rgbGpuColor(r, g, b) {
    r = r || 0; g = g || 0; b = b || 0;
    var m = Math.max(r, g, b), rr, gg, bb;
    if (m <= RGB_MIN) {
      rr = RGB_GREY_RGB[0]; gg = RGB_GREY_RGB[1]; bb = RGB_GREY_RGB[2];
    } else if (r > RGB_MIN && g > RGB_MIN && b > RGB_MIN) {
      rr = gg = bb = 0;
    } else {
      var t = m / 255;
      rr = Math.round(RGB_GREY_RGB[0] + (r / m * 255 - RGB_GREY_RGB[0]) * t);
      gg = Math.round(RGB_GREY_RGB[1] + (g / m * 255 - RGB_GREY_RGB[1]) * t);
      bb = Math.round(RGB_GREY_RGB[2] + (b / m * 255 - RGB_GREY_RGB[2]) * t);
    }
    return rr | (gg << 8) | (bb << 16) | (m > RGB_MIN ? 0x1000000 : 0);
  }

  // ---- colour of a cell under the active mode -----------------------------
  // Painting order for a CONTINUOUS colouring: ascending value, so the cells
  // carrying the signal land on top. Index order is arbitrary with respect to
  // expression, so without this a focus of high expression is at the mercy of
  // whichever low-expressing neighbours happen to come after it in the array --
  // they paint over it, and a real signal reads as absent. Categorical
  // colourings have no such order and keep the natural one.
  //
  // Cached per (data set, colouring, gene): the sort is over every cell and the
  // answer only changes when one of those does.
  var _ordD = null, _ordKey = null, _ordVal = null;
  function panelColorMode(p) {
    return p && p.colorBy ? p.colorBy : colorBy;
  }
  // The panel the page's own colouring belongs to: the first one that is not
  // the split's reference panel (coloured by the Split by column).
  function singleLeadId() {
    for (var i = 0; i < singleSpaceIds.length; i++) {
      var space = spaceById[singleSpaceIds[i]];
      if (!space || !space._splitRef) return singleSpaceIds[i];
    }
    return singleSpaceIds[0];
  }
  function quantisedOrder(vals, span) {
    var counts = new Uint32Array(span + 2), n = vals.length, i, bucket;
    for (i = 0; i < n; i++) {
      bucket = vals[i] == null || isNaN(vals[i])
        ? 0 : Math.max(0, Math.min(span, vals[i] | 0)) + 1;
      counts[bucket]++;
    }
    var offsets = new Uint32Array(counts.length), total = 0;
    for (i = 0; i < counts.length; i++) {
      offsets[i] = total;
      total += counts[i];
    }
    var order = new Uint32Array(n);
    for (i = 0; i < n; i++) {
      bucket = vals[i] == null || isNaN(vals[i])
        ? 0 : Math.max(0, Math.min(span, vals[i] | 0)) + 1;
      order[offsets[bucket]++] = i;
    }
    return order;
  }
  function paintOrder(p) {
    if (!D) return null;
    var mode = panelColorMode(p), f = fieldForMode(mode);
    var key = mode + '|' + (D.gene ? D.gene.gene : '') + '|' +
      !!(f && f.paintOrder !== false);
    if (_ordD === D && _ordKey === key) return _ordVal;
    var vals = null, span = 255;
    if (mode === GENE_MODE && D.gene) {
      vals = D.gene.v;
    } else if (f && f.paintOrder !== false) {
      vals = f.v; span = f.scale || 255;
    }
    // Expression fields keep full-precision values: match Seurat's ascending
    // order, with missing values first and stable ties. Quantised-only sources
    // retain their counting-sort path.
    var ord;
    if (vals && f && f.raw) {
      ord = rawPaintOrder(f.raw);
    } else {
      ord = vals ? quantisedOrder(vals, span) : null;
    }
    _ordD = D; _ordKey = key; _ordVal = ord;
    return ord;
  }

  // The full-precision order paintOrder() draws expression in: missing values
  // first in index order, then ascending value with ties in index order --
  // exactly what a comparator sort on (missing, value, index) gives, but as a
  // most-significant-digit bucket sort, so a 1.3M-cell colouring costs a few
  // linear passes instead of ~27M comparator calls. Each range handed down is
  // in ascending index order and the scatter is stable, so ties never need a
  // comparison; a range of one value is already in its final order.
  var RAW_ORDER_BUCKETS = 1024, RAW_ORDER_SMALL = 32, RAW_ORDER_DEPTH = 4;
  // A Float32Array of some thousand cells or more goes through a radix sort
  // on the float's bits instead: three stable passes of 11 bits each, ties
  // keeping index order by construction (a pass that every key agrees on is
  // skipped, so a mostly-zero gene costs fewer).
  var RAW_RADIX_MIN = 4096;
  function radixPaintOrder(raw) {
    var n = raw.length, order = new Uint32Array(n), missing = 0, i, v;
    for (i = 0; i < n; i++) if (raw[i] !== raw[i]) missing++;
    var m = n - missing, rest = 0, idx = new Uint32Array(m), keys = new Uint32Array(m);
    var bits = new Uint32Array(raw.buffer, raw.byteOffset, n), u;
    var h0 = new Uint32Array(2048), h1 = new Uint32Array(2048), h2 = new Uint32Array(2048);
    missing = 0;
    for (i = 0; i < n; i++) {
      v = raw[i];
      if (v !== v) { order[missing++] = i; continue; }
      // +0 and -0 are one value; a negative float sorts by its bits reversed.
      u = v === 0 ? 0x80000000 : (bits[i] >>> 31 ? ~bits[i] : bits[i] | 0x80000000) >>> 0;
      idx[rest] = i; keys[rest++] = u;
      h0[u & 2047]++; h1[(u >>> 11) & 2047]++; h2[u >>> 22]++;
    }
    var hists = [h0, h1, h2], src = idx, srcKeys = keys;
    var dst = new Uint32Array(m), dstKeys = new Uint32Array(m), pass, h, shift, total, j, c, k;
    for (pass = 0; pass < 3; pass++) {
      h = hists[pass]; shift = pass * 11;
      if (m === 0 || h[(srcKeys[0] >>> shift) & 2047] === m) continue;  // nothing moves
      for (j = 0, total = 0; j < 2048; j++) { c = h[j]; h[j] = total; total += c; }
      for (j = 0; j < m; j++) {
        k = (srcKeys[j] >>> shift) & 2047;
        dst[h[k]] = src[j]; dstKeys[h[k]++] = srcKeys[j];
      }
      v = src; src = dst; dst = v; v = srcKeys; srcKeys = dstKeys; dstKeys = v;
    }
    order.set(src, missing);
    return order;
  }
  function rawPaintOrder(raw) {
    if (raw instanceof Float32Array && raw.length >= RAW_RADIX_MIN) {
      return radixPaintOrder(raw);
    }
    var n = raw.length, order = new Uint32Array(n), missing = 0, rest, i, v;
    for (i = 0; i < n; i++) {
      v = raw[i];
      if (v == null || isNaN(v)) missing++;
    }
    rest = missing; missing = 0;
    for (i = 0; i < n; i++) {
      v = raw[i];
      if (v == null || isNaN(v)) order[missing++] = i; else order[rest++] = i;
    }
    var counts = [];
    for (i = 0; i < RAW_ORDER_DEPTH; i++) {
      counts.push(new Uint32Array(RAW_ORDER_BUCKETS));
    }
    sortRawRange(order, raw, missing, n, 0, new Uint32Array(n - missing), counts);
    return order;
  }
  function sortRawRange(order, raw, s, e, depth, scratch, counts) {
    var len = e - s, i, j, a, v, min = Infinity, max = -Infinity;
    if (len < 2) return;
    if (len <= RAW_ORDER_SMALL) {
      // Insertion sort; strict > keeps equal values in index order.
      for (i = s + 1; i < e; i++) {
        a = order[i]; v = raw[a];
        for (j = i - 1; j >= s && raw[order[j]] > v; j--) order[j + 1] = order[j];
        order[j + 1] = a;
      }
      return;
    }
    for (i = s; i < e; i++) {
      v = raw[order[i]];
      if (v < min) min = v;
      if (v > max) max = v;
    }
    if (min === max) return;
    var span = max - min;
    if (depth >= RAW_ORDER_DEPTH || !isFinite(span)) {
      order.subarray(s, e).sort(function (x, y) { return raw[x] - raw[y] || x - y; });
      return;
    }
    // Bucket = floor((value - min) / span * K), the top value folded into the
    // last bucket: monotone in the value (each step is), so concatenating the
    // buckets in order keeps the ascending order. Dividing first cannot
    // overflow, whatever the span.
    var K = Math.min(RAW_ORDER_BUCKETS, len >> 2), c = counts[depth], b, total = s, cnt;
    c.fill(0, 0, K);
    for (i = s; i < e; i++) {
      b = Math.floor((raw[order[i]] - min) / span * K);
      c[b < K ? b : K - 1]++;
    }
    for (b = 0; b < K; b++) { cnt = c[b]; c[b] = total; total += cnt; }
    for (i = s; i < e; i++) {
      a = order[i];
      b = Math.floor((raw[a] - min) / span * K);
      scratch[c[b < K ? b : K - 1]++ - s] = a;
    }
    order.set(scratch.subarray(0, len), s);
    // c[b] is now the end of bucket b.
    for (b = 0, i = s; b < K; b++) {
      if (c[b] - i > 1) sortRawRange(order, raw, i, c[b], depth + 1, scratch, counts);
      i = c[b];
    }
  }

  // ---- colour range --------------------------------------------------------
  // Fraction trimmed from EACH tail of a continuous colouring before it is
  // mapped onto viridis. Mapping the full min-max instead hands the top of the
  // scale to whichever cell happens to be the most extreme, and presses every
  // other one into the bottom few percent of the colour map, where differences
  // that matter are differences nobody can see. The trimmed values are not
  // hidden -- they saturate at the ends, and the colourbar says so.
  var colorClip = 0.01;
  var _clipD = null, _clipKey = null, _clipVal = null;
  function clipRange(p) {
    if (!D) return null;
    var mode = panelColorMode(p);
    var vals = null, span = 255, field = null;
    if (mode === GENE_MODE && D.gene) { vals = D.gene.v; span = 255; }
    else {
      field = fieldForMode(mode);
      if (field) { vals = field.v; span = field.scale || 255; }
    }
    if (!vals) return null;
    if (field && field.constantColor) return { lo: 0, hi: span };
    if (field && field.unclipped) return { lo: 0, hi: span };
    var key = mode + '|' + (D.gene ? D.gene.gene : '') + '|' + colorClip;
    if (_clipD === D && _clipKey === key) return _clipVal;
    var r;
    if (colorClip <= 0) {
      r = { lo: 0, hi: span };
    } else {
      // Histogram rather than a sort: the values arrive quantised into a known
      // number of steps, so the quantile is a running count over the bins and
      // costs one pass instead of n log n on every change.
      var bins = new Int32Array(span + 1), k = 0, i;
      for (i = 0; i < vals.length; i++) {
        var v = vals[i];
        if (v == null || isNaN(v)) continue;
        bins[Math.max(0, Math.min(span, v | 0))]++; k++;
      }
      if (!k) return (_clipD = D, _clipKey = key, _clipVal = { lo: 0, hi: span });
      var want = colorClip * k, acc = 0, lo = 0, hi = span;
      for (i = 0; i <= span; i++) { acc += bins[i]; if (acc >= want) { lo = i; break; } }
      acc = 0;
      for (i = span; i >= 0; i--) { acc += bins[i]; if (acc >= want) { hi = i; break; } }
      if (hi <= lo) { lo = 0; hi = span; }   // degenerate (constant) -- show it all
      r = { lo: lo, hi: hi };
    }
    _clipD = D; _clipKey = key; _clipVal = r;
    return r;
  }
  // Quantised value -> 0..1 across the active colour range.
  function clipT(v, span, range) {
    var r = range || _clipVal;
    if (!r) return v / span;
    if (r.hi <= r.lo) return 0;
    return Math.max(0, Math.min(1, (v - r.lo) / (r.hi - r.lo)));
  }

  // The continuous colouring of panel p as colorOf() computes it, per cell
  // value: the values, their scale, and the colour of each of the 256 steps.
  // `missing`: a missing value is painted '#e6e7ea' (fields, not genes). Null
  // for a categorical, RGB, constant or direct colouring.
  function continuousColours(p) {
    var mode = panelColorMode(p);
    if (mode === GENE_MODE) {
      return D.gene ? {
        values: D.gene.v, span: 255, range: clipRange(p), missing: false,
        colour: function (step) { return viridisCss(step / 255); }
      } : null;
    }
    if (mode === RGB_MODE) return null;
    var fld = fieldForMode(mode);
    if (!fld || fld.constantColor || fld.colors) return null;
    var palette = fld.palette;
    return {
      values: fld.v, span: fld.scale || 255, range: clipRange(p), missing: true,
      colour: function (step) {
        return palette ? palette[step] : viridisCss(step / 255);
      }
    };
  }

  function colorOf(i, p) {
    var mode = panelColorMode(p);
    if (mode === GENE_MODE) {
      if (!D.gene) return '#dcdcdc';
      return viridisCss(clipT(D.gene.v[i], 255, clipRange(p)));
    }
    if (mode === RGB_MODE) {
      var e = rgbAt(i);
      if (e.m <= RGB_MIN) return RGB_GREY;            // non-expressing → grey
      var rgb = rgbGpuColor(e.r, e.g, e.b);           // the GPU path's blend
      return 'rgb(' + (rgb & 255) + ',' + (rgb >> 8 & 255) + ',' + (rgb >> 16 & 255) + ')';
    }
    var fld = fieldForMode(mode);
    if (fld) {
      if (fld.constantColor) return fld.constantColor;
      // directColorField() already validated these colours.
      if (fld.colors) return fld.colors[i] || '#e6e7ea';
      var fv = fld.v[i];
      if (fv == null || isNaN(fv)) return '#e6e7ea';   // unpositioned / NA → faint
      var t = clipT(fv, fld.scale || 255, clipRange(p));
      return fld.palette ? fld.palette[Math.round(t * 255)] : viridisCss(t);
    }
    var g = catOf(mode);
    if (!g) return '#7b8794';   // nothing categorical to colour by → one colour
    var lv = g.values[i];
    if (lv < 0 || lv == null) return '#cccccc';
    var groupColour = (g.colors && g.colors[lv]) || PAL[lv % PAL.length];
    return legendDimmed(lv) ? legendDimColour(groupColour) : groupColour;
  }
  // Hovering a legend entry brings its group forward: every other group fades
  // to LEGEND_DIM over LEGEND_FADE_MS, and back when the pointer leaves the
  // legend. Large data sets and prefers-reduced-motion switch at once.
  var LEGEND_DIM = 0.15, LEGEND_FADE_MS = 120, LEGEND_FADE_MAX_CELLS = 100000;
  var legendFocus = null, legendFocusAlpha = 1, legendFocusFrame = null;
  function legendDimmed(level) {
    return legendFocus != null && legendFocusAlpha < 1 && level !== legendFocus;
  }
  function legendDimColour(colour) {
    var rgb = rgbChannels(colour);
    return 'rgba(' + rgb[0] + ',' + rgb[1] + ',' + rgb[2] + ',' + legendFocusAlpha + ')';
  }
  function setLegendFocus(level) {
    if (level != null && hidden.has(level)) level = null;
    if (level === legendFocus && (level == null || legendFocusAlpha === LEGEND_DIM)) return;
    var from = legendFocusAlpha, to = level == null ? 1 : LEGEND_DIM;
    if (level != null) legendFocus = level;
    if (legendFocusFrame && typeof cancelAnimationFrame === 'function') {
      cancelAnimationFrame(legendFocusFrame);
    }
    legendFocusFrame = null;
    var instant = typeof requestAnimationFrame !== 'function' || morphReduced() ||
      !D || D.n > LEGEND_FADE_MAX_CELLS;
    function land() {
      legendFocusAlpha = to;
      if (level == null) legendFocus = null;
    }
    if (instant) { land(); drawAll(); return; }
    var started = 0;
    function step(now) {
      if (!started) started = now;
      var t = Math.min(1, (now - started) / LEGEND_FADE_MS);
      // Steps of 0.05 keep the colour caches small.
      legendFocusAlpha = Math.round((from + (to - from) * t) * 20) / 20;
      if (t >= 1) land();
      drawAll();
      legendFocusFrame = t < 1 ? requestAnimationFrame(step) : null;
    }
    legendFocusFrame = requestAnimationFrame(step);
  }
  function visible(i, p) {
    var mode = panelColorMode(p);
    // The split's reference panel has its own colours, which the colour
    // legend's hidden groups do not name.
    var own = p && spaceById[p.spaceId];
    if (own && own._splitRef) return true;
    // Continuous modes never hide points (no categorical legend to toggle).
    if (mode === GENE_MODE || mode === RGB_MODE || fieldForMode(mode)) return true;
    var g = catOf(mode);
    if (!g) return true;
    return !hidden.has(g.values[i]);
  }
  // A cell is "active" when it survives the group filters AND the % subsample.
  // Inactive cells are drawn in no panel and are not selectable, matching the
  // Overview page's group-filter + "show % of cells" behaviour.
  function panelPctMask(p) {
    var space = p && spaceById[p.spaceId];
    if (singleActive || pctEdited || !isSpatialSpace(space)) return pctMask;
    var percentage = Number(space.builder_percentage_cells);
    if (!isFinite(percentage) || percentage >= 100) return null;
    if (!space._pctMask || space._pctMask.length !== D.n) {
      space._pctMask = percentageMask(D.n, percentage);
    }
    return space._pctMask;
  }
  function activeCell(i, p) {
    var mask = panelPctMask(p);
    if (mask && !mask[i]) return false;
    // Trekker: dissolve the least-confidently-positioned nuclei.
    if (dissolveThresh != null && D.trekker && D.trekker.conf) {
      var cf = D.trekker.conf[i];
      if (cf != null && cf < dissolveThresh) return false;
    }
    for (var gname in groupFilter) {
      if (!Object.prototype.hasOwnProperty.call(groupFilter, gname)) continue;
      var allowed = groupFilter[gname];
      if (!allowed) continue;
      var g = D.groups[gname];
      // A deferred group filters once its values arrive (requestDeferredGroup).
      if (g && g.values && !allowed.has(g.values[i])) return false;
    }
    return true;
  }
  // Threshold for the dissolve slider: the conf value at the dissolvePct-quantile
  // of positioned cells; cells below it are hidden.
  function rebuildDissolve() {
    dissolveThresh = null;
    if (!D || !D.trekker || !D.trekker.conf || dissolvePct <= 0) return;
    var vals = D.trekker._sortedConf;
    if (!vals) {
      vals = [];
      for (var i = 0; i < D.n; i++) {
        var c = D.trekker.conf[i];
        if (c != null && !isNaN(c)) vals.push(c);
      }
      vals.sort(function (a, b) { return a - b; });
      D.trekker._sortedConf = vals;
    }
    if (!vals.length) return;
    var k = Math.floor(vals.length * dissolvePct / 100);
    dissolveThresh = vals[Math.min(k, vals.length - 1)];
  }
  // Legend-visible AND filter-active — the single gate every render/hit-test uses.
  function shown(i, p) { return visible(i, p) && activeCell(i, p); }
  // Stable per-cell value in [0, 1): the same subset persists across
  // redraws/toggles, so lowering "% of cells" never reshuffles the view.
  function cellHash(i) { return (Math.imul(i + 1, 2654435761) >>> 0) / 4294967296; }
  function percentageMask(n, percentage) {
    var mask = new Uint8Array(n), thr = percentage / 100;
    for (var i = 0; i < n; i++) mask[i] = cellHash(i) < thr ? 1 : 0;
    return mask;
  }
  function rebuildPctMask() {
    pctMask = (!D || pctShow >= 100) ? null : percentageMask(D.n, pctShow);
  }
  // A slider held with the mouse sends a value per step. Drawing each on a
  // million cells stalls the drag, so while one is held a point size or
  // opacity draws once per frame with the latest value, or, when a draw takes
  // longer than a frame or three (no GPU), once the slider rests for a moment
  // or is let go; "% of cells", which filters every panel's cells again,
  // always waits for that. Keys and code still apply at once.
  var sliderHeld = false, drawFrame = null, drawTimer = null, pctTimer = null;
  var heldDrawCost = 0;
  function timedDrawAll() {
    var started = performance.now();
    drawAll();
    heldDrawCost = performance.now() - started;
  }
  function drawAllNow() {
    if (drawTimer != null) { clearTimeout(drawTimer); drawTimer = null; }
    timedDrawAll();
  }
  function drawAllSoon() {
    if (!sliderHeld || typeof window.requestAnimationFrame !== 'function') {
      drawAll();
      return;
    }
    if (heldDrawCost > 50) {
      if (drawTimer != null) clearTimeout(drawTimer);
      drawTimer = setTimeout(drawAllNow, 250);
      return;
    }
    if (drawFrame != null) return;
    drawFrame = window.requestAnimationFrame(function () {
      drawFrame = null;
      timedDrawAll();
    });
  }
  function applyPctNow() {
    if (pctTimer != null) { clearTimeout(pctTimer); pctTimer = null; }
    rebuildPctMask(); applyActiveChange();
  }
  function applyPctSoon() {
    if (!sliderHeld) { applyPctNow(); return; }
    if (pctTimer != null) clearTimeout(pctTimer);
    pctTimer = setTimeout(applyPctNow, 250);
  }
  if (typeof document !== 'undefined' && document.addEventListener) {
    document.addEventListener('pointerdown', function (event) {
      if (event.target && event.target.closest && event.target.closest('.irs')) sliderHeld = true;
    }, true);
    ['pointerup', 'pointercancel'].forEach(function (name) {
      document.addEventListener(name, function () {
        if (!sliderHeld) return;
        sliderHeld = false;
        heldDrawCost = 0;
        if (pctTimer != null) applyPctNow();
        if (drawTimer != null) drawAllNow();
      }, true);
    });
  }
  // After a filter / subsample change: drop now-inactive cells from the current
  // selection, then redraw. Keeps the coordinated selection consistent.
  function applyActiveChange() {
    // A single view's legend counts the cells it shows.
    if (singleActive) renderLegend();
    if (sel) {
      var s = new Set();
      sel.forEach(function (i) { if (panels.some(function (p) { return p.spaceId && shown(i, p); })) s.add(i); });
      setSelection(s.size ? s : null, null, { keepPending: true });
    } else {
      drawAll();
    }
  }

  // ---- projection morph ----------------------------------------------------
  // A panel that switches to another embedding of the same cells (UMAP to
  // t-SNE, say) glides every cell from where it was to where it goes, through
  // transitionUnit(), the interpolation the Trekker slider already uses. Only
  // 2-D, non-spatial panels of one data set whose cells are the same and in the
  // same order; never under prefers-reduced-motion.
  var MORPH_MS = 650, MORPH_MAX_CELLS = 300000;
  function morphReduced() {
    return !!(typeof window !== 'undefined' && window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches);
  }
  function sameCellOrder(a, b) {
    if (a === b) return true;
    if (!a || !b || a.length !== b.length) return false;
    for (var i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
    return true;
  }
  function morphableUnit(sp, unit) {
    return !!(sp && unit && unit.nx && unit.nx.length && !unit.nz &&
      !unit._pending && !sp.z && !sp._axisSpec && !sp._transition &&
      !isSpatialSpace(sp) && D && D.n <= MORPH_MAX_CELLS && !morphReduced());
  }
  function maybeStartMorph(p, sp) {
    var unit = sp._morph ? sp._morph.to : sp._unit;
    var last = p._shownProjection;
    p._shownProjection = {
      space: sp, x: sp.x, y: sp.y, unit: unit,
      dataset: D && D.dataset_fingerprint, cells: D && D.cells, n: D && D.n
    };
    if (sp._morph || !last || (last.x === sp.x && last.y === sp.y)) return;
    // Only from a plain embedding: a Trekker transition, an axis chart, a
    // section or a 3-D view is not a place to glide from.
    var was = last.space;
    if (!was || was._transition || was._axisSpec || was.z || isSpatialSpace(was)) return;
    if (!last.dataset || last.dataset !== (D && D.dataset_fingerprint) ||
        last.n !== D.n || !sameCellOrder(last.cells, D.cells)) return;
    // Start from what is on screen, which is mid-glide when switching again
    // before the previous switch has landed.
    var from = last.space !== sp && last.space._unit ? last.space._unit : last.unit;
    if (!from || from._pending) return;
    // The GPU path fills a range-fitted unit while it uploads; the glide needs
    // the landing positions now, so fit them on the CPU once.
    if (unit && unit._pending && !sp.z && D && D.n <= MORPH_MAX_CELLS &&
        !morphReduced()) {
      unit = sp._unit = unitOf(sp);
    }
    if (!morphableUnit(sp, unit) || !from.nx || from.nz ||
        from.nx.length !== unit.nx.length) return;
    var to = unit, started = 0;
    p._shownProjection.unit = to;
    sp._morph = { to: to };
    sp._unit = transitionUnit(from, to, 0);
    function step(now) {
      if (!sp._morph || sp._morph.to !== to) return;
      var shown = panels.filter(function (q) { return spaceById[q.spaceId] === sp; });
      if (!shown.length) { sp._unit = to; delete sp._morph; return; }
      if (!started) started = now;
      var t = Math.min(1, (now - started) / MORPH_MS);
      var eased = 1 - Math.pow(1 - t, 3);
      sp._unit = t >= 1 ? to : transitionUnit(from, to, eased);
      if (t >= 1) delete sp._morph;
      shown.forEach(function (q) { project(q); });
      drawAll();
      if (t < 1) requestAnimationFrame(step);
    }
    requestAnimationFrame(step);
  }

  // ---- panel geometry + projection ----------------------------------------
  function project(p, forceCpu) {
    var sp = spaceById[p.spaceId];
    if (!sp) {
      p.sx = null; p.sy = null; p.gpuTransformOnly = false;
      return;
    }
    if (!sp._unit) sp._unit = deferredUnitOf(sp) || unitOf(sp);
    if (typeof requestAnimationFrame === 'function') maybeStartMorph(p, sp);
    var u = sp._unit, n = D.n;
    // Axis'd spaces (the clone panel) reserve room on the left for the y-label
    // and along the bottom for the x-label. The remaining rectangle is filled:
    // linked panels deliberately use the available screen width instead of
    // centring a square canvas with unused space on both sides.
    var axed = !!sp._axisSpec;
    var padL = axed ? 36 : 10, padB = axed ? 24 : 10, padT = 10, padR = 10;
    var SX = Math.max(1, p.W - padL - padR);
    var SY = Math.max(1, p.H - padT - padB);
    var ox = padL, oy = padT;
    // Square draws the plot in the largest centred square of a canvas that
    // keeps the panel's size; drawSquareFrame() outlines that square.
    p._squareFrame = null;
    if (keepPlotsSquare && !axed && SX !== SY) {
      var squareSide = Math.min(SX, SY);
      ox += (SX - squareSide) / 2;
      oy += (SY - squareSide) / 2;
      SX = SY = squareSide;
    }
    if (keepPlotsSquare && !axed) p._squareFrame = { x: ox, y: oy, size: SX };
    if (isSpatialSpace(sp) && !u.nz) {
      var aspect = Number(u.aspect), panelAspect = SX / SY;
      if (isFinite(aspect) && aspect > 0) {
        if (panelAspect > aspect) {
          var fittedWidth = SY * aspect;
          ox += (SX - fittedWidth) / 2;
          SX = fittedWidth;
        } else {
          var fittedHeight = SX / aspect;
          oy += (SY - fittedHeight) / 2;
          SY = fittedHeight;
        }
      }
    }
    p._SX = SX; p._SY = SY;
    p._sox = ox; p._soy = oy;                // for dataToScreen (image bounds)
    if (!forceCpu && gpuCandidate(p)) {
      p.ok = u.ok;
      p.gpuTransformOnly = true;
      return;
    }
    if (u._pending) {
      sp._unit = unitOf(sp);
      u = sp._unit;
    }
    p.ok = u.ok;
    p.gpuTransformOnly = false;
    if (!p.sx || p.sx.length !== n) {
      p.sx = new Float32Array(n); p.sy = new Float32Array(n);
    }
    // Inline the unitToScreen transform (avoids per-cell allocation on big sets).
    var v = p.view;
    // ---- 3-D: rotate about the cloud's centre, then flatten ---------------
    // Orthographic, not perspective: a scatter is read by comparing positions,
    // and perspective makes the same distance mean different things depending on
    // where in the frame it falls. Depth is kept per point (-0.5..0.5) so the
    // draw can shade by it — with no depth sort, that shading is what carries
    // which end of the cloud is nearer.
    var rot = u.nz ? (p.rot || null) : null;
    if (!u.nz) { p.depth = null; p.rot = null; }
    if (u.nz) {
      if (!p.depth || p.depth.length !== n) p.depth = new Float32Array(n);
      if (!p._rx || p._rx.length !== n) {
        p._rx = new Float32Array(n); p._ry = new Float32Array(n);
      }
    }
    var dmin = Infinity, dmax = -Infinity;
    var cy1 = 1, sy1 = 0, cx1 = 1, sx1 = 0;
    if (rot) {
      cy1 = Math.cos(rot.ry); sy1 = Math.sin(rot.ry);
      cx1 = Math.cos(rot.rx); sx1 = Math.sin(rot.rx);
    }
    for (var i = 0; i < n; i++) {
      var ux = u.nx[i], uy = u.ny[i];
      if (u.nz) {
        var dx = ux - 0.5, dy = uy - 0.5, dz = u.nz[i];
        if (rot) {
          var x1 = dx * cy1 + dz * sy1;          // yaw about the vertical axis
          var z1 = dz * cy1 - dx * sy1;
          var y1 = dy * cx1 - z1 * sx1;          // pitch about the horizontal
          var z2 = z1 * cx1 + dy * sx1;
          ux = x1 + 0.5; uy = y1 + 0.5; p.depth[i] = z2;
        } else {
          p.depth[i] = dz;
        }
        var dv = p.depth[i];
        if (dv < dmin) dmin = dv;
        if (dv > dmax) dmax = dv;
        p._rx[i] = ux; p._ry[i] = uy;   // post-rotation unit coords (minimap)
      }
      var zx, zy;
      if (v) { zx = (ux - v.cx) / v.span + 0.5; zy = (uy - v.cy) / v.span + 0.5; }
      else { zx = ux; zy = uy; }
      p.sx[i] = ox + zx * SX;
      p.sy[i] = oy + SY - zy * SY;   // y up
    }
    // Depth is scaled to the range actually present, not to the theoretical
    // ±0.5 of the unit sphere. At most angles the cloud occupies a fraction of
    // that, and mapping against the theoretical range left the near/far size
    // difference at about 1.1x — measurable, invisible.
    if (u.nz) {
      if (isFinite(dmin) && dmax > dmin) {
        p._dmin = dmin; p._dspan = dmax - dmin;
      } else {
        // Every cell at the same depth (a constant z, or a single cell). Map
        // them to the MIDDLE of the size range: anchoring at 0 would shrink the
        // whole cloud to the "furthest" size for no reason.
        p._dmin = -0.5; p._dspan = 1;
      }
    }
  }

  function pointScreenX(p, i) {
    if (!p.gpuTransformOnly) return p.sx && p.sx[i];
    var u = spaceById[p.spaceId]._unit, x = u.nx[i], view = p.view;
    if (view) x = (x - view.cx) / view.span + 0.5;
    return p._sox + x * p._SX;
  }

  function pointScreenY(p, i) {
    if (!p.gpuTransformOnly) return p.sy && p.sy[i];
    var u = spaceById[p.spaceId]._unit, y = u.ny[i], view = p.view;
    if (view) y = (y - view.cy) / view.span + 0.5;
    return p._soy + p._SY - y * p._SY;
  }

  function ensureScreenProjection(p) {
    // Also a panel whose GPU renderer went away after it was projected for the
    // GPU alone: it has no screen positions yet.
    if (p.gpuTransformOnly || !p.sx) project(p, true);
  }

  // The panel's data rectangle on screen, as CBGeom and the GPU renderers take it.
  function panelRect(p) {
    return { x: p._sox, y: p._soy, width: p._SX, height: p._SY };
  }

  // A committed brush is part of the data conversation, not a decoration at a
  // particular canvas pixel. Keep it in unit coordinates so a Focus reflow (or
  // any other resize) sends the outline through the exact same projection as
  // the cells it selected. `p.lasso` remains screen-space while the pointer is
  // moving, because hit testing happens against the already-projected cells.
  function lassoToUnit(p, lasso) {
    if (!lasso || !p._SX || !p._SY) return null;
    return CBGeom.screenToUnit(p.view, panelRect(p), lasso);
  }
  function lassoToScreen(p) {
    if ((p.drag && p.moved) || !p.lassoData) return p.lasso;
    if (!p._SX || !p._SY) return p.lassoData;
    return CBGeom.unitToScreen(p.view, panelRect(p), p.lassoData);
  }

  // The rotation project() applies, as a function. Anything that has to land
  // in the same place as the cells — the group labels, the axis tripod — turns
  // through here. project() inlines the identical arithmetic on its per-cell
  // path, where a call per point would cost more than the duplication does; the
  // two MUST stay in step.
  function rotUnit(rot, dx, dy, dz) {
    if (!rot) return [dx, dy, dz];
    var cy = Math.cos(rot.ry), sy = Math.sin(rot.ry);
    var cx = Math.cos(rot.rx), sx = Math.sin(rot.rx);
    var x1 = dx * cy + dz * sy;
    var z1 = dz * cy - dx * sy;
    return [x1, dy * cx - z1 * sx, z1 * cx + dy * sx];
  }

  // Is this panel showing an embedding that can be turned?
  function panelIs3D(p) {
    var sp = p && spaceById[p.spaceId];
    return !!(sp && sp.z);
  }
  function projectionId(name) { return 'projection::' + name; }
  function isProjectionSpace(sp) { return !!(sp && sp._projectionName); }
  // Is there a panel one can actually select on?
  function anyFlatPanel() {
    return panels.some(function (p) { return p.spaceId && !panelIs3D(p); });
  }

  // The cursor is the only warning of what a drag is about to do. A rotatable
  // panel always drags-to-turn, whatever the toolbar says, so it always shows
  // the grab cursor rather than the crosshair that promises a selection.
  function syncCursors() {
    panels.forEach(function (p) {
      if (!p.canvas) return;
      p.canvas.classList.toggle('cv-pannable',
        panelIs3D(p) || selectMode === 'pan' || selectMode === 'orbit');
    });
  }

  // Match the per-panel toolbar to what the panel can actually do. Called from
  // layoutPanels (spaces assigned) AND from setProjection (a panel keeps its
  // space but that space changes dimensionality) — the second is not reachable
  // from the first, which is how a flat projection once kept the rotate tool.
  function syncOrbitButtons() {
    panels.forEach(function (p) {
      var is3d = panelIs3D(p);
      var ob = p.pane && p.pane.querySelector('.cv-orbit-btn');
      if (ob) ob.style.display = is3d ? '' : 'none';
      // Box and lasso come off a rotatable panel: selection there is keyed on
      // screen position, which stops being a faithful key once the cloud has
      // depth (see wireBrush). The buttons go with the behaviour — offering a
      // tool that silently does something else is worse than not offering it.
      ['box', 'lasso'].forEach(function (act) {
        var b = p.pane &&
          p.pane.querySelector('.cv-tbtn[data-act="' + act + '"]');
        if (b) b.style.display = is3d ? 'none' : '';
      });
    });
    // Never leave the toolbar in a mode none of the panels offer.
    var flat = anyFlatPanel();
    if (selectMode === 'orbit' && !panels.some(panelIs3D)) {
      selectMode = 'lasso'; syncModeButtons();
    } else if (!flat && (selectMode === 'box' || selectMode === 'lasso')) {
      selectMode = 'orbit'; syncModeButtons();
    }
    syncModeButtons();
    observeBarHeads();
  }
  // Size one panel to the rectangle assigned by resizeAll. Below 420px it is
  // narrow, which shrinks the minimap.
  // A pane the enlarged view's strip does not show (display: none).
  function offStrip(p) {
    return !!(p.pane && p.pane.classList.contains('cv-strip-off'));
  }
  // A panel that is not on stage is neither sized nor drawn: one off the
  // enlarged view's strip, or, in a grid of OFFSTAGE_MIN_PANELS panels or
  // more, one more than STAGE_MARGIN_PX above or below the window. It is sized
  // and drawn when it comes near (the strip placing it, or drawNearPanels() as
  // the page scrolls). Opening a 52-59 section grid then draws only the cards
  // visible in the viewport plus a narrow 250px scroll buffer. Without a layout
  // (hidden tab, no geometry) every panel counts as on stage.
  var OFFSTAGE_MIN_PANELS = 8, STAGE_MARGIN_PX = 250, stagePanels = 0, stageObserver = null;
  function observeStagePanels(list) {
    if (typeof window.IntersectionObserver !== 'function') return false;
    if (!stageObserver) {
      stageObserver = new window.IntersectionObserver(function (entries) {
        var wake = false;
        entries.forEach(function (entry) {
          var p = entry.target && entry.target._cvStagePanel;
          if (!p) return;
          p._stageNear = !!entry.isIntersecting;
          if (p._stageNear && p.spaceId && (p._pendingSize || p._resizedUndrawn)) {
            wake = true;
          }
        });
        if (wake) onStageScroll();
      }, { root: null, rootMargin: STAGE_MARGIN_PX + 'px 0px' });
    }
    list.forEach(function (p) {
      if (!p.pane || p._stageObserved) return;
      p.pane._cvStagePanel = p;
      p._stageObserved = true;
      stageObserver.observe(p.pane);
    });
    return true;
  }
  function offStage(p) {
    if (offStrip(p)) return true;
    if (focusPanel || stagePanels < OFFSTAGE_MIN_PANELS || !p.pane ||
        typeof p.pane.getBoundingClientRect !== 'function') return false;
    if (stageObserver && typeof p._stageNear === 'boolean') return !p._stageNear;
    var r = p.pane.getBoundingClientRect(), h = window.innerHeight || 0;
    if (!(r.width > 0) || !(h > 0)) return false;
    return r.bottom < -STAGE_MARGIN_PX || r.top > h + STAGE_MARGIN_PX;
  }
  var stageFrame = 0;
  function onStageScroll() {
    if (stageFrame || typeof window.requestAnimationFrame !== 'function') return;
    stageFrame = window.requestAnimationFrame(function () {
      stageFrame = 0;
      drawNearPanels();
    });
  }
  // Time-sliced rAF draw queue for multi-panel grids: draws visible-in-viewport
  // cards first, then the 250px prefetch buffer, in <= DRAW_SLICE_MS slices so
  // initial paint is progressive and scrolling/recolouring stays at 60 fps.
  // A newer drawAll() / drawNearPanels() supersedes any pending slice via jobId.
  var DRAW_SLICE_MS = 10;
  var drawQueueJob = 0;
  var drawQueueFrame = 0;
  function cancelDrawQueue() {
    drawQueueJob++;
    if (drawQueueFrame && typeof window.cancelAnimationFrame === 'function') {
      window.cancelAnimationFrame(drawQueueFrame);
    }
    drawQueueFrame = 0;
  }
  var TIME_SLICE_POINTS_THRESHOLD = 500000;
  function totalQueuePoints(list) {
    var total = 0, fallback = (D && D.n) || 0;
    for (var i = 0; i < list.length; i++) {
      var p = list[i];
      var space = p && D && D.spaces && D.spaces[p.spaceId];
      var n = (space && space.n) || fallback;
      if (n > 0) total += n;
    }
    return total;
  }
  function shouldTimeSlicePanels(list) {
    var count = list.length;
    return !focusPanel &&
      count > 1 &&
      typeof window.requestAnimationFrame === 'function' &&
      (stagePanels >= OFFSTAGE_MIN_PANELS ||
        totalQueuePoints(list) >= TIME_SLICE_POINTS_THRESHOLD);
  }
  function orderPanelsByViewport(list) {
    if (list.length <= 1) return list.slice();
    var h = window.innerHeight || 0;
    var ranked = list.map(function (p, index) {
      var r = p && p.pane && typeof p.pane.getBoundingClientRect === 'function'
        ? p.pane.getBoundingClientRect() : null;
      var inView = !!(r && r.width > 0 && h > 0 && r.bottom > 0 && r.top < h);
      return {
        panel: p,
        tier: inView ? 0 : 1,
        top: r && isFinite(r.top) ? r.top : index,
        index: index
      };
    });
    ranked.sort(function (a, b) {
      return (a.tier - b.tier) || (a.top - b.top) || (a.index - b.index);
    });
    return ranked.map(function (entry) { return entry.panel; });
  }
  function runDrawQueue(list, options) {
    cancelDrawQueue();
    if (!list.length) {
      if (options && options.onComplete) options.onComplete(false);
      return;
    }
    var queue = orderPanelsByViewport(list);
    var job = drawQueueJob;
    var idx = 0;
    var drewAny = false;
    var firstShown = null;
    // Opening or recolouring a grid draws in slices; panels that scroll near are
    // drawn at once, since slicing them stretched one stall into many slow frames.
    var timed = !(options && options.slice === false) &&
      shouldTimeSlicePanels(queue);
    function step() {
      drawQueueFrame = 0;
      if (job !== drawQueueJob || drawAllDeferred ||
          (awaitingSupplement && awaitingSupplement === D)) return;
      var start = timed && typeof performance !== 'undefined' && performance.now
        ? performance.now() : 0;
      var drawnInSlice = 0;
      while (idx < queue.length) {
        var p = queue[idx++];
        if (!p || !p.spaceId) continue;
        if (options && options.prepare) options.prepare(p);
        var state = shownState(p);
        if (!firstShown) {
          firstShown = state;
          if (options && options.onFirstShown) options.onFirstShown(state);
        }
        draw(p, state.mask, state.count);
        drewAny = true;
        drawnInSlice++;
        if (timed && idx < queue.length && drawnInSlice >= 1 &&
            (performance.now() - start) >= DRAW_SLICE_MS) {
          drawQueueFrame = window.requestAnimationFrame(step);
          return;
        }
      }
      if (options && options.onComplete) options.onComplete(drewAny);
    }
    step();
  }
  // A panel that was off stage, now near: sized as the layout meanwhile
  // asked, then drawn without re-reading layout (avoids forced reflow).
  function drawOnStage(p) {
    if (p._pendingSize) {
      var size = p._pendingSize;
      resizePanel(p, size[0], size[1]);
    }
    if (drawAllDeferred || !p || !p.spaceId ||
        (awaitingSupplement && awaitingSupplement === D)) return false;
    var state = shownState(p);
    draw(p, state.mask, state.count);
    return true;
  }
  function drawNearPanels() {
    var waiting = panels.filter(function (p) {
      return p.spaceId && (p._pendingSize || p._resizedUndrawn);
    });
    if (!waiting.length) return;
    var off = waiting.map(offStage);
    var near = [];
    waiting.forEach(function (p, i) {
      if (!off[i]) near.push(p);
    });
    if (!near.length) return;
    runDrawQueue(near, {
      slice: false,
      prepare: function (p) {
        if (p._pendingSize) {
          var size = p._pendingSize;
          resizePanel(p, size[0], size[1]);
        }
      },
      onComplete: function (drewAny) {
        if (drewAny) updateResetButtons();
      }
    });
  }
  function resizePanel(p, width, height) {
    var dpr = window.devicePixelRatio || 1;
    p.W = width; p.H = height; p._dpr = dpr; p._resizedUndrawn = true;
    p._pendingSize = null;
    resizePanelLayers(p, width, height, dpr);
    if (p.pane) {
      p.pane.classList.toggle('cv-narrow', width < 420);
      // The tool column stops above the minimap: where that leaves less than the
      // buttons need, they are drawn tighter before they wrap into a second column.
      p.pane.classList.toggle('cv-bar-tight', height < 6 + 178 + (width < 420 ? 80 : 100));
      p.pane.classList.toggle('cv-square-plot', keepPlotsSquare);
    }
    project(p);
  }

  function resizeCanvasLayer(canvas, context, width, height, dpr) {
    if (!canvas) return;
    canvas.width = width * dpr;
    canvas.height = height * dpr;
    canvas.style.width = width + 'px';
    canvas.style.height = height + 'px';
    if (context) context.setTransform(dpr, 0, 0, dpr, 0, 0);
  }

  function resizePanelLayers(p, width, height, dpr) {
    resizeCanvasLayer(p.canvas, p.ctx, width, height, dpr);
    resizeCanvasLayer(p.underlayCanvas, p.underlayCtx, width, height, dpr);
    resizeCanvasLayer(p.interactionCanvas, p.interactionCtx, width, height, dpr);
    if (p.gpu) p.gpu.resize(width, height, dpr);
  }

  function syncPanelOverlay(p) {
    var gpuVisible = p.gpuCanvas && p.gpuCanvas.style.display !== 'none';
    p.canvas.classList.toggle('cv-layer-overlay', !!p.underlayCanvas || gpuVisible);
  }

  function setGpuLayerVisible(p, visible) {
    if (!p.gpuCanvas) return;
    p.gpuCanvas.style.display = visible ? 'block' : 'none';
    syncPanelOverlay(p);
  }

  function clearPanelLayers(p) {
    p.ctx.clearRect(0, 0, p.W, p.H);
    if (p.underlayCtx) p.underlayCtx.clearRect(0, 0, p.W, p.H);
    if (p.interactionCtx) p.interactionCtx.clearRect(0, 0, p.W, p.H);
  }

  function exportPanelLayers(context, panel, x, y, width, height) {
    [panel.underlayCanvas,
      panel.gpuCanvas && panel.gpuCanvas.style.display !== 'none'
        ? panel.gpuCanvas : null,
      panel.canvas,
      panel.interactionCanvas].forEach(function (canvas) {
      if (canvas) context.drawImage(canvas, x, y, width, height);
    });
  }

  // Draw the histology image behind the points of the spatial panel. The image's
  // data-space corners (alignment applied, see CerebroBackgroundModel.corners)
  // are mapped to screen with the SAME transform as the cells, so it aligns.
  // Over a dark picture (a fluorescence image) coloured points get lost: they
  // are drawn with a light outline. Dark is the picture's mean brightness
  // under DARK_PICTURE_LUMA, read once from a 16 x 16 copy and kept with it;
  // transparent pixels count as the white page behind them.
  var DARK_PICTURE_LUMA = 0.35;
  function pictureIsDark(im) {
    if (!im) return false;
    if (im._dark !== undefined) return im._dark;
    var w = im.naturalWidth || im.width, h = im.naturalHeight || im.height;
    if (!(w > 0 && h > 0)) return false;
    var dark = false;
    try {
      var c = document.createElement('canvas');
      c.width = 16; c.height = 16;
      c.setAttribute('data-cv-probe', 'brightness');   // not a panel's canvas
      var x = c.getContext('2d', { willReadFrequently: true });
      x.drawImage(im, 0, 0, 16, 16);
      var d = x.getImageData(0, 0, 16, 16).data, sum = 0;
      for (var k = 0; k < d.length; k += 4) {
        var a = d[k + 3] / 255;
        sum += a * (0.2126 * d[k] + 0.7152 * d[k + 1] + 0.0722 * d[k + 2]) / 255 + (1 - a);
      }
      dark = sum / (d.length / 4) < DARK_PICTURE_LUMA;
    } catch (e) { dark = false; }
    im._dark = dark;
    return dark;
  }
  // The outline of a panel's points: light, when the picture drawn under them
  // is dark and the outline is on; else none. Faint (alpha .35), so the
  // outlines of overlapping points do not add up to white. It also grows with
  // the point: on a point of 4 pixels a ring 0.8 wide is more than half of its
  // area, and the 130,000 cells of a Xenium section overlap so much that their
  // rings whitened the whole tissue; from 2 pixels it fades in, and a point of
  // 8 pixels has all of it.
  function pictureOutline(p) {
    if (!pictureOutlineOn || (!singleActive && !linkedBackgroundsOn)) return null;
    var sp = spaceById[p.spaceId];
    var state = sp && sp._imgState;
    if (!sp || !currentImage(sp) || !sp._imgEl || !sp._imgReady || !state || !state.show) return null;
    if (!pictureIsDark(sp._imgEl)) return null;
    var size = p._renderPointSize == null ? pointSizeOf(p) : p._renderPointSize;
    var grow = Math.round(Math.max(0, Math.min(1, (size - 2) / 6)) * 20) / 20;
    if (!grow) return null;
    return { color: 'rgba(255,255,255,' + (0.35 * grow).toFixed(3) + ')', width: 0.8 * grow };
  }

  function drawImage(p, context) {
    if (!singleActive && !linkedBackgroundsOn) return;
    var sp = spaceById[p.spaceId];
    var cimg = currentImage(sp);
    var state = sp && sp._imgState;
    if (!sp || !cimg || !sp._imgEl || !sp._imgReady || !state || !state.show) return;
    var b = cimg.bounds;
    if (!b) return;
    // Embedded images already carry their saved calibration in the pixels.
    state = imageRenderState(cimg, state);
    var corners = backgrounds.corners(b, state);
    var tl = dataToScreen(p, corners[0][0], corners[0][1]);
    var tr = dataToScreen(p, corners[1][0], corners[1][1]);
    var bl = dataToScreen(p, corners[2][0], corners[2][1]);
    if (!tl || !tr || !bl) return;
    var c = context || p.ctx;
    c.save();
    c.globalAlpha = state.opacity;
    c.transform(tr[0] - tl[0], tr[1] - tl[1],
      bl[0] - tl[0], bl[1] - tl[1], tl[0], tl[1]);
    c.drawImage(sp._imgEl, 0, 0, 1, 1);
    c.restore();
    c.globalAlpha = 1;
  }

  function drawTrajectory(p, context) {
    var sp = spaceById[p.spaceId];
    if (!sp || !sp.trajectory || !sp.edges) return;
    var c = context || p.ctx;
    c.save();
    c.globalAlpha = 0.72;
    c.strokeStyle = '#1f2937';
    c.lineWidth = 1.5;
    c.lineCap = 'round';
    c.beginPath();
    var drawEdge = function (x0, y0, x1, y1) {
      var source = dataToScreen(p, Number(x0), Number(y0));
      var target = dataToScreen(p, Number(x1), Number(y1));
      if (!source || !target) return;
      c.moveTo(source[0], source[1]); c.lineTo(target[0], target[1]);
    };
    if (Array.isArray(sp.edges)) {
      sp.edges.forEach(function (edge) {
        if (edge && edge.length >= 4) drawEdge(edge[0], edge[1], edge[2], edge[3]);
      });
    } else if (sp.edges.from && sp.edges.to) {
      var edgeCount = Math.min(sp.edges.from.length, sp.edges.to.length);
      for (var edgeIndex = 0; edgeIndex < edgeCount; edgeIndex++) {
        // R graph endpoints are one-based. Resolve them against the already
        // aligned point coordinates in the browser instead of transferring four
        // repeated floating-point coordinates per edge.
        var from = Number(sp.edges.from[edgeIndex]) - 1;
        var to = Number(sp.edges.to[edgeIndex]) - 1;
        if (from < 0 || to < 0 || from >= sp.x.length || to >= sp.x.length) continue;
        drawEdge(sp.x[from], sp.y[from], sp.x[to], sp.y[to]);
      }
    } else {
      var n = sp.edges.x0 && sp.edges.x0.length || 0;
      for (var i = 0; i < n; i++) {
        drawEdge(sp.edges.x0[i], sp.edges.y0[i], sp.edges.x1[i], sp.edges.y1[i]);
      }
    }
    c.stroke();
    c.restore();
  }

  function drawHulls(p, context) {
    var sp = spaceById[p.spaceId];
    if (!sp || !sp.hulls || !sp.hulls.length) return;
    var c = context || p.ctx;
    sp.hulls.forEach(function (hull) {
      if (!hull || hull.x.length < 3 || hull.x.length !== hull.y.length) return;
      c.save(); c.beginPath();
      hull.x.forEach(function (x, index) {
        var point = dataToScreen(p, Number(x), Number(hull.y[index]));
        if (!point) return;
        if (index) c.lineTo(point[0], point[1]);
        else c.moveTo(point[0], point[1]);
      });
      c.closePath();
      c.fillStyle = cssColor(hull.color, '#7b8794'); c.globalAlpha = 0.08; c.fill();
      c.globalAlpha = 0.7; c.lineWidth = 1.5; c.strokeStyle = c.fillStyle; c.stroke();
      c.restore();
    });
  }

  // Draw a labelled L-shaped frame for an abstract space (the clone panel).
  // Geometric spaces (umap, spatial) carry no _axisSpec and stay axis-free, so
  // their coordinates read as "layout, not measurement" — the usual convention.
  // An axis title that fits the length of its axis: whole, else without its
  // parenthetical, else cut with an ellipsis, else none. On a small plot the
  // full titles ran into each other at the corner.
  function fitAxisLabel(c, text, maxW) {
    if (c.measureText(text).width <= maxW) return text;
    var short = text.replace(/\s*\([^)]*\)\s*/g, ' ').replace(/\s+/g, ' ').trim() || text;
    if (c.measureText(short).width <= maxW) return short;
    while (short.length > 1 && c.measureText(short + '…').width > maxW) {
      short = short.slice(0, -1);
    }
    return short.length > 1 ? short + '…' : '';
  }
  function drawAxes(p) {
    var sp = spaceById[p.spaceId], spec = sp && sp._axisSpec;
    if (!spec || p._SX == null || p._SY == null) return;
    var u = sp._unit; if (!u) return;
    var c = p.ctx, SX = p._SX, SY = p._SY;
    var x0 = p._sox, yt = p._soy, x1 = p._sox + SX, yb = p._soy + SY;
    var dataToY = function (dy) {
      return unitToScreen(p, 0, (dy - u.y0) * u.ky + u.oy)[1];
    };
    c.save();
    c.font = "10px -apple-system, 'Segoe UI', Roboto, sans-serif";
    // expansion-tier bands: faint separator + tier label per band
    if (spec.bands) {
      spec.bands.forEach(function (bd, bi) {
        if (bi > 0) {
          c.strokeStyle = '#eef0f3'; c.lineWidth = 1;
          var ys = dataToY(bd.lo);
          c.beginPath(); c.moveTo(x0, ys); c.lineTo(x1, ys); c.stroke();
        }
        // white chip behind the label so it stays legible over dense points
        var ly = dataToY(bd.mid), lw = c.measureText(bd.label).width;
        c.fillStyle = 'rgba(255,255,255,0.82)';
        c.fillRect(x0 + 3, ly - 7, lw + 6, 14);
        c.fillStyle = '#6b7280'; c.textAlign = 'left'; c.textBaseline = 'middle';
        c.fillText(bd.label, x0 + 6, ly);
      });
    }
    // L-shaped frame
    c.strokeStyle = '#d5dae1'; c.lineWidth = 1;
    c.beginPath(); c.moveTo(x0, yt); c.lineTo(x0, yb); c.lineTo(x1, yb); c.stroke();
    // x-axis label under the bottom edge
    c.fillStyle = '#6b7280'; c.textAlign = 'center'; c.textBaseline = 'top';
    c.fillText(fitAxisLabel(c, spec.xlab, x1 - x0), (x0 + x1) / 2, yb + 9);
    // y-axis label rotated up the left edge
    c.save();
    c.translate(x0 - 14, (yt + yb) / 2); c.rotate(-Math.PI / 2);
    c.textAlign = 'center'; c.textBaseline = 'bottom';
    c.fillText(fitAxisLabel(c, spec.ylab, yb - yt), 0, 0);
    c.restore();
    c.restore();
  }

  // Paint one cell dot at the given alpha, coloured by the active mode.
  // ---- group labels --------------------------------------------------------
  // Each level's median position, drawn on the panel so a cluster map does not
  // need to be read only by cross-referencing the legend.
  //
  // Cached per (space, colouring) in SPACE units, so panning and zooming reuse
  // it — a median over n cells must never run on the drag-redraw path. The
  // positions deliberately ignore the group filters: a label that jumps every
  // time a filter changes is worse than one that stays where the group is.
  var labelsOn = false;
  var _lblCache = { d: null };
  function middleValue(values) {
    if (!values.length) return null;
    var target = values.length >> 1, left = 0, right = values.length - 1;
    while (left < right) {
      var pivot = values[(left + right) >> 1], i = left, j = right;
      while (i <= j) {
        while (values[i] < pivot) i++;
        while (values[j] > pivot) j--;
        if (i <= j) {
          var value = values[i]; values[i] = values[j]; values[j] = value;
          i++; j--;
        }
      }
      if (target <= j) right = j;
      else if (target >= i) left = i;
      else break;
    }
    return values[target];
  }
  function groupLabelsFor(p) {
    var mode = panelColorMode(p), g = catOf(mode); if (!g) return null;
    var sp = spaceById[p.spaceId], u = sp && sp._unit;
    if (!u) return null;
    var key = p.spaceId + '|' + mode;
    if (_lblCache.d !== D) _lblCache = { d: D };
    // The cached medians belong to ONE unit normalisation; switching projection,
    // spatial sample or clonal layout rebuilds `_unit`, which must invalidate
    // them (identity check, so no extra bookkeeping at those call sites).
    var hit = _lblCache[key];
    if (hit && hit.u === u) return hit.out;
    var nlev = g.levels.length, li;
    // Exact per-level medians retain two boxed coordinate arrays per cell. On a
    // million-cell atlas that allocation dominates first paint even though a
    // label only needs one stable anchor. Approximate the same component-wise
    // median on a fine fixed histogram: robust to outliers, deterministic, and
    // bounded by levels x 256 instead of cells x coordinates.
    if (D.n >= 200000) {
      var LABEL_BINS = 256;
      var histX = new Uint32Array(nlev * LABEL_BINS);
      var histY = new Uint32Array(nlev * LABEL_BINS);
      var histZ = u.nz ? new Uint32Array(nlev * LABEL_BINS) : null;
      var count = new Uint32Array(nlev);
      for (var at = 0; at < D.n; at++) {
        if (!u.ok[at]) continue;
        var level = g.values[at];
        if (level == null || level < 0 || level >= nlev) continue;
        var offset = level * LABEL_BINS;
        var bx = Math.max(0, Math.min(LABEL_BINS - 1,
          Math.floor(u.nx[at] * LABEL_BINS)));
        var by = Math.max(0, Math.min(LABEL_BINS - 1,
          Math.floor(u.ny[at] * LABEL_BINS)));
        histX[offset + bx]++;
        histY[offset + by]++;
        if (histZ) {
          var bz = Math.max(0, Math.min(LABEL_BINS - 1,
            Math.floor((u.nz[at] + 0.5) * LABEL_BINS)));
          histZ[offset + bz]++;
        }
        count[level]++;
      }
      var histogramMiddle = function (histogram, offset, total) {
        var target = Math.floor(total / 2) + 1, cumulative = 0;
        for (var bin = 0; bin < LABEL_BINS; bin++) {
          cumulative += histogram[offset + bin];
          if (cumulative >= target) return (bin + 0.5) / LABEL_BINS;
        }
        return 0.5;
      };
      var centres = [];
      for (li = 0; li < nlev; li++) {
        if (!count[li]) continue;
        offset = li * LABEL_BINS;
        centres.push({
          li: li,
          nx: histogramMiddle(histX, offset, count[li]),
          ny: histogramMiddle(histY, offset, count[li]),
          nz: histZ
            ? histogramMiddle(histZ, offset, count[li]) - 0.5 : 0,
          text: String(g.levels[li])
        });
      }
      _lblCache[key] = { u: u, out: centres };
      return centres;
    }
    var xs = [], ys = [], zs = [];
    for (li = 0; li < nlev; li++) { xs.push([]); ys.push([]); zs.push([]); }
    for (var i = 0; i < D.n; i++) {
      if (!u.ok[i]) continue;
      var lv = g.values[i];
      if (lv == null || lv < 0 || lv >= nlev) continue;
      xs[lv].push(u.nx[i]); ys[lv].push(u.ny[i]);
      if (u.nz) zs[lv].push(u.nz[i]);
    }
    var out = [];
    for (li = 0; li < nlev; li++) {
      var mx = middleValue(xs[li]);
      if (mx == null) continue;
      // The THIRD component is cached too, so a rotation only has to turn one
      // point per level instead of re-deriving a median over every cell. Cached
      // unrotated, since the cache must survive the rotation changing.
      out.push({ li: li, nx: mx, ny: middleValue(ys[li]),
        nz: u.nz ? (middleValue(zs[li]) || 0) : 0, text: String(g.levels[li]) });
    }
    _lblCache[key] = { u: u, out: out };
    return out;
  }
  // ---- 3-D axis tripod -----------------------------------------------------
  // Three arms from the cloud's centre, named after the projection's own
  // columns. Without them a turned cloud has no frame of reference at all: the
  // shape moves, nothing says which way it went, and two similar angles are
  // indistinguishable. Drawn faintly and over the cells — under them it would
  // vanish into a dense cloud, which is exactly when orientation is hardest.
  var AXIS_LEN = 0.42;   // just inside the sphere the cloud is fitted to
  function drawAxes3D(p) {
    var sp = spaceById[p.spaceId], u = sp && sp._unit;
    if (!u || !u.nz || p.W < 260) return;
    var c = p.ctx;
    if (!p._SX || !p._SY) return;
    var names = sp.axes || ['dim 1', 'dim 2', 'dim 3'];
    var arms = [[AXIS_LEN, 0, 0], [0, AXIS_LEN, 0], [0, 0, AXIS_LEN]];
    var toScreen = function (dx, dy) { return unitToScreen(p, dx + 0.5, dy + 0.5); };
    var o0 = toScreen(0, 0);
    c.save();
    c.font = '600 10px system-ui, -apple-system, "Segoe UI", sans-serif';
    c.textAlign = 'center'; c.textBaseline = 'middle';
    for (var k = 0; k < 3; k++) {
      var r = rotUnit(p.rot, arms[k][0], arms[k][1], arms[k][2]);
      var e = toScreen(r[0], r[1]);
      // An arm pointing away from the viewer is drawn fainter, so the tripod
      // itself shows which way the cloud is facing.
      var near = 0.5 + r[2] / (AXIS_LEN * 2);
      if (near < 0) near = 0; else if (near > 1) near = 1;
      c.globalAlpha = 0.35 + 0.5 * near;
      c.strokeStyle = '#7c8595'; c.lineWidth = 1.5;
      c.beginPath(); c.moveTo(o0[0], o0[1]); c.lineTo(e[0], e[1]); c.stroke();
      c.fillStyle = '#7c8595';
      c.beginPath(); c.arc(e[0], e[1], 2.2, 0, 6.2832); c.fill();
      // An arm pointing straight at the viewer collapses to a dot; its label
      // would then sit on the origin, on top of the other two. Below a few
      // pixels of projected length there is no direction left to name, so the
      // name is dropped and the dot alone marks it.
      var len = Math.hypot(e[0] - o0[0], e[1] - o0[1]);
      if (len < 14) continue;
      var t = String(names[k] || ('dim ' + (k + 1)));
      if (t.length > 12) t = t.slice(0, 11) + '…';
      var w = c.measureText(t).width;
      // push the label a little further out, so it clears the arm's own dot
      var ux2 = (e[0] - o0[0]) / len, uy2 = (e[1] - o0[1]) / len;
      var lx = e[0] + ux2 * 9, ly = e[1] + uy2 * 9;
      c.globalAlpha = 0.6 + 0.4 * near;
      c.fillStyle = 'rgba(255,255,255,.86)';
      c.fillRect(lx - w / 2 - 3, ly - 7, w + 6, 14);
      c.fillStyle = '#4a5261';
      c.fillText(t, lx, ly);
    }
    c.restore();
  }

  function drawGroupLabels(p) {
    // Below ~260px cluster names crowd the data.
    if (!labelsOn || p.W < 260) return;
    var L = groupLabelsFor(p); if (!L || !L.length) return;
    var c = p.ctx, SX = p._SX, SY = p._SY, ox = p._sox, oy = p._soy;
    if (!SX || !SY) return;
    c.save();
    c.globalAlpha = 1;
    var authorDisplay = D.display_defaults || {};
    var labelSize = Math.max(8, Math.min(24, Number(authorDisplay.label_size) || 11));
    var labelFamily = ['Arial', 'Georgia'].indexOf(authorDisplay.font_family) >= 0
      ? authorDisplay.font_family : 'system-ui, -apple-system, "Segoe UI", sans-serif';
    c.font = '600 ' + labelSize + 'px ' + labelFamily;
    c.textAlign = 'center'; c.textBaseline = 'middle';
    var u3 = spaceById[p.spaceId] && spaceById[p.spaceId]._unit;
    var rot = (u3 && u3.nz) ? p.rot : null;
    L.forEach(function (o) {
      if (hidden.has(o.li)) return;
      var ux = o.nx, uy = o.ny;
      if (rot) {
        // Turn the cached centre with the cloud. Without this the labels sat
        // still while the cells moved under them — pinned to where each group
        // used to be, which is worse than no label at all.
        var rp = rotUnit(rot, ux - 0.5, uy - 0.5, o.nz);
        ux = rp[0] + 0.5; uy = rp[1] + 0.5;
      }
      var at = unitToScreen(p, ux, uy), x = at[0], y = at[1];
      if (x < ox || x > ox + SX || y < oy || y > oy + SY) return;
      var t = o.text.length > 18 ? o.text.slice(0, 17) + '…' : o.text;
      var w = c.measureText(t).width;
      // Keep larger author-selected labels inside the canvas at cluster edges.
      x = Math.max(w / 2 + 6, Math.min(p.W - w / 2 - 6, x));
      y = Math.max((labelSize + 5) / 2 + 2,
        Math.min(p.H - (labelSize + 5) / 2 - 2, y));
      c.fillStyle = '#1c1c1e';
      c.fillText(t, x, y);
    });
    c.restore();
  }

  // ---- minimap -------------------------------------------------------------
  // Once a panel is zoomed or panned, the view alone no longer says where it
  // sits in the whole space. A coarse thumbnail with a frame around the visible
  // part answers that, and nothing more — it is read-only, and deliberately
  // rough (a fixed sample budget, one flat colour) because "roughly where" is
  // the entire question.
  //
  // The dots are rendered ONCE per space normalisation into an offscreen canvas
  // and then blitted. Panning and zooming cannot change them — only the frame
  // moves — so redrawing them per frame would be pure waste on the drag path.
  var MINI = 84, MINI_PAD = 5, MINI_DOTS = 2600;
  function buildMiniBg(p, u) {
    var off = document.createElement('canvas');
    var dpr = window.devicePixelRatio || 1;
    off.width = MINI * dpr; off.height = MINI * dpr;
    var c = off.getContext('2d');
    c.setTransform(dpr, 0, 0, dpr, 0, 0);
    var S = MINI - MINI_PAD * 2;
    var step = Math.max(1, Math.floor(D.n / MINI_DOTS));
    // A rotated cloud must be thumbnailed at its CURRENT angle, or the frame
    // would sit over a shape that is no longer on screen.
    var mx = (u.nz && p._rx) ? p._rx : u.nx;
    var my = (u.nz && p._ry) ? p._ry : u.ny;
    c.fillStyle = '#9aa3b0';
    for (var i = 0; i < D.n; i += step) {
      if (!u.ok[i]) continue;
      c.fillRect(MINI_PAD + mx[i] * S - 0.6,
        MINI_PAD + S - my[i] * S - 0.6, 1.2, 1.2);
    }
    p.miniUnit = u;
    return off;
  }
  function drawMinimap(p) {
    if (!p.mini) return;
    var sp = spaceById[p.spaceId], u = sp && sp._unit;
    var on = !!(p.view && D && p.ok && u);
    p.mini.classList.toggle('is-on', on);
    if (!on) return;
    if (!p.mctx) {
      var dpr = window.devicePixelRatio || 1;
      p.mini.width = MINI * dpr;
      p.mini.height = MINI * dpr;
      p.mctx = p.mini.getContext('2d');
      if (!p.mctx) return;
      p.mctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    }
    if (!p.miniBg || p.miniUnit !== u) p.miniBg = buildMiniBg(p, u);
    var c = p.mctx, S = MINI - MINI_PAD * 2, v = p.view;
    c.clearRect(0, 0, MINI, MINI);
    c.drawImage(p.miniBg, 0, 0, MINI, MINI);
    // The frame, in the same padded unit box as the dots. It can extend past the
    // edge when the view runs off the data; the canvas clips it, which reads
    // correctly — part of what is on screen is outside the space.
    var bounds = CBGeom.viewBounds(v);
    var x = MINI_PAD + bounds.x0 * S;
    var y = MINI_PAD + (1 - bounds.y1) * S;
    var w = (bounds.x1 - bounds.x0) * S;
    c.fillStyle = 'rgba(249,115,22,.14)';
    c.fillRect(x, y, w, w);
    c.strokeStyle = '#f97316'; c.lineWidth = 1.25;
    c.strokeRect(x + 0.5, y + 0.5, w - 1, w - 1);
  }

  // Radius of one point. In a rotatable space it also carries depth: nearer
  // points are drawn larger. Size rather than opacity, because the batched draw
  // path fills one path per COLOUR — a path can hold arcs of different radii,
  // but not of different alphas, so shading by opacity would cost the batching
  // exactly where it matters most.
  function pointSizeOf(p) {
    var sp = spaceById[p.spaceId];
    if (autoPointSizeOn(sp)) return hintedPointSize(p, sp);
    if (!pointSizeEdited && sp && sp.builder_point_size != null) {
      return Math.max(1, Math.min(20, Number(sp.builder_point_size)));
    }
    return ps;
  }
  // "Auto": a spatial section draws the size that suits it (the server sends
  // a hint only for sections nobody set a size for) while the "Auto" switch of
  // the page's point size slider is on. It starts on, so it counts as on until
  // the switch is drawn.
  var POINT_SIZE_AUTO = {
    spatial: { box: 'spatial_projection_point_size_auto', slider: 'spatial_projection_point_size' },
    linked: { box: 'cv-ps-auto', slider: 'cv-ps' }
  };
  function pointSizeAutoIds() {
    return singleActive === 'spatial_projection' ? POINT_SIZE_AUTO.spatial
      : !singleActive ? POINT_SIZE_AUTO.linked : null;
  }
  function autoPointSizeOn(sp) {
    if (!sp || sp._pointSizeHint == null) return false;
    var ids = pointSizeAutoIds(), box = ids && document.getElementById(ids.box);
    return !box || box.checked;
  }
  // With "Auto" on the slider has no say, so it is shown disabled; where no
  // section has a size of its own (an author set one) the switch is.
  var autoSizeFrame = 0;
  function scheduleAutoSizeSync() {
    if (autoSizeFrame || typeof window.requestAnimationFrame !== 'function') return;
    autoSizeFrame = window.requestAnimationFrame(function () {
      autoSizeFrame = 0;
      syncAutoSizeSlider();
    });
  }
  function syncAutoSizeSlider() {
    var ids = pointSizeAutoIds(), box = ids && document.getElementById(ids.box);
    var slider = box && window.jQuery && window.jQuery('#' + ids.slider).data('ionRangeSlider');
    if (!slider) return;
    var possible = panels.some(function (p) {
      var sp = p.spaceId && spaceById[p.spaceId];
      return !!(sp && isSpatialSpace(sp) && sp._pointSizeHint != null);
    });
    box.disabled = !possible;
    box.parentNode.classList.toggle('is-unavailable', !possible);
    var off = possible && box.checked;
    if (!!slider.options.disable !== off) slider.update({ disable: off });
  }
  document.addEventListener('change', function (event) {
    var id = event.target && event.target.id;
    if (id !== POINT_SIZE_AUTO.spatial.box && id !== POINT_SIZE_AUTO.linked.box) return;
    syncAutoSizeSlider();
    drawAllSoon();
  });
  // The reference panel of the hint (.viewerPackSpatialPointSize() in R): 300 x
  // 250 pixels less 20 of padding, the section fitted into it by its aspect.
  var HINT_PANEL_W = 280, HINT_PANEL_H = 230;
  // The hint sizes the points to cover the tissue (1.3 times their spacing).
  // Over a picture they are 0.6 times that, so the picture shows between them
  // (a Kukanja EAE section in a grid: about 3.2 without, 2 with).
  var PICTURE_POINT_SCALE = 0.6;
  function hintedPointSize(p, sp) {
    var picture = showsPicture(p);
    var scale = picture ? PICTURE_POINT_SCALE : 1;
    // An enlarged panel reaches the default's 4 with a picture too.
    var most = DEFAULT_POINT_SIZE;
    var u = sp._unit, aspect = u && Number(u.aspect);
    if (!(aspect > 0) || !(p._SX > 0) || !(p._SY > 0)) {
      return Math.max(1, Math.min(most, Number(sp._pointSizeHint) * scale));
    }
    var refW = HINT_PANEL_W / HINT_PANEL_H > aspect ? HINT_PANEL_H * aspect : HINT_PANEL_W;
    var refH = HINT_PANEL_W / HINT_PANEL_H > aspect ? HINT_PANEL_H : HINT_PANEL_W / aspect;
    var size = Number(sp._pointSizeHint) * scale * Math.sqrt((p._SX * p._SY) / (refW * refH));
    return Math.max(1, Math.min(most, Math.round(size * 10) / 10));
  }
  // Whether the panel draws its section's picture under the points (the
  // conditions of drawImage(), without waiting for the picture to load, so
  // the size does not change when it arrives).
  function showsPicture(p) {
    if (!singleActive && !linkedBackgroundsOn) return false;
    var sp = spaceById[p.spaceId];
    var state = sp && sp._imgState;
    return !!(sp && currentImage(sp) && state && state.show);
  }
  function pointOpacityOf(p) {
    var sp = spaceById[p.spaceId];
    var opacity = pointOpacity;
    if (!pointOpacityEdited && sp && sp.builder_point_opacity != null) {
      opacity = Math.max(0, Math.min(1, Number(sp.builder_point_opacity)));
    }
    return opacity;
  }
  // Per-view factor on a frame's own point sizes (HLA node size), so a size
  // slider redraws without a new frame. Set by cerebroCellViews.scalePointSizes
  // or a frame's data.point_scale; 1 by default.
  var singlePointScale = Object.create(null);
  var singlePointScaleFrame = Object.create(null);
  function radiusOf(p, i) {
    var space = spaceById[p.spaceId];
    var pointSizes = space && space.pointSizes;
    var pointSize = p._renderPointSize == null
      ? pointSizeOf(p) : p._renderPointSize;
    if (pointSizes && Number(pointSizes[i]) > 0) {
      pointSize = Number(pointSizes[i]) * (singlePointScale[space._pointScaleId] || 1);
    }
    var radius = pointSize / 2;
    if (!p.depth) return radius;
    var t = (p.depth[i] - p._dmin) / p._dspan;   // 0 = furthest, 1 = nearest
    if (t < 0) t = 0; else if (t > 1) t = 1;
    return radius * (0.5 + 0.85 * t);
  }

  function paintCell(p, i, alpha, border) {
    var c = p.ctx;
    c.globalAlpha = alpha;
    c.fillStyle = colorOf(i, p);
    c.beginPath(); c.arc(p.sx[i], p.sy[i], radiusOf(p, i), 0, 6.2832); c.fill();
    if (border) {
      c.strokeStyle = border.color; c.lineWidth = border.width; c.stroke();
    }
  }

  var allShownData = null, allShownMask = null;
  // Shown points of panel `p` inside `poly` (screen coordinates). The polygon
  // is filled on a canvas over its bounding box and each point reads its
  // pixel: a covered pixel is inside, an empty one outside, and only points
  // on the anti-aliased edge are tested exactly (even-odd, as CBGeom.inPoly).
  var lassoCanvas = null;
  function lassoHits(p, poly) {
    var minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity, k;
    for (k = 0; k < poly.length; k++) {
      if (poly[k][0] < minX) minX = poly[k][0];
      if (poly[k][0] > maxX) maxX = poly[k][0];
      if (poly[k][1] < minY) minY = poly[k][1];
      if (poly[k][1] > maxY) maxY = poly[k][1];
    }
    var x0 = Math.floor(minX), y0 = Math.floor(minY);
    var w = Math.ceil(maxX) - x0 + 1, h = Math.ceil(maxY) - y0 + 1;
    var hits = new Set(), mask = shownState(p).mask, sx = p.sx, sy = p.sy, ok = p.ok, i;
    if (!(w > 0 && h > 0) || w * h > 64e6) {
      for (i = 0; i < D.n; i++) {
        if (ok[i] && mask[i] && CBGeom.inPoly(sx[i], sy[i], poly)) hits.add(i);
      }
      return hits;
    }
    lassoCanvas = lassoCanvas || document.createElement('canvas');
    lassoCanvas.width = w; lassoCanvas.height = h;
    var ctx = lassoCanvas.getContext('2d', { willReadFrequently: true });
    ctx.clearRect(0, 0, w, h);
    ctx.beginPath();
    ctx.moveTo(poly[0][0] - x0, poly[0][1] - y0);
    for (k = 1; k < poly.length; k++) ctx.lineTo(poly[k][0] - x0, poly[k][1] - y0);
    ctx.closePath();
    ctx.fillStyle = '#000';
    ctx.fill('evenodd');
    var alpha = ctx.getImageData(0, 0, w, h).data;
    for (i = 0; i < D.n; i++) {
      if (!ok[i] || !mask[i]) continue;
      var x = sx[i] - x0, y = sy[i] - y0;
      if (!(x >= 0 && y >= 0 && x < w && y < h)) continue;
      var a = alpha[((y | 0) * w + (x | 0)) * 4 + 3];
      if (a === 255 || (a > 0 && CBGeom.inPoly(sx[i], sy[i], poly))) hits.add(i);
    }
    return hits;
  }
  function shownState(p) {
    var filtered = panelPctMask(p) || dissolveThresh != null || hidden.size;
    if (!filtered) {
      for (var name in groupFilter) {
        if (groupFilter[name]) { filtered = true; break; }
      }
    }
    if (!filtered) {
      if (allShownData !== D) {
        allShownData = D;
        allShownMask = new Uint8Array(D.n);
        allShownMask.fill(1);
      }
      return { mask: allShownMask, count: D.n };
    }
    // Pan, zoom and lasso redraw a panel many times with the same filters:
    // rebuild its mask only when something that decides shown() changed.
    var key = shownMaskKey(p), cached = p._shownCache;
    if (cached && sameShownMaskKey(cached.key, key)) return cached.state;
    var mask = new Uint8Array(D.n), count = 0;
    for (var i = 0; i < D.n; i++) {
      if (shown(i, p)) { mask[i] = 1; count++; }
    }
    var state = { mask: mask, count: count };
    p._shownCache = { key: key, state: state };
    return state;
  }
  // Everything visible() and activeCell() read for panel `p`.
  function shownMaskKey(p) {
    var mode = panelColorMode(p), group = catOf(mode);
    return {
      data: D,
      mode: mode,
      continuous: mode === GENE_MODE || mode === RGB_MODE || !!fieldForMode(mode),
      groupValues: group && group.values,
      pctMask: panelPctMask(p),
      dissolve: dissolveThresh,
      conf: D.trekker && D.trekker.conf,
      filter: gpuFilterKey(),
      filterValues: Object.keys(groupFilter).sort().map(function (name) {
        var g = groupFilter[name] && D.groups[name];
        return g ? g.values : null;
      })
    };
  }
  function sameShownMaskKey(a, b) {
    return Object.keys(a).every(function (key) {
      if (key !== 'filterValues') return a[key] === b[key];
      return a.filterValues.length === b.filterValues.length &&
        a.filterValues.every(function (values, i) { return values === b.filterValues[i]; });
    });
  }

  var GPU_MIN_CELLS = 20000;
  var gpuColorCache = new Map();
  function gpuColor(value) {
    if (gpuColorCache.has(value)) return gpuColorCache.get(value);
    var original = value;
    value = cssColor(value, '#888888');
    if (gpuColorCache.has(value)) {
      var cached = gpuColorCache.get(value);
      gpuColorCache.set(original, cached);
      return cached;
    }
    var rgba;
    if (_colCtx) {
      _colCtx.clearRect(0, 0, 1, 1);
      _colCtx.globalAlpha = 1;
      _colCtx.fillStyle = value;
      _colCtx.fillRect(0, 0, 1, 1);
      rgba = Array.prototype.slice.call(_colCtx.getImageData(0, 0, 1, 1).data);
    } else {
      rgba = rgbChannels(value).concat(255);
    }
    gpuColorCache.set(value, rgba);
    gpuColorCache.set(original, rgba);
    return rgba;
  }

  function gpuFilterKey() {
    var groups = Object.keys(groupFilter).sort().map(function (name) {
      var values = groupFilter[name];
      var loaded = D.groups[name] && D.groups[name].values ? 'v' : 'd';
      return name + ':' + loaded + ':' +
        (values ? Array.from(values).sort().join(',') : '');
    }).join('|');
    return Array.from(hidden).sort().join(',') + '|' + groups;
  }

  function gpuDataState(p) {
    var mode = panelColorMode(p), field = fieldForMode(mode), group = catOf(mode);
    // Gene and RGB values colour only their own modes. Clearing an unused gene
    // (null after undefined) must not rebuild every panel.
    var gene = mode === GENE_MODE && D.gene ? D.gene.v : null;
    var rgb = mode === RGB_MODE && D.rgb ? D.rgb : null;
    return {
      dataset: D.dataset_fingerprint || D.cell_fingerprint || D.dataset_id || D,
      unit: spaceById[p.spaceId] && spaceById[p.spaceId]._unit,
      mode: mode,
      gene: gene,
      rgbR: rgb && rgb.r,
      rgbG: rgb && rgb.g,
      rgbB: rgb && rgb.b,
      fieldValues: field && field.v,
      fieldColors: field && field.colors,
      fieldPalette: field && field.palette && field.palette.join(','),
      fieldConstantColor: field && field.constantColor,
      fieldPaintOrder: !!(field && field.paintOrder),
      groupValues: group && group.values,
      groupColors: group && group.colors && group.colors.join(','),
      pctMask: panelPctMask(p),
      dissolve: dissolveThresh,
      filter: gpuFilterKey(),
      legendFocus: legendFocus == null ? '' : legendFocus + ':' + legendFocusAlpha,
      selection: sel,
      niche: nicheSet,
      opacity: pointOpacityOf(p),
      clip: colorClip,
      renderer: p.gpu
    };
  }

  function sameGpuDataState(a, b) {
    if (!a || !b) return false;
    return Object.keys(a).every(function (key) { return a[key] === b[key]; });
  }

  function gpuAvailable(p) {
    return !!(p.gpu || (!p._gpuDisabled &&
      window.CerebroPointRenderer && window.CerebroPointRenderer.create));
  }
  function gpuCandidate(p) {
    if (!gpuAcceleration || !gpuAvailable(p) || !D || D.n < GPU_MIN_CELLS) return false;
    var space = spaceById[p.spaceId], unit = space && space._unit;
    // Images, hulls and trajectories live on the CPU underlay; axes, labels and
    // interaction marks live on the CPU overlay. Only features that change the
    // point primitive itself still require the Canvas2D path.
    return !!(space && unit && !unit.nz && !space.pointSizes);
  }
  function gpuEligible(p) {
    return gpuCandidate(p) && !!(p.gpu && p.gpu.isReady());
  }

  function hideGpu(p) {
    if (!p.gpuCanvas) return;
    setGpuLayerVisible(p, false);
    try { if (p.gpu) p.gpu.clear(); } catch (error) { /* Canvas fallback */ }
  }

  function disableGpu(p) {
    var previous = p.gpu;
    hideGpu(p);
    p.gpu = null;
    p._gpuDisabled = true;
    if (previous && previous.release) {
      try { previous.release(); } catch (error) { /* already gone */ }
    }
    p.gpuTransformOnly = false;
    p.gpuData = null;
    p.gpuDataState = null;
    if (D && p.spaceId) project(p, true);
  }

  // `again`: the renderer is a WebGL2 one whose shared context was lost; the
  // next one made takes a new context.
  function replaceGpuWithWebGl(p, renderer, again) {
    var api = window.CerebroPointRenderer;
    var make = api && (api.createSharedWebGl || api.createWebGl);
    if (!p.gpuCanvas || p.gpu !== renderer || !make) return false;
    var stats = renderer.stats ? renderer.stats() : {};
    if (stats.backend === 'webgl2' && !again) return false;
    var previous = p.gpuCanvas;
    if (!previous.parentNode) return false;
    if (renderer.release) {
      try { renderer.release(); } catch (error) { /* already gone */ }
    }
    var canvas = createLayerCanvas(null, 'cv-gpu-layer');
    previous.parentNode.replaceChild(canvas, previous);
    try {
      p.gpuCanvas = canvas;
      p.gpu = make(canvas);
      canvas._cerebroPointRenderer = p.gpu;
      p.gpu.resize(p.W || canvas.clientWidth || 1,
        p.H || canvas.clientHeight || 1, window.devicePixelRatio || 1);
      return true;
    } catch (error) {
      p.gpuCanvas = canvas;
      p.gpu = null;
      return false;
    }
  }

  // Swaps the panel's failed renderer for WebGL2, or drops it to Canvas.
  // Returns whether a GPU renderer is still attached.
  function failOver(p) {
    // A lost shared WebGL2 context fails every panel's renderer at once; each
    // takes a new one, a few times, then drops to Canvas.
    var stats = p.gpu && p.gpu.stats ? p.gpu.stats() : {};
    var lost = stats.backend === 'webgl2' && stats.shared &&
      (p._webglLosses = (p._webglLosses || 0) + 1) <= 3;
    if (replaceGpuWithWebGl(p, p.gpu, lost)) { watchGpu(p, p.gpu); return true; }
    disableGpu(p);
    return false;
  }

  function watchGpu(p, renderer) {
    function failed() {
      if (p.gpu !== renderer) return;
      failOver(p);
      if (D && p.spaceId) drawPanel(p);
    }
    renderer.failed.then(failed);
    if (typeof renderer.isReady === 'function' && renderer.isReady()) return;
    renderer.ready.then(function () {
      if (p.gpu === renderer && D && p.spaceId) draw(p);
    }).catch(failed);
  }

  function attachGpu(p) {
    if (!gpuAcceleration || p.gpu || p._gpuDisabled) return;
    if (!window.CerebroPointRenderer || !window.CerebroPointRenderer.create) return;
    if (p.gpuCanvas) p.gpuCanvas.remove();
    var canvas = createLayerCanvas(p, 'cv-gpu-layer');
    try {
      p.gpuCanvas = canvas;
      // Without WebGPU (or when it gave no adapter) the panels share one hidden
      // WebGL2 context. With it, every panel is drawn through WebGPU, in a grid
      // too: on the large Spatial demos a grid on the shared WebGL2 context
      // opened and scrolled as fast as one on WebGPU, so it is not worth a
      // second path.
      var api = window.CerebroPointRenderer;
      var noWebGpu = !navigator.gpu || (api.webGpuFailed && api.webGpuFailed());
      p.gpu = noWebGpu && api.createSharedWebGl
        ? api.createSharedWebGl(canvas) : api.create(canvas);
      canvas._cerebroPointRenderer = p.gpu;
      if (p.W && p.H) p.gpu.resize(p.W, p.H, window.devicePixelRatio || 1);
      var renderer = p.gpu;
      watchGpu(p, renderer);
    } catch (error) {
      canvas.remove();
      p.gpuCanvas = null;
      p._gpuDisabled = true;
    }
  }

  function setGpuAcceleration(enabled) {
    enabled = enabled !== false;
    if (gpuAcceleration === enabled) { reportRendererStatus(); return; }
    gpuAcceleration = enabled;
    panels.forEach(function (p) {
      // Keep a working renderer available for a later toggle, and let off-stage
      // panels attach lazily when they scroll near the window.
      if (enabled) p._gpuDisabled = false; else hideGpu(p);
      p.cloneBase = null;
      if (D && p.spaceId) project(p, !enabled);
    });
    if (D) drawAll();
    reportRendererStatus();
  }

  // The active backends are appended to the GPU acceleration help bubble so
  // the switch explains what is currently drawing without a separate badge.
  function reportRendererStatus() {
    var checkbox = document.getElementById('webgl_checkbox');
    var row = checkbox && checkbox.closest('.cerebro-preference');
    if (!row) return;
    var backends = [];
    panels.forEach(function (p) {
      if (!p.spaceId || !p.canvas.offsetParent ||
          getComputedStyle(p.canvas).visibility === 'hidden') return;
      var stats = p.gpu && p.gpuCanvas && p.gpuCanvas.style.display !== 'none'
        && p.gpu.stats ? p.gpu.stats() : null;
      var backend = stats && stats.backend === 'webgpu' ? 'WebGPU'
        : stats && stats.backend === 'webgl2' ? 'WebGL2' : 'Canvas';
      if (backends.indexOf(backend) < 0) backends.push(backend);
    });
    // Plotly-backed pages still honour the same server-side preference.
    if (!backends.length) {
      document.querySelectorAll('.tab-pane.active .js-plotly-plot').forEach(function (plot) {
        if (!plot.offsetParent || !plot._fullData) return;
        plot._fullData.forEach(function (trace) {
          if (trace.visible === false || trace.visible === 'legendonly') return;
          var backend = /gl$|3d$|^(surface|mesh3d|volume|isosurface|splom|parcoords)$/.test(trace.type)
            ? 'WebGL' : 'SVG';
          if (backends.indexOf(backend) < 0) backends.push(backend);
        });
      });
    }
    var title = (row.dataset.help || '') + (backends.length
      ? ' Current plots: ' + backends.join(', ') + '.' : '');
    var help = document.getElementById('webgl_checkbox_help');
    if (help && help.textContent !== title) help.textContent = title;
  }

  // A canvas layer hidden from assistive technology; given a panel, it is
  // stacked directly above that panel's canvas. GPU layers start hidden.
  function createLayerCanvas(p, cls) {
    var canvas = document.createElement('canvas');
    canvas.className = cls;
    canvas.setAttribute('aria-hidden', 'true');
    if (cls === 'cv-gpu-layer') canvas.style.display = 'none';
    if (p) p.canvas.parentNode.insertBefore(canvas, p.canvas.nextSibling);
    return canvas;
  }

  function attachUnderlay(p) {
    if (p.underlayCanvas) return;
    var canvas = createLayerCanvas(p, 'cv-underlay-layer');
    p.underlayCanvas = canvas;
    p.underlayCtx = canvas.getContext('2d');
    syncPanelOverlay(p);
    if (p.W && p.H) {
      var dpr = window.devicePixelRatio || 1;
      resizeCanvasLayer(canvas, p.underlayCtx, p.W, p.H, dpr);
    }
  }

  // Hover changes much more often than the graph beneath it. Keep the moving
  // ring on its own transparent layer so following the cursor never repaints a
  // trajectory's complete edge set and point cloud.
  function attachInteractionLayer(p) {
    if (p.interactionCanvas) return;
    var canvas = createLayerCanvas(p, 'cv-interaction-layer');
    p.interactionCanvas = canvas;
    p.interactionCtx = canvas.getContext('2d');
    if (p.W && p.H) {
      resizeCanvasLayer(canvas, p.interactionCtx, p.W, p.H,
        window.devicePixelRatio || 1);
    }
  }

  function needsUnderlay(p) {
    var space = spaceById[p.spaceId];
    // Linked and Trekker scenes can carry images without background_scope.
    // Keep every image below both GPU points and Canvas points, including
    // images whose pixels are still loading.
    return !!(space && (space.background_scope ||
      (space.images && space.images.length) ||
      (space.samples && space.samples.some(function (s) { return s.images && s.images.length; })) ||
      space.trajectory ||
      (space.hulls && space.hulls.length)));
  }

  // A panel of some of the cells (a section) keeps its vertex map over its own
  // cells, in the order of `_cells` (canonical order): slot `k` is the cell
  // `_cells[k]`. A map over every cell was 15.6 MB a panel for the 3.9 million
  // cells of the Allen atlas, 0.9 GB for its 59 sections.
  function sortedIndexOf(sorted, value) {
    var lo = 0, hi = sorted.length - 1;
    while (lo <= hi) {
      var mid = (lo + hi) >> 1, at = sorted[mid];
      if (at === value) return mid;
      if (at < value) lo = mid + 1; else hi = mid - 1;
    }
    return -1;
  }
  // Calls fn(slot, cell) for each cell of `selection` the panel holds.
  function forEachHeldCell(selection, cells, fn) {
    if (!cells) { selection.forEach(function (cell) { fn(cell, cell); }); return; }
    // Few selected cells: look each up; many: walk the panel's own cells.
    if (selection.size * 16 < cells.length) {
      selection.forEach(function (cell) {
        var slot = sortedIndexOf(cells, cell);
        if (slot >= 0) fn(slot, cell);
      });
      return;
    }
    for (var slot = 0; slot < cells.length; slot++) {
      if (selection.has(cells[slot])) fn(slot, cells[slot]);
    }
  }
  // The order a panel of some cells draws them in under a paint order (the
  // highest values last): positions into its `_cells`, by their rank in the
  // order of every cell. Visiting every cell of the data set in each panel
  // took 59 x 3.9 million steps to colour the Allen sections by a gene.
  var paintRank = { order: null, rank: null };
  var paintSequences = typeof WeakMap === 'function' ? new WeakMap() : null;
  function panelPaintSequence(cells, order) {
    var cached = paintSequences && paintSequences.get(cells);
    if (cached && cached.order === order) return cached.seq;
    if (paintRank.order !== order) {
      var rank = new Int32Array(D.n);
      for (var r = 0; r < order.length; r++) rank[order[r]] = r;
      paintRank = { order: order, rank: rank };
    }
    var ranks = paintRank.rank, k = cells.length, pos;
    // The positions by their cells' ranks, ascending, ties by position: a
    // radix sort in 11-bit digits (sorting 66,000 float keys took 3 to 4 ms a
    // panel, 60 to 85 ms for the 20 panels near the window on the Allen atlas).
    var keys = new Uint32Array(k), seq = new Int32Array(k);
    for (pos = 0; pos < k; pos++) { keys[pos] = ranks[cells[pos]]; seq[pos] = pos; }
    var keysOut = new Uint32Array(k), seqOut = new Int32Array(k);
    var digits = new Uint32Array(2048), highest = Math.max(1, order.length - 1);
    for (var shift = 0; shift < 32 && (highest >>> shift) > 0; shift += 11) {
      digits.fill(0);
      for (pos = 0; pos < k; pos++) digits[(keys[pos] >>> shift) & 2047]++;
      for (var digit = 0, before = 0; digit < 2048; digit++) {
        var inDigit = digits[digit]; digits[digit] = before; before += inDigit;
      }
      for (pos = 0; pos < k; pos++) {
        var key = keys[pos], slot = digits[(key >>> shift) & 2047]++;
        keysOut[slot] = key; seqOut[slot] = seq[pos];
      }
      var swapKeys = keys; keys = keysOut; keysOut = swapKeys;
      var swapSeq = seq; seq = seqOut; seqOut = swapSeq;
    }
    if (paintSequences) paintSequences.set(cells, { order: order, seq: seq });
    return seq;
  }

  // A paint order the GPU can follow: the panel's points then stay in cell
  // order (built in one pass over its cells, colour-only changes keep them)
  // and the renderer draws them through gpuDrawOrder(). Without it, the
  // points themselves are laid out in paint order.
  function gpuPaintOrder(p, order, count) {
    return order && count > 0 && p.gpu && p.gpu.drawsInOrder &&
      p.gpu.drawsInOrder(count) ? order : null;
  }
  // The points of a panel in paint order: drawOrder[k] is the vertex drawn
  // k-th. vertexIndex maps a slot (a position in `cells`, else a cell) to
  // its vertex + 1, 0 for a cell not drawn.
  function gpuDrawOrder(order, cells, vertexIndex, count, useScratch) {
    if (!cells && count === order.length) return order;
    var seq = cells ? panelPaintSequence(cells, order) : order;
    var drawOrder = useScratch && typeof gpuScratchOrder === 'function'
      ? gpuScratchOrder(count) : new Uint32Array(count);
    var k = 0, vertex;
    for (var r = 0; r < seq.length; r++) {
      vertex = vertexIndex[seq[r]];
      if (vertex > 0) drawOrder[k++] = vertex - 1;
    }
    return drawOrder;
  }

  function gpuUsesUniformAlpha(p) {
    return !!(p.gpu && p.gpu.supportsUniformAlpha && p.gpu.supportsUniformAlpha());
  }
  function gpuUsesBufferIds(p) {
    return !!(p.gpu && p.gpu.supportsBufferIds && p.gpu.supportsBufferIds());
  }

  function updateGpuSelection(p, state, hiSet) {
    var previous = p.gpuData, oldState = p.gpuDataState;
    if (!previous || !oldState || !previous.opaque || !previous.vertexIndex ||
        panelColorMode(p) === RGB_MODE || Object.keys(state).some(function (key) {
          return key !== 'selection' && key !== 'niche' && key !== 'opacity' &&
            state[key] !== oldState[key];
        })) return null;
    if (gpuUsesUniformAlpha(p)) {
      // Opaque points take their opacity and selection fade from shader uniforms
      // (drawGpuPoints passes options.alpha), so changing opacity alone uploads
      // nothing and changing selection updates only the compact 1-byte layer mask.
      var sameSelection = state.selection === oldState.selection &&
        state.niche === oldState.niche;
      if (sameSelection) {
        p.gpuDataState = state;
        return previous;
      }
      var layers = null, layersId = 0, foreground = false;
      if (hiSet) {
        layers = gpuScratchLayers(previous.count);
        forEachHeldCell(hiSet, previous.vertexCells, function (slot) {
          var vertex = previous.vertexIndex[slot] - 1;
          if (!(vertex >= 0)) return;
          layers[vertex] = 1; foreground = true;
        });
        if (foreground) layersId = ++gpuBufferSeq; else layers = null;
      }
      p.gpuDataState = state;
      p.gpuData = {positions: previous.positions, positionsId: previous.positionsId,
        colors: previous.colors, colorsId: previous.colorsId,
        layers: layers, layersId: layersId,
        count: previous.count, foreground: foreground, opaque: true,
        vertexIndex: previous.vertexIndex, vertexCells: previous.vertexCells,
        ordered: previous.ordered, drawOrder: previous.drawOrder,
        drawOrderId: previous.drawOrderId, drawOrderOf: previous.drawOrderOf,
        shownMask: previous.shownMask, okRef: previous.okRef};
      return p.gpuData;
    }
    // Fallback for custom/mock renderers without shader alpha override.
    var colors = previous.colors.slice(), fallbackLayers = new Uint32Array(previous.count);
    var alpha = Math.round(255 * (hiSet ? 0.05 : pointOpacityOf(p)));
    for (var i = 0; i < previous.count; i++) colors[i * 4 + 3] = alpha;
    var fallbackFg = false;
    if (hiSet) forEachHeldCell(hiSet, previous.vertexCells, function (slot) {
      var vertex = previous.vertexIndex[slot] - 1;
      if (!(vertex >= 0)) return;
      colors[vertex * 4 + 3] = Math.round(255 * 0.95);
      fallbackLayers[vertex] = 1; fallbackFg = true;
    });
    p.gpuDataState = state;
    p.gpuData = {positions: previous.positions, colors: colors, layers: fallbackLayers,
      count: previous.count, foreground: fallbackFg, opaque: true,
      vertexIndex: previous.vertexIndex, vertexCells: previous.vertexCells,
      ordered: previous.ordered, drawOrder: previous.drawOrder,
      drawOrderOf: previous.drawOrderOf,
      shownMask: previous.shownMask, okRef: previous.okRef};
    return p.gpuData;
  }

  // A colour-only change (colour variable, palette, gene values, opacity,
  // selection) of a panel that still draws the same cells in the same order
  // keeps its positions: only colour and layer bytes are rebuilt, and the
  // renderer uploads no new geometry.
  var GPU_LITTLE_ENDIAN = new Uint8Array(new Uint32Array([1]).buffer)[0] === 1;
  // Reusable upload scratch buffers: both WebGL2 bufferData/bufferSubData and
  // WebGPU queue.writeBuffer copy synchronously, so panels upload from shared
  // scratch views and keep only monotonic buffer IDs instead of pinning
  // redundant per-panel TypedArrays on the JS heap.
  var gpuBufferSeq = 0;
  var gpuScratch = { positions: null, colors: null, layers: null, order: null };
  function gpuScratchPositions(len) {
    if (!gpuScratch.positions || gpuScratch.positions.length < len) {
      gpuScratch.positions = new Float32Array(len);
    }
    return gpuScratch.positions.subarray(0, len);
  }
  function gpuScratchColors(len) {
    if (!gpuScratch.colors || gpuScratch.colors.length < len) {
      gpuScratch.colors = new Uint8Array(len);
    }
    return gpuScratch.colors.subarray(0, len);
  }
  function gpuScratchLayers(len) {
    if (!gpuScratch.layers || gpuScratch.layers.length < len) {
      gpuScratch.layers = new Uint8Array(len);
    }
    var view = gpuScratch.layers.subarray(0, len);
    view.fill(0);
    return view;
  }
  function gpuScratchOrder(len) {
    if (!gpuScratch.order || gpuScratch.order.length < len) {
      gpuScratch.order = new Uint32Array(len);
    }
    return gpuScratch.order.subarray(0, len);
  }
  var GPU_COLOUR_KEYS = ['mode', 'gene', 'fieldValues', 'fieldColors', 'fieldPalette',
    'fieldConstantColor', 'groupValues', 'groupColors', 'clip', 'opacity', 'selection', 'niche'];
  function updateGpuColors(p, state, hiSet, shownMask) {
    var previous = p.gpuData, oldState = p.gpuDataState, unit = state.unit;
    var order = previous && paintOrder(p);
    if (!previous || !oldState || !previous.vertexIndex || previous.ordered ||
        !unit || unit._pending || panelColorMode(p) === RGB_MODE ||
        (order && !gpuPaintOrder(p, order, previous.count)) ||
        Object.keys(state).some(function (key) {
          return GPU_COLOUR_KEYS.indexOf(key) < 0 && state[key] !== oldState[key];
        })) return null;
    var n = D.n, vertexIndex = previous.vertexIndex, space = spaceById[p.spaceId];
    var cells = space && space._cells && space._cells.length <= n ? space._cells : null;
    if ((previous.vertexCells || null) !== cells) return null;
    var visits = cells ? cells.length : n, drawn = 0, at, i;
    // The vertices were laid out from a mask and positions: with the very same
    // ones (a colour change keeps both) they still fit, and the cells need not
    // be visited again to find out.
    if (previous.shownMask !== shownMask || previous.okRef !== unit.ok) {
      for (at = 0; at < visits; at++) {
        i = cells ? cells[at] : at;
        var shown = !!(unit.ok[i] && shownMask[i]);
        if (shown !== (vertexIndex[at] > 0)) return null;
        if (shown) drawn++;
      }
      if (drawn !== previous.count) return null;
    }
    var count = previous.count;
    var useScratch = typeof gpuUsesBufferIds === 'function' && gpuUsesBufferIds(p);
    var colors = useScratch ? gpuScratchColors(count * 4) : new Uint8Array(count * 4);
    // Layers follow only the selection/niche: keep them, and their upload,
    // when only the colours change.
    var sameLayers = state.selection === oldState.selection &&
      state.niche === oldState.niche;
    var layers = sameLayers ? previous.layers
      : (useScratch ? (hiSet ? gpuScratchLayers(count) : null) : new Uint32Array(count));
    var group = catOf(panelColorMode(p));
    var palette = group ? group.levels.map(function (_level, index) {
      return gpuColor((group.colors && group.colors[index]) || PAL[index % PAL.length]);
    }) : null;
    var missing = group ? gpuColor('#cccccc') : null;
    // A continuous colouring: each colour is one of 256 steps, as in
    // buildGpuData(); a value off the scale (NaN) takes colorOf().
    var scale = group ? null : continuousColours(p), stepRgba = scale ? [] : null;
    var opacity = pointOpacityOf(p), opaque = true, foreground = false;
    var vertex, fastColoured = false;
    if (!hiSet && GPU_LITTLE_ENDIAN && (group || scale)) {
      // No selection: every colour is one of a few (a level's or a step's),
      // written as one 32-bit word, red in the lowest byte.
      var colors32 = new Uint32Array(colors.buffer, colors.byteOffset, count);
      var word = function (rgba) {
        return ((rgba[0] & 255) | ((rgba[1] & 255) << 8) | ((rgba[2] & 255) << 16) |
          ((Math.round(rgba[3] * opacity) & 255) << 24)) >>> 0;
      };
      if (group) {
        var levels = palette.length, levelWords = palette.map(word), missingWord = word(missing);
        var levelSeen = new Uint8Array(levels + 1), levelValues = group.values;
        for (at = 0; at < visits; at++) {
          vertex = vertexIndex[at] - 1;
          if (vertex < 0) continue;
          var level = levelValues[cells ? cells[at] : at];
          if (level == null || level < 0 || level >= levels) {
            levelSeen[levels] = 1; colors32[vertex] = missingWord;
          } else {
            levelSeen[level] = 1; colors32[vertex] = levelWords[level];
          }
        }
        if (levelSeen[levels] && missing[3] !== 255) opaque = false;
        for (var seenLevel = 0; seenLevel < levels; seenLevel++) {
          if (levelSeen[seenLevel] && palette[seenLevel][3] !== 255) opaque = false;
        }
      } else {
        var stepWords = new Uint32Array(256), stepKnown = new Uint8Array(256);
        var scaleValues = scale.values, scaleRange = scale.range || _clipVal, scaleSpan = scale.span;
        var scaleMissing = scale.missing, fullRange = scaleRange && scaleRange.hi > scaleRange.lo;
        var rangeLow = scaleRange ? scaleRange.lo : 0;
        var rangeWidth = scaleRange ? scaleRange.hi - scaleRange.lo : 1;
        for (at = 0; at < visits; at++) {
          vertex = vertexIndex[at] - 1;
          if (vertex < 0) continue;
          i = cells ? cells[at] : at;
          var cellValue = scaleValues[i], colourStep = -1, colourWord;
          if (!(scaleMissing && (cellValue == null || isNaN(cellValue)))) {
            // clipT(), inlined.
            colourStep = Math.round((!scaleRange ? cellValue / scaleSpan
              : !fullRange ? 0
              : Math.max(0, Math.min(1, (cellValue - rangeLow) / rangeWidth))) * 255);
          }
          if (colourStep >= 0 && colourStep <= 255) {
            if (!stepKnown[colourStep]) {
              var stepRgbaNow = gpuColor(scale.colour(colourStep));
              stepWords[colourStep] = word(stepRgbaNow);
              stepKnown[colourStep] = 1;
              if (stepRgbaNow[3] !== 255) opaque = false;
            }
            colourWord = stepWords[colourStep];
          } else {
            var offScale = gpuColor(colorOf(i, p));
            if (offScale[3] !== 255) opaque = false;
            colourWord = word(offScale);
          }
          colors32[vertex] = colourWord;
        }
      }
      fastColoured = true;
    }
    for (at = 0; !fastColoured && at < visits; at++) {
      i = cells ? cells[at] : at;
      vertex = vertexIndex[at] - 1;
      if (vertex < 0) continue;
      var fg = !!(hiSet && hiSet.has(i));
      var alpha = hiSet ? (fg ? 0.95 : 0.05) : opacity;
      var category = group && group.values[i];
      var rgba;
      if (group) {
        rgba = category == null || category < 0 || category >= palette.length ? missing : palette[category];
      } else if (scale) {
        var value = scale.values[i];
        var step = scale.missing && (value == null || isNaN(value)) ? -1
          : Math.round(clipT(value, scale.span, scale.range) * 255);
        rgba = step >= 0 && step <= 255
          ? (stepRgba[step] || (stepRgba[step] = gpuColor(scale.colour(step))))
          : gpuColor(colorOf(i, p));
      } else {
        rgba = gpuColor(colorOf(i, p));
      }
      if (rgba[3] !== 255) opaque = false;
      colors[vertex * 4] = rgba[0];
      colors[vertex * 4 + 1] = rgba[1];
      colors[vertex * 4 + 2] = rgba[2];
      colors[vertex * 4 + 3] = Math.round(rgba[3] * alpha);
      if (!sameLayers && layers) layers[vertex] = fg ? 1 : 0;
      foreground = foreground || fg;
    }
    var nextLayers = sameLayers ? previous.layers
      : (useScratch ? (foreground ? layers : null) : layers);
    var nextLayersId = !useScratch ? null
      : (sameLayers ? previous.layersId : (foreground ? ++gpuBufferSeq : 0));
    var sameOrder = !!(order && previous.drawOrderOf === order &&
      (previous.drawOrder || previous.drawOrderId > 0));
    var nextDrawOrder = !order ? null
      : (sameOrder ? previous.drawOrder : gpuDrawOrder(order, cells, vertexIndex, count, useScratch));
    var nextDrawOrderId = !useScratch ? null
      : (!order ? 0 : (sameOrder ? previous.drawOrderId : ++gpuBufferSeq));
    p.gpuDataState = state;
    p.gpuData = {positions: previous.positions,
      positionsId: useScratch ? previous.positionsId : null,
      colors: colors, colorsId: useScratch ? ++gpuBufferSeq : null,
      layers: nextLayers, layersId: nextLayersId,
      count: count, foreground: foreground,
      opaque: opaque,
      vertexIndex: vertexIndex, vertexCells: cells, ordered: false,
      drawOrder: nextDrawOrder, drawOrderId: nextDrawOrderId,
      drawOrderOf: order || null,
      shownMask: shownMask, okRef: unit.ok};
    return p.gpuData;
  }

  function buildGpuData(p, shownMask, shownCount) {
    var state = gpuDataState(p);
    if (sameGpuDataState(state, p.gpuDataState)) return p.gpuData;
    var rgb = panelColorMode(p) === RGB_MODE;
    var hiSet = (sel && sel.size) ? sel : nicheSet;
    var selectionData = updateGpuSelection(p, state, hiSet);
    if (selectionData) return selectionData;
    var colourData = updateGpuColors(p, state, hiSet, shownMask);
    if (colourData) return colourData;
    var useScratch = gpuUsesBufferIds(p);
    var unit = state.unit, order = paintOrder(p), n = D.n;
    var gpuOrder = rgb ? null : gpuPaintOrder(p, order, shownCount);
    if (gpuOrder) order = null;
    var shared = window.CerebroSharedDatasetState;
    var sharedName = null;
    var currentSpace = spaceById[p.spaceId];
    // A spatial scene's panel visits and uploads only the scene's cells, in
    // a paint order through its own list (panelPaintSequence()). A vertex
    // slot is a position in that list, else the cell itself.
    var cells = currentSpace && currentSpace._cells &&
      currentSpace._cells.length <= n ? currentSpace._cells : null;
    var seq = cells && order ? panelPaintSequence(cells, order) : null;
    var visits = cells ? cells.length : n, slot;
    var capacity = cells ? Math.min(shownCount, cells.length) : shownCount;
    if (shared && shownCount === n && !order && !cells && currentSpace) {
      Object.keys(shared.projections || {}).some(function (name) {
        var projection = shared.projections[name];
        if (projection.x !== currentSpace.x || projection.y !== currentSpace.y) return false;
        sharedName = name; return true;
      });
    }
    var projectionCache = sharedName && shared.projections[sharedName];
    var positions = sharedName && shared.gpuPositions[sharedName];
    var sharedPositionsReady = !!(positions &&
      positions.length === capacity * 2 && projectionCache &&
      Number.isInteger(projectionCache.gpuPositionCount));
    if (!positions || positions.length !== capacity * 2) {
      if (sharedName) {
        positions = new Float32Array(capacity * 2);
        shared.gpuPositions[sharedName] = positions;
      } else {
        positions = useScratch ? gpuScratchPositions(capacity * 2) : new Float32Array(capacity * 2);
      }
      sharedPositionsReady = false;
    }
    var colors = useScratch ? gpuScratchColors(capacity * 4) : new Uint8Array(capacity * 4);
    var layers = useScratch ? null : new Uint32Array(capacity);
    var categoricalGroup = rgb ? null : catOf(panelColorMode(p));
    var categoricalRgba = categoricalGroup
      ? categoricalGroup.levels.map(function (_level, index) {
        var levelColour = (categoricalGroup.colors && categoricalGroup.colors[index]) ||
          PAL[index % PAL.length];
        return gpuColor(legendDimmed(index) ? legendDimColour(levelColour) : levelColour);
      }) : null;
    var missingCategoricalRgba = categoricalGroup ? gpuColor('#cccccc') : null;
    var vertexIndex = rgb ? null : new Int32Array(cells ? cells.length : n), opaque = true;
    var foreground = false, out = 0;
    var pending = unit._pending, cmx = 0, cmy = 0, validCount = 0;
    var singleGroup = !order && !hiSet && !rgb && shownCount === n &&
      state.groupValues && state.groupColors &&
      state.groupColors.indexOf(',') < 0;
    var flatColor = singleGroup ? state.groupColors :
      (!order && !hiSet && !rgb && shownCount === n &&
        state.fieldConstantColor);
    if (flatColor) {
      if (sharedPositionsReady && !pending) {
        out = projectionCache.gpuPositionCount;
        if (vertexIndex) {
          var vertex = 0;
          for (var i = 0; i < n; i++) if (unit.ok[i]) vertexIndex[i] = ++vertex;
        }
      } else {
        for (var visit = 0; visit < visits; visit++) {
          var i = cells ? cells[visit] : visit;
          slot = visit;
          if (pending) {
            var x = pending.x[i], y = pending.y[i];
            if (x != null && y != null && isFinite(x) && isFinite(y)) {
              unit.nx[i] = (x - unit.x0) * unit.k;
              unit.ny[i] = (y - unit.y0) * unit.ky;
              unit.ok[i] = 1;
              cmx += unit.nx[i]; cmy += unit.ny[i]; validCount++;
              unit.occ[occIdx(unit.ny[i]) * OCC + occIdx(unit.nx[i])] = 1;
            }
          }
          if (!unit.ok[i]) continue;
          if (vertexIndex) vertexIndex[slot] = out + 1;
          positions[out * 2] = unit.nx[i];
          positions[out * 2 + 1] = unit.ny[i];
          out++;
        }
      }
      var flatRgba = gpuColor(flatColor);
      opaque = flatRgba[3] === 255;
      var flatAlpha = Math.round(flatRgba[3] * pointOpacityOf(p));
      var packedRgba = (flatRgba[0] | (flatRgba[1] << 8) |
        (flatRgba[2] << 16) | (flatAlpha << 24)) >>> 0;
      new Uint32Array(colors.buffer, colors.byteOffset, out).fill(packedRgba);
    } else if (categoricalGroup && !hiSet) {
      // Colour by group, nothing highlighted: one packed RGBA per level, with
      // the panel's opacity, written as one 32-bit word per cell (1.3 million
      // cells: 0.1 s less than four bytes and a rounding each).
      var levelAlpha = pointOpacityOf(p);
      var packLevel = function (rgba) {
        return (rgba[0] | (rgba[1] << 8) | (rgba[2] << 16) |
          (Math.round(rgba[3] * levelAlpha) << 24)) >>> 0;
      };
      var levelWords = new Uint32Array(categoricalRgba.map(packLevel));
      var levelOpaque = categoricalRgba.map(function (rgba) { return rgba[3] === 255; });
      var missingWord = packLevel(missingCategoricalRgba);
      var missingOpaque = missingCategoricalRgba[3] === 255;
      var levelCount = levelWords.length;
      var words = new Uint32Array(colors.buffer, colors.byteOffset, capacity);
      var levelValues = categoricalGroup.values;
      for (var cat_at = 0; cat_at < visits; cat_at++) {
        slot = cells ? (seq ? seq[cat_at] : cat_at) : (order ? order[cat_at] : cat_at);
        i = cells ? cells[slot] : slot;
        if (pending) {
          x = pending.x[i]; y = pending.y[i];
          if (x != null && y != null && isFinite(x) && isFinite(y)) {
            unit.nx[i] = (x - unit.x0) * unit.k;
            unit.ny[i] = (y - unit.y0) * unit.ky;
            unit.ok[i] = 1;
            cmx += unit.nx[i]; cmy += unit.ny[i]; validCount++;
            unit.occ[occIdx(unit.ny[i]) * OCC + occIdx(unit.nx[i])] = 1;
          }
        }
        if (!unit.ok[i] || !shownMask[i]) continue;
        vertexIndex[slot] = out + 1;
        positions[out * 2] = unit.nx[i];
        positions[out * 2 + 1] = unit.ny[i];
        var level = levelValues[i];
        if (level == null || level < 0 || level >= levelCount) {
          words[out] = missingWord;
          if (!missingOpaque) opaque = false;
        } else {
          words[out] = levelWords[level];
          if (!levelOpaque[level]) opaque = false;
        }
        out++;
      }
    } else if (!rgb && !hiSet && continuousColours(p)) {
      // A continuous colouring, nothing highlighted: every colour is one of 256
      // steps (colorOf()), packed once with the panel's opacity. A value off
      // the scale (NaN) takes colorOf() as before.
      var scale = continuousColours(p), stepAlpha = pointOpacityOf(p);
      var stepWords = new Uint32Array(256), stepOpaque = new Uint8Array(256);
      var stepDone = new Uint8Array(256);
      var stepWordsOut = new Uint32Array(colors.buffer, colors.byteOffset, capacity);
      var stepWord = function (rgba) {
        return (rgba[0] | (rgba[1] << 8) | (rgba[2] << 16) |
          (Math.round(rgba[3] * stepAlpha) << 24)) >>> 0;
      };
      for (var step_at = 0; step_at < visits; step_at++) {
        slot = cells ? (seq ? seq[step_at] : step_at) : (order ? order[step_at] : step_at);
        i = cells ? cells[slot] : slot;
        if (pending) {
          x = pending.x[i]; y = pending.y[i];
          if (x != null && y != null && isFinite(x) && isFinite(y)) {
            unit.nx[i] = (x - unit.x0) * unit.k;
            unit.ny[i] = (y - unit.y0) * unit.ky;
            unit.ok[i] = 1;
            cmx += unit.nx[i]; cmy += unit.ny[i]; validCount++;
            unit.occ[occIdx(unit.ny[i]) * OCC + occIdx(unit.nx[i])] = 1;
          }
        }
        if (!unit.ok[i] || !shownMask[i]) continue;
        vertexIndex[slot] = out + 1;
        positions[out * 2] = unit.nx[i];
        positions[out * 2 + 1] = unit.ny[i];
        var value = scale.values[i];
        var step = scale.missing && (value == null || isNaN(value)) ? -1
          : Math.round(clipT(value, scale.span, scale.range) * 255);
        if (step >= 0 && step <= 255) {
          if (!stepDone[step]) {
            var stepRgba = gpuColor(scale.colour(step));
            stepWords[step] = stepWord(stepRgba);
            stepOpaque[step] = stepRgba[3] === 255 ? 1 : 0;
            stepDone[step] = 1;
          }
          stepWordsOut[out] = stepWords[step];
          if (!stepOpaque[step]) opaque = false;
        } else {
          var offRgba = gpuColor(colorOf(i, p));
          stepWordsOut[out] = stepWord(offRgba);
          if (offRgba[3] !== 255) opaque = false;
        }
        out++;
      }
    } else {
      if (useScratch) layers = rgb || hiSet ? gpuScratchLayers(capacity) : null;
      for (var at = 0; at < visits; at++) {
        slot = cells ? (seq ? seq[at] : at) : (order ? order[at] : at);
        i = cells ? cells[slot] : slot;
        if (pending) {
          x = pending.x[i]; y = pending.y[i];
          if (x != null && y != null && isFinite(x) && isFinite(y)) {
            unit.nx[i] = (x - unit.x0) * unit.k;
            unit.ny[i] = (y - unit.y0) * unit.ky;
            unit.ok[i] = 1;
            cmx += unit.nx[i]; cmy += unit.ny[i]; validCount++;
            unit.occ[occIdx(unit.ny[i]) * OCC + occIdx(unit.nx[i])] = 1;
          }
        }
        if (!unit.ok[i] || !shownMask[i]) continue;
        if (vertexIndex) vertexIndex[slot] = out + 1;
        positions[out * 2] = unit.nx[i];
        positions[out * 2 + 1] = unit.ny[i];
        // A channel with no gene yet has no values (as rgbAt() reads it).
        var packedRgb = rgb
          ? rgbGpuColor(D.rgb && D.rgb.r ? D.rgb.r[i] : 0,
            D.rgb && D.rgb.g ? D.rgb.g[i] : 0,
            D.rgb && D.rgb.b ? D.rgb.b[i] : 0) : 0;
        var fg = rgb ? !!(packedRgb & 0x1000000) : !!(hiSet && hiSet.has(i));
        var alpha = hiSet ? (fg ? 0.95 : 0.05)
          : rgb ? (fg ? 1 : 0.5 * pointOpacityOf(p)) : pointOpacityOf(p);
        if (rgb) {
          colors[out * 4] = packedRgb & 255;
          colors[out * 4 + 1] = (packedRgb >>> 8) & 255;
          colors[out * 4 + 2] = (packedRgb >>> 16) & 255;
          colors[out * 4 + 3] = Math.round(255 * alpha);
        } else {
          var category = categoricalGroup && categoricalGroup.values[i];
          var rgba = categoricalGroup
            ? (category == null || category < 0 || category >= categoricalRgba.length
              ? missingCategoricalRgba : categoricalRgba[category])
            : gpuColor(colorOf(i, p));
          if (rgba[3] !== 255) opaque = false;
          colors[out * 4] = rgba[0];
          colors[out * 4 + 1] = rgba[1];
          colors[out * 4 + 2] = rgba[2];
          colors[out * 4 + 3] = Math.round(rgba[3] * alpha);
        }
        if (layers) layers[out] = fg ? 1 : 0;
        foreground = foreground || fg;
        out++;
      }
    }
    if (pending) {
      unit.sat = occSAT(unit.occ);
      unit.cmx = validCount ? cmx / validCount : 0.5;
      unit.cmy = validCount ? cmy / validCount : 0.5;
      delete unit._pending;
    }
    if (projectionCache && !unit._pending) {
      projectionCache.unit = unit;
      projectionCache.gpuPositionCount = out;
    }
    var drawOrder = gpuOrder && out ? gpuDrawOrder(gpuOrder, cells, vertexIndex, out, useScratch) : null;
    var finalPositions = useScratch && out < positions.length / 2
      ? positions.subarray(0, out * 2) : positions;
    var finalColors = useScratch && out < colors.length / 4
      ? colors.subarray(0, out * 4) : colors;
    var finalLayers = !useScratch ? layers
      : (foreground && layers ? (out < layers.length ? layers.subarray(0, out) : layers) : null);
    p.gpuDataState = state;
    p.gpuData = {
      positions: finalPositions,
      positionsId: useScratch ? ++gpuBufferSeq : null,
      colors: finalColors,
      colorsId: useScratch ? ++gpuBufferSeq : null,
      layers: finalLayers,
      layersId: useScratch ? (finalLayers ? ++gpuBufferSeq : 0) : null,
      count: out,
      opaque: !rgb && opaque,
      vertexIndex: vertexIndex,
      vertexCells: cells,
      foreground: foreground,
      ordered: !!order,
      drawOrder: drawOrder,
      drawOrderId: useScratch ? (drawOrder ? ++gpuBufferSeq : 0) : null,
      drawOrderOf: gpuOrder && out ? gpuOrder : null,
      shownMask: shownMask,
      okRef: unit.ok
    };
    return p.gpuData;
  }

  function drawGpuPoints(p, shownMask, shownCount, border) {
    if (gpuCandidate(p) && !p.gpu) attachGpu(p);
    if (!gpuEligible(p)) { hideGpu(p); return false; }
    var data, ok;
    try {
      data = buildGpuData(p, shownMask, shownCount);
      p.gpu.setData(data);
      if (gpuUsesBufferIds(p)) {
        // Both WebGL2 and WebGPU copy uploaded bytes synchronously, so release
        // temporary scratch views immediately after upload; the renderer tracks
        // unchanged buffers via `*Id` tokens.
        data.positions = null;
        data.colors = null;
        data.layers = null;
        data.drawOrder = null;
      }
      var hiSet = (sel && sel.size) ? sel : nicheSet;
      var alpha = gpuUsesUniformAlpha(p) && data.opaque && panelColorMode(p) !== RGB_MODE
        ? { background: hiSet ? 0.05 : pointOpacityOf(p), foreground: 0.95 }
        : null;
      ok = p.gpu.draw({
        view: p.view || { cx: 0.5, cy: 0.5, span: 1 },
        rect: panelRect(p),
        pointSize: p._renderPointSize,
        border: border ? { color: gpuColor(border.color), width: border.width } : null,
        alpha: alpha
      });
    } catch (error) {
      return failOver(p) && drawGpuPoints(p, shownMask, shownCount, border);
    }
    if (!ok) { disableGpu(p); return false; }
    setGpuLayerVisible(p, true);
    p.gpuCanvas.dataset.pointCount = String(data.count);
    return true;
  }

  function requestSingleAux() {
    var id = singleActive, view = id && singleView(id);
    if (view && CLIENT_SUMMARY_VIEWS[id]) requestSelectionSpec(view.dataset_context);
    var token = CBViewState.specialistLifecycle.requestAux(view);
    if (token == null) return;
    requestAnimationFrame(function () {
      requestAnimationFrame(function () {
        if (singleView(id) !== view || view.data.wire_token !== token || singleActive !== id) {
          if (view._auxPending === token) view._auxPending = null;
          return;
        }
        var cached = singleAuxCache[id], reuse = view.data.aux_reuse;
        if (reuse != null && cached && Number(cached.aux_origin_token) === Number(reuse) &&
            sameDatasetContext(cached.dataset_context, view.dataset_context)) {
          applySingleAux(Object.assign({}, cached, {
            wire_token: token, render_token: view.aux_render_token
          }));
          if (view._auxToken === token) return;
        }
        Shiny.setInputValue('cell_view_aux_request', {id:id, wire_token:token, dataset_context:view.dataset_context}, {priority:'event'});
      });
    });
  }

  function cloneBaseState(p) {
    var space = spaceById[p.spaceId];
    // The clonal chart uses batched Canvas paths to preserve their overlap
    // semantics. Its unchanged base must not be repainted for hover elsewhere.
    if (!D || D.n < GPU_MIN_CELLS || !space || space !== spaceById.clone ||
        !space._axisSpec || !space._unit || space._unit.nz ||
        space.trajectory || (space.hulls && space.hulls.length) || isSpatialSpace(space)) {
      p.cloneBase = null;
      return null;
    }
    var state = gpuDataState(p), border = space.pointBorder || pictureOutline(p);
    if (!border && bordersOn) border = {color:'rgba(90,90,90,.42)',width:0.7};
    state.axes = space._axisSpec;
    state.width = p.canvas.width; state.height = p.canvas.height;
    state.logicalWidth = p.W; state.logicalHeight = p.H;
    state.pixelRatio = window.devicePixelRatio || 1;
    state.pointSize = p._renderPointSize;
    state.borderColor = border && border.color; state.borderWidth = border && border.width;
    state.viewX = p.view && p.view.cx; state.viewY = p.view && p.view.cy;
    state.viewSpan = p.view && p.view.span;
    return state;
  }

  function restoreCloneBase(p, state) {
    var cached = p.cloneBase;
    if (!state || !cached || !sameGpuDataState(state, cached.state)) return false;
    var c = p.ctx;
    c.save(); c.setTransform(1, 0, 0, 1, 0, 0);
    c.globalAlpha = 1; c.globalCompositeOperation = 'copy';
    c.drawImage(cached.canvas, 0, 0); c.restore();
    c.globalAlpha = cached.alpha; c.fillStyle = cached.fill;
    c.strokeStyle = cached.stroke; c.lineWidth = cached.lineWidth;
    return true;
  }

  function rememberCloneBase(p, state) {
    var previous = p.cloneBase;
    var canvas = previous ? previous.canvas : document.createElement('canvas');
    if (canvas.width !== p.canvas.width) canvas.width = p.canvas.width;
    if (canvas.height !== p.canvas.height) canvas.height = p.canvas.height;
    var copy = canvas.getContext('2d');
    copy.setTransform(1, 0, 0, 1, 0, 0); copy.globalAlpha = 1;
    copy.globalCompositeOperation = 'copy'; copy.drawImage(p.canvas, 0, 0);
    p.cloneBase = {state:state,canvas:canvas,alpha:p.ctx.globalAlpha,
      fill:p.ctx.fillStyle,stroke:p.ctx.strokeStyle,lineWidth:p.ctx.lineWidth};
  }

  // Square mode's frame: a light grey line just outside the plot's square,
  // in the padding the projection leaves around it.
  function drawSquareFrame(p, c) {
    var frame = p._squareFrame;
    if (!frame || !c) return;
    var inset = 6;
    var x = Math.round(frame.x - inset) + 0.5, y = Math.round(frame.y - inset) + 0.5;
    var side = Math.round(frame.size + 2 * inset) - 1;
    c.save();
    c.strokeStyle = 'rgba(203, 213, 225, 0.6)';
    c.lineWidth = 1;
    c.strokeRect(x, y, side, side);
    c.restore();
  }
  function draw(p, shownMask, shownCount) {
    p._resizedUndrawn = false;
    scheduleAutoSizeSync();
    markGridPending(p);
    var c = p.ctx; clearPanelLayers(p);
    if (needsUnderlay(p)) attachUnderlay(p);
    var underlay = p.underlayCtx || c;
    updateCanvasDescription(p);
    if (!p.ok) { hideGpu(p); return; }
    p._renderPointSize = pointSizeOf(p);
    var panelPointOpacity = pointOpacityOf(p);
    var cloneState = cloneBaseState(p), cachedBase = restoreCloneBase(p, cloneState);
    if (!cachedBase) {
      drawSquareFrame(p, underlay);
      drawImage(p, underlay);
      drawHulls(p, underlay);
      drawTrajectory(p, underlay);
      drawAxes(p);
    }
    // One two-layer pass: background on layer 0, foreground on layer 1 (on top).
    // The foreground is the "meaningful" set — expressing cells in RGB mode,
    // otherwise the selected cells. Alpha: with a selection, selected stay solid
    // and the rest fade; with none, RGB dims its grey substrate, else the opacity
    // slider governs. Both the layering and the paint go through one code path.
    // Highlight set = the lasso selection, or (Trekker) the picked nucleus's
    // niche. Cells in it stay solid; everything else fades.
    var n = D.n, i, rgb = panelColorMode(p) === RGB_MODE;
    var space = spaceById[p.spaceId], border = space && space.pointBorder;
    if (!border) border = pictureOutline(p);
    if (!border && bordersOn) {
      border = { color: 'rgba(90,90,90,.42)', width: 0.7 };
    }
    var hiSet = (sel && sel.size) ? sel : nicheSet;
    // shown(i) (= visible + activeCell) is stable across this draw but is tested
    // 2n times below (two layers) plus once in the evidence pass; precompute it
    // once. Uint8 mask, indexed instead of recomputed — halves the per-cell work
    // on the hot lasso-drag redraw path.
    if (!shownMask || shownMask.length !== n) {
      var shown = shownState(p);
      shownMask = shown.mask;
      shownCount = shown.count;
    }
    // Within one layer the alpha is CONSTANT (it depends only on fg/hiSet, which
    // is what defines the layer), so a layer can be drawn as one path per colour
    // instead of one path per cell. On a large data set that turns ~n canvas
    // operations per frame into ~(number of distinct colours), which is what
    // makes a 100k-cell lasso drag usable at all.
    //
    // It is not free: inside a single path, overlapping same-colour dots fill
    // ONCE, so dense regions lose the alpha build-up that per-cell fills give.
    // That build-up reads as density, so the per-cell path is kept for the data
    // sets where it is visible and affordable, and batching only kicks in past
    // the size where the frame cost dominates.
    var BATCH_MIN = 20000;
    // Ascending-value order for a continuous colouring; null (= natural order)
    // otherwise. In the batched path this also fixes the ORDER OF THE BUCKETS:
    // they are created as their first member is met, and object keys keep
    // insertion order, so filling them low-to-high paints them low-to-high.
    var pointsDrawn = cachedBase || drawGpuPoints(p, shownMask, shownCount, border);
    if (!pointsDrawn && p.gpuTransformOnly) return;
    if (!pointsDrawn) ensureScreenProjection(p);
    var ord = pointsDrawn ? null : paintOrder(p);
    // Colour buckets reorder interleaved cells. Preserve input order for
    // unsorted expression fields, including the Canvas fallback on large data.
    var orderedField = fieldForMode(panelColorMode(p));
    var preserveInputOrder = orderedField && orderedField.paintOrder === false;
    for (var layer = 0; !pointsDrawn && layer < 2; layer++) {
      var alpha = hiSet ? (layer === 1 ? 0.95 : 0.05)
        : rgb ? (layer === 1 ? 1 : 0.5 * panelPointOpacity) : panelPointOpacity;
      if (n >= BATCH_MIN && !preserveInputOrder) {
        var buckets = null;
        for (var oi = 0; oi < n; oi++) {
          i = ord ? ord[oi] : oi;
          if (!p.ok[i] || !shownMask[i]) continue;
          if ((layer === 0) === (rgb ? rgbExpressing(i) : !!(hiSet && hiSet.has(i)))) continue;
          var col = colorOf(i, p);
          if (!buckets) buckets = {};
          (buckets[col] || (buckets[col] = [])).push(i);
        }
        if (buckets) {
          c.globalAlpha = alpha;
          for (var col2 in buckets) {
            var idx = buckets[col2];
            c.fillStyle = col2;
            c.beginPath();
            for (var b = 0; b < idx.length; b++) {
              var j = idx[b], rj = radiusOf(p, j);
              c.moveTo(p.sx[j] + rj, p.sy[j]);
              c.arc(p.sx[j], p.sy[j], rj, 0, 6.2832);
            }
            c.fill();
            if (border) {
              c.strokeStyle = border.color; c.lineWidth = border.width; c.stroke();
            }
          }
        }
        continue;
      }
      for (var oj = 0; oj < n; oj++) {
        i = ord ? ord[oj] : oj;
        if (!p.ok[i] || !shownMask[i]) continue;
        var fg = rgb ? rgbExpressing(i) : !!(hiSet && hiSet.has(i));
        if ((layer === 0) === fg) continue;   // bg on layer 0, fg on layer 1
        paintCell(p, i, alpha, border);
      }
    }
    if (!pointsDrawn && cloneState) rememberCloneBase(p, cloneState);
    // Trekker: ring nuclei that carry positioning evidence.
    if (evidenceOn && D.trekker && D.trekker.evidence) {
      c.globalAlpha = 1; c.strokeStyle = '#1f2937'; c.lineWidth = 1.4;
      for (i = 0; i < n; i++) {
        if (!p.ok[i] || !shownMask[i] || D.trekker.evidence[i] !== 1) continue;
        c.beginPath(); c.arc(pointScreenX(p, i), pointScreenY(p, i),
          p._renderPointSize + 2.5, 0, 6.2832); c.stroke();
      }
    }
    drawAxes3D(p);
    drawGroupLabels(p);
    // picked cell ring
    if (pick != null && p.ok[pick]) {
      c.globalAlpha = 1; c.strokeStyle = '#f97316'; c.lineWidth = 2.2;
      c.beginPath(); c.arc(pointScreenX(p, pick), pointScreenY(p, pick),
        p._renderPointSize + 4, 0, 6.2832); c.stroke();
    }
    // Trekker: dashed niche-radius circle around the picked nucleus (physical
    // panel). Radius µm → screen px via the same data→unit→screen scale.
    if (pick != null && !sel && D.trekker && panelIsTrekker(p) && p.ok[pick]) {
      var trekker = trekkerSpace();
      var nu = trekker && trekker._unit;
      if (nu && p._SX != null && p._SY != null) {
        var viewScale = p.view ? 1 / p.view.span : 1;
        var radiusX = nicheRadius * nu.k * p._SX * viewScale;
        var radiusY = nicheRadius * nu.k * p._SY * viewScale;
        c.globalAlpha = 1;
        c.fillStyle = 'rgba(249,115,22,.10)';
        c.beginPath();
        c.ellipse(pointScreenX(p, pick), pointScreenY(p, pick),
          radiusX, radiusY, 0, 0, 6.2832);
        c.fill();
        c.strokeStyle = '#f97316'; c.lineWidth = 2.5; c.setLineDash([7, 4]);
        c.beginPath();
        c.ellipse(pointScreenX(p, pick), pointScreenY(p, pick),
          radiusX, radiusY, 0, 0, 6.2832);
        c.stroke();
        c.setLineDash([]);
      }
    }
    // Match the specialist Projection canvas: keep the light fill and solid
    // outline after selection so the active region remains immediately legible.
    // A lasso still being drawn lives on the interaction layer instead.
    if (!(p.drag && p.moved)) strokeOutline(c, lassoToScreen(p));
    c.globalAlpha = 1;
    // Its own canvas — drawn last so it also settles after a view change.
    drawMinimap(p);
    // A pinned tooltip points at a cell, so it has to move when the cell does —
    // a pan, a zoom, a rotation. Left where it was, it would be labelling
    // whatever the view slid underneath it.
    repositionPinned(p);
    p.canvas.dataset.pointCount = String(D.n);
    drawHoverOverlay(p);
  }

  function strokeOutline(c, outline) {
    if (!outline || outline.length < 2) return;
    c.globalAlpha = 1; c.strokeStyle = '#ff7013'; c.lineWidth = 1.6;
    c.beginPath(); c.moveTo(outline[0][0], outline[0][1]);
    for (var q = 1; q < outline.length; q++) c.lineTo(outline[q][0], outline[q][1]);
    c.closePath();
    c.fillStyle = 'rgba(255,112,19,.07)'; c.fill(); c.stroke();
  }

  // The interaction layer: the hover ring, and a lasso or box while it is being
  // dragged, so a drag frame redraws neither the points nor the decorations.
  // Attached lazily on first hover/drag so multi-panel grids do not allocate
  // dozens of unused overlay canvases up front.
  function drawHoverOverlay(p) {
    var dragging = !!(p.drag && p.moved);
    var hovering = hoverCell != null && hoverCell !== pick &&
      !!(p.ok && p.ok[hoverCell]) &&
      (singleActive || linkedHoverOn || p === hoverPanel);
    if (!dragging && !hovering) {
      if (p.interactionCtx) p.interactionCtx.clearRect(0, 0, p.W, p.H);
      return;
    }
    if (!p.interactionCtx) attachInteractionLayer(p);
    var c = p.interactionCtx;
    if (!c) return;
    c.clearRect(0, 0, p.W, p.H);
    if (dragging) strokeOutline(c, p.lasso);
    if (!hovering) return;
    // Thinner and cooler than the pick ring so hover and selection never read
    // as the same state.
    c.globalAlpha = 1; c.strokeStyle = '#0f172a'; c.lineWidth = 1.6;
    c.beginPath();
    c.arc(pointScreenX(p, hoverCell), pointScreenY(p, hoverCell),
      p._renderPointSize + 3.5, 0, 6.2832);
    c.stroke();
    c.strokeStyle = 'rgba(255,255,255,0.85)'; c.lineWidth = 1;
    c.beginPath();
    c.arc(pointScreenX(p, hoverCell), pointScreenY(p, hoverCell),
      p._renderPointSize + 5, 0, 6.2832);
    c.stroke();
  }

  function drawHoverAll() {
    panels.forEach(function (p) {
      if (p.spaceId) drawHoverOverlay(p);
    });
  }
  // Live "showing N / M cells" readout — the single feedback that a filter or
  // subsample took effect, regardless of what the panels are coloured by.
  function renderShownCount(n) {
    var el = $('cv-shown'); if (!el || !D) return;
    // Hidden entirely when nothing is filtered out; only surfaces to explain a
    // reduced view (group filter, subsample, or legend-hide).
    if (n >= D.n) { el.style.display = 'none'; return; }
    el.style.display = '';
    el.textContent = 'showing ' + fmt(n) + ' of ' + fmt(D.n) + ' cells';
  }
  var drawAllDeferred = false;
  function drawAll() {
    if (drawAllDeferred || (awaitingSupplement && awaitingSupplement === D)) return;
    // Read every panel's place before any is drawn (drawing can dirty layout).
    var off = panels.map(function (p) { return p.spaceId ? offStage(p) : false; });
    var onStage = [];
    panels.forEach(function (p, index) {
      if (!p.spaceId) { p.cloneBase = null; return; }
      // A panel not on stage is drawn when it comes near (offStage()).
      if (off[index]) { p._resizedUndrawn = true; return; }
      onStage.push(p);
    });
    runDrawQueue(onStage, {
      prepare: function (p) {
        if (p._pendingSize) {
          var size = p._pendingSize;
          resizePanel(p, size[0], size[1]);
        }
      },
      onFirstShown: function (state) {
        renderShownCount(state.count);
      },
      onComplete: function () {
        updateResetButtons();
      }
    });
  }
  // One panel whose own view changed (zoom, reset): the others are unchanged.
  function drawPanel(p) {
    if (drawAllDeferred || !p || !p.spaceId ||
        (awaitingSupplement && awaitingSupplement === D)) return;
    // A panel not on stage (offStage()) is drawn when it comes near, also
    // when its cells arrive.
    if (offStage(p)) { p._resizedUndrawn = true; return; }
    var state = shownState(p);
    draw(p, state.mask, state.count);
    updateResetButtons();
  }
  // A section of a streaming grid whose cells are still on their way shimmers;
  // it fades in when they come.
  function markGridPending(p) {
    if (!p.pane) return;
    var space = spaceById[p.spaceId];
    var pending = !!(space && space._gridPending);
    var was = p.pane.classList.contains('cv-pane-pending');
    if (pending === was) return;
    p.pane.classList.toggle('cv-pane-pending', pending);
    if (!pending) {
      p.pane.classList.add('cv-pane-arrived');
      clearTimeout(p._arrivedTimer);
      p._arrivedTimer = setTimeout(function () {
        p.pane.classList.remove('cv-pane-arrived');
      }, 400);
    }
  }
  // Drop any committed lasso outlines when an interaction deliberately changes
  // what the region means (for example a new selection or selection zoom).
  // Returns true if anything was cleared.
  // Seed the dataset-level point size once, then leave user changes alone.
  var psSeeded = false;
  function autoPointSize() {
    if (!D) return;
    psSeeded = true;
    var configured = D.default_point_size == null
      ? NaN : Number(D.default_point_size);
    var v;
    v = isFinite(configured) ? Math.max(0, Math.min(20, configured)) : DEFAULT_POINT_SIZE;
    ps = Math.round(v * 5) / 5;                    // slider step is 0.2
    setLinkedSliderValue('cv-ps', ps);
  }

  // ---- the shared More settings overlay ------------------------------------
  // The app-wide settings_drawer.js owns mounting, focus and overlay state.
  // This renderer only requests closure when its data context resets.
  function closeMore() {
    var drawer = $('cv-more');
    if (!drawer || !drawer.classList.contains('is-open')) return;
    var close = drawer.querySelector('[data-cerebro-drawer-close]');
    if (close) close.click();
  }

  function clearLassos() {
    var any = false;
    panels.forEach(function (p) {
      if (p.lasso || p.lassoData) { p.lasso = null; p.lassoData = null; any = true; }
    });
    return any;
  }

  // Linked views uses the same Shiny slider widget as Projection. Programmatic
  // state restores update its existing ionRangeSlider instance instead of
  // maintaining a second, hand-positioned value bubble.
  function setLinkedSliderValue(id, value, step) {
    var el = $(id); if (!el) return;
    el.value = String(value);
    var slider = window.jQuery(el).data('ionRangeSlider');
    // update() rebuilds the slider, ending a drag in progress on it, and costs
    // a layout: not for the value and step it shows already.
    if (!slider || (slider.result.from === Number(value) &&
        (step == null || slider.options.step === step))) return;
    var options = { from: Number(value) };
    if (step != null) options.step = step;
    el._cvSyncing = true;
    try { slider.update(options); }
    finally { el._cvSyncing = false; }
  }
  function syncPointControls() {
    setLinkedSliderValue('cv-ps', ps, 1);
    setLinkedSliderValue('cv-opacity', pointOpacity, 0.1);
    setLinkedSliderValue('cv-pct', pctShow, 10);
  }
  function setLinkedSliderDisabled(id, disabled) {
    var el = $(id); if (!el) return;
    el.disabled = disabled;
    var slider = window.jQuery(el).data('ionRangeSlider');
    // Every readout asks; the slider is rebuilt only when the state changes.
    if (!slider || !!slider.options.disable === !!disabled) return;
    el._cvSyncing = true;
    try { slider.update({ disable: disabled }); }
    finally { el._cvSyncing = false; }
  }

  function syncImgRangeValue(range, raw) {
    if (!range || raw === '') return false;
    var min = parseFloat(range.min), max = parseFloat(range.max);
    var value = Number(raw);
    if (!isFinite(value)) return false;
    if (isFinite(min)) value = Math.max(min, value);
    if (isFinite(max)) value = Math.min(max, value);
    range.value = String(value);
    value = Number(range.value);
    var number = $(range.id + '-number');
    if (number) {
      number.min = range.min; number.max = range.max; number.step = range.step;
      number.value = String(value);
    }
    var frac = (max > min) ? (value - min) / (max - min) : 0;
    range.style.setProperty('--cv-range-fill', (frac * 100) + '%');
    return true;
  }

  function syncAllImgRangeValues() {
    Array.prototype.forEach.call(
      document.querySelectorAll('.cv-img-range input[type=range]'),
      function (range) { syncImgRangeValue(range, range.value); }
    );
  }

  // ---- geometry helpers ----------------------------------------------------
  // inPoly lives in the shared CBGeom module (www/cv-geom.js). `nearest` stays
  // here: its visibility predicate (p.ok + shown) and fixed hit radius are this
  // engine's, not shared.
  function nearest(p, mx, my) {
    var sp = spaceById[p.spaceId], unit = sp && sp._unit;
    // A flat view can hit-test the same normalized geometry used by the GPU.
    // Keep the full scan for 3-D and incomplete geometry. Visibility is checked
    // at query time, so filters, hidden groups and selections stay current.
    if (D.n >= GPU_MIN_CELLS && unit && !unit.nz && !unit._pending &&
        unit.nx && unit.ny && unit.ok && p._SX > 0 && p._SY > 0) {
      return CBGeom.nearestInGrid(CBGeom.pointGrid(unit, D.n), p.view,
        panelRect(p), mx, my, function (i) { return shown(i, p); });
    }
    ensureScreenProjection(p);
    var best = -1, bd = 200, n = D.n, i;
    for (i = 0; i < n; i++) {
      if (!p.ok[i] || !shown(i, p)) continue;
      var dx = p.sx[i] - mx, dy = p.sy[i] - my, d = dx * dx + dy * dy;
      if (d < bd) { bd = d; best = i; }
    }
    return best;
  }

  // ---- selection ----------------------------------------------------------
  function selectionSourceLabel(source) {
    if (!source) return '';
    if (typeof source === 'string') return source;
    var sp = source.spaceId && spaceById[source.spaceId];
    // A Spatial grid panel is named by its section.
    if (sp && sp._gridSection != null) return sp._gridSection;
    return (sp && sp.label) || source.spaceId || '';
  }
  // `options.keepPending`: a change the data or the controls make (a filter, a
  // subsample) is not the user's selection, so a restored view keeps waiting.
  function setSelection(s, source, options) {
    // A selection made while a restored view waits for its render wins over
    // the restored one.
    if (!(options && options.keepPending)) dropPendingSingleState(singleActive);
    sel = (s && s.size) ? s : null;
    if (!sel) {
      selectionSource = null;
      selectionSourceSpace = null;
      // No selection, no outline: nothing is left for it to outline.
      clearLassos();
      // No selection, no Focus: every way of losing it is a Clear.
      leaveFocus();
    } else if (source) {
      selectionSource = selectionSourceLabel(source);
      if (typeof source === 'string') selectionSourceSpace = null;
      else selectionSourceSpace = source.spaceId || null;
    }
    rebuildNiche();   // a lasso selection supersedes the niche highlight
    updateSelActions();
    updateZselButtons();
    renderSelbar(); renderReadout(); reportSelection(); drawAll();
  }
  // Subtle reveal/collapse for the selection bar + the Zoom/Clear group, so they
  // fade/slide in and out instead of popping. Elements start with `cv-collapse`
  // (+ display:none). To show: drop display (back into flow), let two frames
  // commit the collapsed state, then remove the class to transition in. To hide:
  // re-add the class to transition out, then set display:none once it settles.
  function revealEl(el, show) {
    if (!el) return;
    if (el.parentElement && el.parentElement.classList.contains('cv-status-slot')) {
      el.style.display = '';
      el.classList.toggle('cv-collapse', !show);
      return;
    }
    if (show) {
      if (el._hideT) { clearTimeout(el._hideT); el._hideT = null; }
      el.style.display = '';
      requestAnimationFrame(function () {
        requestAnimationFrame(function () { el.classList.remove('cv-collapse'); });
      });
    } else {
      if (getComputedStyle(el).display === 'none') return;
      el.classList.add('cv-collapse');
      el._hideT = setTimeout(function () {
        el.style.display = 'none'; el._hideT = null;
      }, 240);
    }
  }
  // The workspace hint ("Drag in any view...") shows on every visit to Linked
  // views until its close button is clicked; that is remembered in this
  // browser. It is not shown while a view is enlarged.
  var GUIDE_CLOSED_KEY = 'cerebro_linked_guide_closed';
  var guideClosed = false;
  try { guideClosed = window.localStorage.getItem(GUIDE_CLOSED_KEY) === '1'; } catch (error) { /* no storage */ }
  document.addEventListener('click', function (event) {
    if (!event.target.closest || !event.target.closest('#cv-workspace-close')) return;
    guideClosed = true;
    try { window.localStorage.setItem(GUIDE_CLOSED_KEY, '1'); } catch (error) { /* no storage */ }
    renderWorkspaceGuide();
  });
  function renderWorkspaceGuide() {
    var guide = $('cv-workspace-guide');
    var text = $('cv-workspace-guide-text');
    var overview = $('cv-workspace-overview');
    if (!guide) return;
    var active = !!((sel && sel.size) || (pick != null && nicheSet));
    if (focusPanel) {
      var focused = null;
      panels.forEach(function (p) { if (p.key === focusPanel) focused = p; });
      var sp = focused && spaceById[focused.spaceId];
      if (text) {
        text.textContent = 'Enlarged view: ' + ((sp && sp.label) || 'linked lens') +
          ' · other views remain visible and linked.';
      }
      if (overview) overview.style.display = '';
    } else {
      if (text) {
        text.textContent = 'Drag in any view to create an active cohort. ' +
          'Use Enlarge to make one view bigger while the others stay linked.';
      }
      if (overview) overview.style.display = 'none';
    }
    // An enlarged view needs no strip: its own Restore button (top right of
    // the view) goes back, and a strip floating over the plots covered the
    // enlarged view's bottom and, on a phone, the other views.
    revealEl(guide, !!D && !active && !focusPanel && !guideClosed);
  }
  // Clearing is a global cohort action, so expose one compact control only
  // while a selection or Trekker neighbourhood exists.
  function updateSelActions() {
    var hasSel = !!(sel && sel.size);
    var hasNiche = !hasSel && pick != null && !!nicheSet;
    revealEl($('cv-selactions'), hasSel || hasNiche);
  }
  // Focus zooms panels to the selection. Each focused panel keeps the view it
  // had before (p.focusFrom), so Focus is on exactly while one does, and leaving
  // it -- Focus again, Clear, or losing the selection -- puts every panel back.
  // Zooming or panning inside Focus stays inside it.
  function syncFocusButtons() {
    var on = panels.some(function (p) { return p.spaceId && p.focusFrom; });
    document.querySelectorAll(
      '[data-cell-view-action="focus"], #cv-zsel'
    ).forEach(function (button) {
      button.classList.toggle('is-on', on);
      button.setAttribute('aria-pressed', on ? 'true' : 'false');
    });
    return on;
  }
  function leaveFocus() {
    panels.forEach(function (p) {
      if (!p.focusFrom) return;
      p.view = p.focusFrom.view; p.focusFrom = null; project(p);
    });
    syncFocusButtons();
  }
  // Zoom one requested panel to the bounding box of its selected cells.
  // `noDraw`: the caller draws once after zooming several panels.
  function zoomToSelection(p, noDraw) {
    if (!canZoomPanel(p)) return false;
    if (!p.focusFrom) p.focusFrom = { view: p.view };
    var u = spaceById[p.spaceId]._unit;
    var nx0 = Infinity, nx1 = -Infinity, ny0 = Infinity, ny1 = -Infinity;
    sel.forEach(function (i) {
      if (!u.ok[i]) return;
      var nx = u.nx[i], ny = u.ny[i];
      if (nx < nx0) nx0 = nx; if (nx > nx1) nx1 = nx;
      if (ny < ny0) ny0 = ny; if (ny > ny1) ny1 = ny;
    });
    p.view = clampView(p, CBGeom.fitView(
      nx0, nx1, ny0, ny1, 1.25, 0.02
    ));
    syncFocusButtons();
    project(p);
    if (!noDraw) drawAll();
    return true;
  }
  // Draws focusPanel: the enlarged pane first, the others as its context, and
  // every Enlarge button and role badge to match.
  function paintEnlarged() {
    panels.forEach(function (p) {
      if (!p.pane) return;
      var primary = !!focusPanel && p.key === focusPanel;
      var context = !!focusPanel && p.key !== focusPanel && !!p.spaceId;
      p.pane.classList.toggle('cv-focus-primary', primary);
      p.pane.classList.toggle('cv-focus-context', context);
      p.pane.style.order = primary ? '0' : (context ? '1' : '');
      var btn = p.pane.querySelector('.cv-focus-btn');
      if (btn) {
        btn.classList.toggle('is-on', primary);
        btn.setAttribute('aria-pressed', primary ? 'true' : 'false');
        var tip = primary ? 'Restore the overview' : 'Enlarge this view';
        btn.setAttribute('data-tip', tip);
        btn.setAttribute('aria-label', tip);
        var label = btn.querySelector('.cv-focus-label');
        if (label) label.textContent = primary ? 'Restore' : 'Enlarge';
        // Restore shrinks the panel back: its icon points inwards.
        var glyph = btn.querySelector('.fa-expand, .fa-compress');
        if (glyph) {
          glyph.classList.toggle('fa-compress', primary);
          glyph.classList.toggle('fa-expand', !primary);
        }
      }
      // The enlarged panel says so by its size, its frame and its Restore
      // button, and a thumbnail by its place in the strip: no role badge.
      var role = p.pane.querySelector('.cv-role-badge');
      if (role) {
        role.classList.remove('is-focus', 'is-context');
        role.style.display = 'none';
        role.textContent = '';
      }
    });
    var host = panels[0] && panels[0].pane && panels[0].pane.parentElement;
    if (host) host.classList.toggle('cv-has-focus', !!focusPanel);
    // The card follows the views' new places once they have moved.
    clearTimeout(compositionAnchorTimer);
    compositionAnchorTimer = setTimeout(function () {
      if (!singleActive) anchorComposition(null);
    }, 450);
  }
  var compositionAnchorTimer = 0;
  // Promote one lens without leaving the linked workspace. The focused pane
  // grows; every other pane remains visible as context and keeps its viewport.
  function setFocusPanel(key) {
    var host = panels[0] && panels[0].pane && panels[0].pane.parentElement;
    // A second click during the motion starts from where the panes are seen
    // (their rectangles are read with the motion's transform), then stops it.
    clearTimeout(focusResizeTimer);
    var before = {};
    panels.forEach(function (p) {
      if (p.pane && p.spaceId) before[p.key] = p.pane.getBoundingClientRect();
    });
    if (host) host.classList.remove('cv-focus-transitioning');
    panels.forEach(function (p) {
      if (!p.pane) return;
      p.pane.style.transition = '';
      p.pane.style.transform = '';
      p.pane.style.transformOrigin = '';
      p.pane.style.opacity = '';
      clearFocusFlip(p);
    });
    focusAnimating = true;
    if (host) host.classList.add('cv-focus-transitioning');
    var previousFocus = focusPanel;
    focusPanel = (focusPanel === key) ? null : key;
    paintEnlarged();
    updateFocusButtons();
    renderWorkspaceGuide();
    resizeAll();

    // FLIP the grid reflow: the CSS grid reaches its final geometry immediately,
    // then every pane animates from its old rectangle into that geometry. This is
    // symmetric for enter/exit and avoids ResizeObserver repeatedly redrawing a
    // canvas while its CSS box is still moving.
    // Every new rectangle is read before any style is written: a written frame
    // changes layout, and reading after it would lay the page out once a pane.
    var after = {};
    panels.forEach(function (p) {
      if (p.pane && p.spaceId && before[p.key]) after[p.key] = p.pane.getBoundingClientRect();
    });
    var hostBox = host && host.getBoundingClientRect();
    // The pane taking the focus, or giving it up, moves above the others: the
    // thumbnails pass behind it rather than across it.
    var lead = focusPanel || previousFocus;
    // Panes the enlarged view hides (thumbnails off the strip) that were in
    // sight fade out where they were instead of vanishing: shown again for the
    // motion, out of the grid's flow, at their old place.
    var ghosts = !hostBox ? [] : panels.filter(function (p) {
      var from = before[p.key], to = after[p.key];
      return from && to && from.width > 0 && from.height > 0 && !(to.width > 0) &&
        p.pane.classList.contains('cv-strip-off') &&
        from.bottom > 0 && from.top < (window.innerHeight || 0);
    }).slice(0, FOCUS_FLIP_GHOSTS);
    ghosts.forEach(function (p) {
      var from = before[p.key];
      p.pane.classList.remove('cv-strip-off');
      p.pane.classList.add('cv-flip-ghost');
      p.pane.style.position = 'absolute';
      p.pane.style.left = (from.left - hostBox.left - host.clientLeft) + 'px';
      p.pane.style.top = (from.top - hostBox.top - host.clientTop) + 'px';
      p.pane.style.translate = p.pane.style.clipPath = '';
    });
    // Read where they now stand (one layout for all of them) before writing on.
    var ghostBox = {};
    ghosts.forEach(function (p) { ghostBox[p.key] = p.pane.getBoundingClientRect(); });
    ghosts.forEach(function (p) {
      var from = before[p.key], box = ghostBox[p.key];
      // Shrinking a little towards its centre as it fades.
      var end = { left: from.left + from.width * 0.04, top: from.top + from.height * 0.04,
        width: from.width * 0.92, height: from.height * 0.92 };
      var keys = focusFlipKeyframes(from, end, 1, box, 0);
      if (!keys) return;
      p.pane.style.transformOrigin = 'top left';
      if (keys.framed) p.pane.classList.add('cv-flip-frame');
      p._focusFlip = p.pane.animate(keys.frames,
        { duration: FOCUS_FLIP_FADE_MS, easing: 'ease-out', fill: 'forwards' });
    });
    panels.forEach(function (p) {
      if (!after[p.key]) return;
      var from = before[p.key], to = after[p.key];
      if (!(to.width > 0 && to.height > 0)) return;
      if (p.key === lead) p.pane.classList.add('cv-flip-lead');
      // A pane that was hidden (a thumbnail off its strip's page) has no place
      // to come from: it fades in where it is.
      if (!(from.width > 0 && from.height > 0)) {
        p._focusFlip = p.pane.animate([{ opacity: 0 }, { opacity: 1 }],
          { duration: FOCUS_FLIP_MS, easing: 'ease' });
        return;
      }
      var keys = focusFlipKeyframes(from, to,
        focusPanel && p.key !== focusPanel ? 0.88 : 0.96);
      if (!keys) return;
      p.pane.style.transformOrigin = 'top left';
      if (keys.framed) p.pane.classList.add('cv-flip-frame');
      // Title and buttons drawn at another size on the way (much larger when
      // the pane shrinks into place) wait until it is nearly there.
      if (keys.scale > 1.25 || keys.scale < 0.8) p.pane.classList.add('cv-flip-head-later');
      p._focusFlip = p.pane.animate(keys.frames,
        { duration: FOCUS_FLIP_MS, easing: 'cubic-bezier(.2, 0, 0, 1)' });
    });
    requestAnimationFrame(function () {
      panels.forEach(function (p) {
        if (p.pane) p.pane.classList.remove('cv-flip-head-later');
      });
    });
    focusResizeTimer = setTimeout(function () {
      _layoutKey = null;
      focusAnimating = false;
      if (host) host.classList.remove('cv-focus-transitioning');
      panels.forEach(function (p) {
        if (!p.pane) return;
        p.pane.style.transformOrigin = '';
        clearFocusFlip(p);
      });
      // The panes reached their size before the motion: resize only a pane
      // whose header wrapped meanwhile, rather than drawing every plot again.
      resizeAll(true);
    }, 400);
  }
  // A pane moving into place (setFocusPanel()), as keyframes: at each step
  // its frame is the straight blend of the rectangle it leaves and the one it
  // takes, and the pane inside the largest copy of itself that fits that
  // frame whole, centred (one scale for both axes, so the plot keeps its
  // proportions). The frame is drawn behind the pane (the ::before of
  // .cv-flip-frame): its sides reach --cv-flip-x/y past the scaled pane, in
  // the pane's own pixels, its corners as round as the pane's 10px. A pane of
  // about the old shape needs no frame: its own outline matches. Blending the
  // pane's scale and the frame's reach separately would bend the frame's path
  // past both rectangles.
  // `box` is where the pane is laid out (by default where it goes), and the
  // opacity runs from `opacity` to `opacityEnd` (by default 1). A pane fading
  // out (FOCUS_FLIP_GHOSTS of them at most) takes FOCUS_FLIP_FADE_MS.
  var FOCUS_FLIP_MS = 340, FOCUS_FLIP_STEPS = 12;
  var FOCUS_FLIP_FADE_MS = 220, FOCUS_FLIP_GHOSTS = 24;
  function focusFlipKeyframes(from, to, opacity, box, opacityEnd) {
    box = box || to;
    var fade = opacityEnd == null ? 1 : opacityEnd;
    var at = function (q) {
      var mix = function (a, b) { return a + (b - a) * q; };
      var left = mix(from.left, to.left), top = mix(from.top, to.top);
      var width = mix(from.width, to.width), height = mix(from.height, to.height);
      var scale = Math.min(width / box.width, height / box.height);
      return {
        scale: scale,
        dx: left + width / 2 - (box.left + box.width * scale / 2),
        dy: top + height / 2 - (box.top + box.height * scale / 2),
        fx: Math.max(0, (width / scale - box.width) / 2),
        fy: Math.max(0, (height / scale - box.height) / 2)
      };
    };
    var start = at(0);
    if (!(start.scale > 0 && isFinite(start.scale))) return null;
    var framed = (start.fx * start.scale > 2 || start.fy * start.scale > 2);
    var frames = [];
    for (var i = 0; i <= FOCUS_FLIP_STEPS; i++) {
      var q = i / FOCUS_FLIP_STEPS, step = at(q);
      var frame = {
        offset: q,
        transform: 'translate(' + step.dx.toFixed(2) + 'px,' + step.dy.toFixed(2) + 'px) scale(' +
          step.scale.toFixed(5) + ')',
        opacity: opacity + (fade - opacity) * q
      };
      if (framed) {
        frame['--cv-flip-x'] = (-step.fx).toFixed(2) + 'px';
        frame['--cv-flip-y'] = (-step.fy).toFixed(2) + 'px';
        frame['--cv-flip-r'] = (10 / step.scale).toFixed(2) + 'px';
      }
      frames.push(frame);
    }
    return { frames: frames, framed: framed, scale: start.scale };
  }
  function clearFocusFlip(p) {
    if (p._focusFlip) p._focusFlip.cancel();
    p._focusFlip = null;
    p.pane.classList.remove('cv-flip-frame', 'cv-flip-head-later', 'cv-flip-lead');
    // A faded pane goes back off the strip (placeFocusStrip() keeps it so).
    if (p.pane.classList.contains('cv-flip-ghost')) {
      p.pane.classList.remove('cv-flip-ghost');
      p.pane.classList.add('cv-strip-off');
      p.pane.style.position = p.pane.style.left = p.pane.style.top = '';
    }
  }
  // The per-panel "zoom to selection" is only an action while there IS one, and
  // only on a panel that lays cells out in a plane -- a rotated cloud has no
  // rectangle to zoom to that survives the next turn.
  // Focus is meaningful whenever another linked lens exists: it changes visual
  // hierarchy even when all panels already fit on one row.
  function updateFocusButtons() {
    var vis = panels.filter(function (p) { return p.spaceId; });
    panels.forEach(function (p) {
      if (!p.pane) return;
      var btn = p.pane.querySelector('.cv-focus-btn');
      if (!btn) return;
      var useful = vis.length > 1 || focusPanel === p.key;
      btn.style.display = (p.spaceId && useful) ? '' : 'none';
    });
  }
  function updateZselButtons() {
    panels.forEach(function (p) {
      if (!p.pane) return;
      var btn = p.pane.querySelector('.cv-zsel-btn');
      if (btn) btn.style.display = canZoomPanel(p) ? '' : 'none';
      var clear = p.pane.querySelector('.cv-clear-btn');
      if (clear) clear.style.display = sel && sel.size ? '' : 'none';
    });
  }
  function updateResetButtons() {
    panels.forEach(function (p) {
      if (!p.pane) return;
      var button = p.pane.querySelector('.cv-tbtn[data-act="reset"]');
      if (button) button.disabled = !(p.view || p.rot);
    });
  }
  // Only where the button would do something: a selection, a flat panel (a
  // rotated cloud has no rectangle to zoom to that survives the next turn), and
  // at least one selected cell that HAS a position in this space. On a
  // multi-section spatial data set the selection can be entirely in another
  // section, and the button then looked available and did nothing.
  function canZoomPanel(p) {
    if (!p || !sel || !sel.size || !p.spaceId || panelIs3D(p)) return false;
    var sp = spaceById[p.spaceId], u = sp && sp._unit;
    if (!u || !u.ok) return false;
    var any = false;
    sel.forEach(function (i) { if (u.ok[i]) any = true; });
    return any;
  }
  function toggleSelectionFocus(id) {
    if (id && singleActive !== id) return;
    if (syncFocusButtons()) { leaveFocus(); drawAll(); return; }
    var zoomed = false;
    panels.forEach(function (panel) {
      if (canZoomPanel(panel) && zoomToSelection(panel, true)) zoomed = true;
    });
    if (zoomed) drawAll();
  }
  // Sync the active drag-mode highlight (box vs lasso) across every toolbar.
  function syncModeButtons() {
    // Where a finger scrolls until a tool is chosen, no tool is the active one;
    // the Tools button shows when one is armed.
    ['box', 'lasso', 'pan', 'orbit'].forEach(function (m) {
      var btns = document.querySelectorAll('.cv-tbtn[data-act="' + m + '"]');
      Array.prototype.forEach.call(btns, function (b) {
        b.classList.toggle('is-on', (touchDrag || !isCoarse()) && selectMode === m);
      });
    });
    Array.prototype.forEach.call(
      document.querySelectorAll('.cv-tbtn[data-act="bar"]'),
      function (b) { b.classList.toggle('is-on', touchDrag && isCompact()); });
    syncCursors();
  }
  // Step-zoom a panel about its current view centre. factor<1 zooms in, >1 out;
  // zooming back past the full extent clears the zoom.
  // ---- keeping a view on the data -----------------------------------------
  // Panning and zooming are otherwise unbounded, and a view dragged off the data
  // is a dead end: the canvas goes blank, the minimap's frame slides out of
  // frame, and nothing on screen distinguishes "you went too far" from "this
  // broke". The rule is that a view must always show SOMETHING.
  //
  // Two steps, because the first alone is not enough. Holding the centre inside
  // the data's bounding box still allows a blank view — a UMAP occupies its box
  // very unevenly, and panning to one edge of the demo left the canvas entirely
  // empty even with the box respected. So a view that ends up seeing no points
  // is walked back toward the data's centre of mass and stopped at the first
  // position that sees any.
  //
  // Dragging further past that point keeps resolving to the same place, so it
  // reads as hitting a wall rather than being yanked around — while a view that
  // legitimately crosses a gap between clusters is untouched, because it still
  // has the clusters on either side in frame.
  //
  // Every path that moves a view goes through here rather than clamping for
  // itself: pan, wheel/button zoom and zoom-to-selection can all push a view
  // out, and a rule enforced in one of three places is a rule with holes.
  function clampView(p, v) {
    if (!v) return v;
    var sp = spaceById[p.spaceId], u = sp && sp._unit;
    if (!u || !u.bx || !u.sat) return v;
    var b = u.bx;
    var cx = Math.min(Math.max(v.cx, b.x0), b.x1);
    var cy = Math.min(Math.max(v.cy, b.y0), b.y1);
    // The occupancy lattice is built from the UNROTATED cloud, so it says
    // nothing useful once a 3-D space has been turned; the bounding-box clamp
    // above still applies, and the sphere fit keeps the cloud inside it.
    if (u.nz && p.rot) return { cx: cx, cy: cy, span: v.span };
    if (!viewHasData(u, cx, cy, v.span)) {
      var STEPS = 24, found = false;
      for (var s = 1; s <= STEPS && !found; s++) {
        var t = s / STEPS;
        var qx = cx + (u.cmx - cx) * t, qy = cy + (u.cmy - cy) * t;
        if (viewHasData(u, qx, qy, v.span)) { cx = qx; cy = qy; found = true; }
      }
      // Nothing along that line saw anything (a ring-shaped space whose centre
      // of mass falls in the hole) — sit on the centre of mass and accept it.
      if (!found) { cx = u.cmx; cy = u.cmy; }
    }
    return { cx: cx, cy: cy, span: v.span };
  }

  // Call after REPLACING a space's coordinates (a different projection, spatial
  // section, or clonal layout). Everything a panel remembers about where it was
  // looking refers to coordinates that no longer exist:
  //   * p.view is a fraction of the space's own box — the box is still there,
  //     but different points are in it now, so the same fraction lands
  //     somewhere arbitrary. Zoomed in, that is usually blank canvas.
  //   * p.lasso is in screen pixels, so it would outline whatever happens to
  //     sit beneath it now.
  // Note that clampView() cannot save this: it runs on pan and zoom, and this
  // is neither — which is how a view can still end up on empty space despite it.
  // Everything a panel remembers about how it is currently looking at its space.
  // Kept in one place because it is dropped from two directions -- the space's
  // coordinates changing under the panel, and the panel being handed a different
  // space on a data-set switch -- and a field cleared in only one of them
  // survives into a data set it was never computed for.
  function clearPanelView(p) {
    p.view = null; p.lasso = null; p.lassoData = null; p.focusFrom = null;
    p.rot = null; p.depth = null; p.miniBg = null;
  }
  function resetSpaceViews(spaceId) {
    panels.forEach(function (p) {
      if (p.spaceId !== spaceId) return;
      clearPanelView(p);
    });
    syncFocusButtons();
  }

  // Zoom about a screen point, keeping whatever is under it fixed — the gesture
  // every map and every plotly plot uses. `factor` < 1 zooms in. Passing the
  // panel centre gives the plain in/out of the toolbar buttons.
  function zoomAt(p, mx, my, factor) {
    if (!p._SX || !p._SY) return;
    var zx = (mx - p._sox) / p._SX;
    var zy = (p._soy + p._SY - my) / p._SY;
    var next = CBGeom.zoomView(p.view, factor, [zx, zy], 0.04);
    if (!next) {
      if (p.view) { p.view = null; project(p); }
    } else {
      // Clamped, so zooming toward a point near the edge slides the anchor a
      // little rather than carrying the view off the data.
      p.view = clampView(p, next);
      project(p);
    }
    drawPanel(p);
    syncGridView(p);
  }
  function zoomStep(p, factor) {
    if (!p._SX || !p._SY) return;
    zoomAt(p, p._sox + p._SX / 2, p._soy + p._SY / 2, factor);
  }
  function downloadCanvasPNG(canvas, filename) {
    var link = null;
    try {
      link = document.createElement('a');
      link.href = canvas.toDataURL('image/png');
      link.download = filename;
      document.body.appendChild(link);
      link.click();
      return true;
    } catch (e) {
      return false;
    } finally {
      if (link && link.parentNode) link.parentNode.removeChild(link);
    }
  }

  function downloadPanelPNG(p, filenamePrefix) {
    var nm = (spaceById[p.spaceId] && spaceById[p.spaceId].label) ||
      p.spaceId || 'panel';
    return downloadPanelsPNG(
      [p],
      (filenamePrefix || 'linked-views') + '-' + nm.replace(/[^\w.-]+/g, '_') + '.png'
    );
  }

  function pngFilename(prefix) {
    return prefix + '-' + new Date().toISOString()
      .replace(/[-:]/g, '').replace('T', '-').slice(0, 15) + '.png';
  }

  function visibleRect(element) {
    if (!element) return null;
    var style = window.getComputedStyle(element);
    var rect = element.getBoundingClientRect();
    return style.display !== 'none' && style.visibility !== 'hidden' &&
      rect.width > 0 && rect.height > 0 ? rect : null;
  }

  function drawExportKey(context, element, originX, originY) {
    var rootRect = element.getBoundingClientRect();
    element.querySelectorAll('.cv-lg, .cv-rgb-note').forEach(function (item) {
      var rect = item.getBoundingClientRect();
      var dot = item.querySelector('.cv-dot, .cv-evidence-dot');
      var itemStyle = window.getComputedStyle(item);
      var x = originX + rect.left - rootRect.left;
      var y = originY + rect.top - rootRect.top + rect.height / 2;
      context.save();
      var opacity = Number(itemStyle.opacity);
      context.globalAlpha = isFinite(opacity) ? opacity : 1;
      if (dot) {
        var dotStyle = window.getComputedStyle(dot);
        context.beginPath();
        context.fillStyle = dotStyle.backgroundColor;
        context.arc(x + 5, y, 5, 0, Math.PI * 2);
        context.fill();
        if (parseFloat(dotStyle.borderWidth)) {
          context.strokeStyle = dotStyle.borderColor;
          context.stroke();
        }
        x += 16;
      }
      context.fillStyle = itemStyle.color;
      context.font = itemStyle.fontWeight + ' ' + itemStyle.fontSize + ' ' +
        itemStyle.fontFamily;
      context.textBaseline = 'middle';
      context.fillText(item.textContent.trim(), x, y);
      context.restore();
    });
  }

  function fillExportGradient(context, x, y, width, height, palette) {
    var gradient = context.createLinearGradient(x, 0, x + width, 0);
    for (var index = 0; index <= 4; index++) {
      gradient.addColorStop(
        index / 4,
        palette ? palette[Math.min(index * 64, 255)] : viridisCss(index / 4)
      );
    }
    context.fillStyle = gradient;
    context.fillRect(x, y, width, height);
  }

  function drawExportColorbar(context, element, originX, originY) {
    var rootRect = element.getBoundingClientRect();
    var gradientElement = $('cv-grad');
    var gradientRect = visibleRect(gradientElement);
    if (gradientRect) {
      var field = fieldOf();
      fillExportGradient(
        context,
        originX + gradientRect.left - rootRect.left,
        originY + gradientRect.top - rootRect.top,
        gradientRect.width,
        gradientRect.height,
        field && field.palette
      );
    }
    ['cv-cb0', 'cv-cb1', 'cv-cbar-note'].forEach(function (id) {
      var label = $(id);
      var rect = visibleRect(label);
      if (!rect || !label.textContent.trim()) return;
      var style = window.getComputedStyle(label);
      context.fillStyle = style.color;
      context.font = style.fontWeight + ' ' + style.fontSize + ' ' + style.fontFamily;
      context.textBaseline = 'middle';
      context.fillText(
        label.textContent.trim(),
        originX + rect.left - rootRect.left,
        originY + rect.top - rootRect.top + rect.height / 2
      );
    });
  }

  function downloadPanelsPNG(candidates, filename) {
    var visible = candidates.filter(function (panel) {
      if (!panel.spaceId || !panel.pane || !panel.canvas) return false;
      return !!visibleRect(panel.pane);
    });
    if (!visible.length) return false;

    var bounds = visible.reduce(function (result, panel) {
      var rect = panel.pane.getBoundingClientRect();
      result.left = Math.min(result.left, rect.left);
      result.top = Math.min(result.top, rect.top);
      result.right = Math.max(result.right, rect.right);
      result.bottom = Math.max(result.bottom, rect.bottom);
      return result;
    }, { left: Infinity, top: Infinity, right: -Infinity, bottom: -Infinity });
    var padding = 8;
    var panelWidth = bounds.right - bounds.left;
    var panelHeight = bounds.bottom - bounds.top;
    var legend = $('cv-legend');
    var colorbar = $('cv-cbar');
    var legendRect = visibleRect(legend);
    var colorbarRect = visibleRect(colorbar);
    var keyHeight = (legendRect ? legendRect.height + padding : 0) +
      (colorbarRect ? colorbarRect.height + padding : 0);
    var keyWidth = Math.max(
      legendRect ? legendRect.width : 0,
      colorbarRect ? colorbarRect.width : 0
    );
    var width = Math.ceil(Math.max(panelWidth, keyWidth) + padding * 2);
    var height = Math.ceil(panelHeight + keyHeight + padding * 2);
    if (width < 1 || height < 1) return false;

    // Keep exports within conservative cross-browser canvas limits. Large
    // workspaces are proportionally downscaled rather than partially cropped.
    var scale = Math.min(window.devicePixelRatio || 1, 2);
    var maxEdge = 8192;
    var maxPixels = 32 * 1024 * 1024;
    scale = Math.min(
      scale,
      maxEdge / width,
      maxEdge / height,
      Math.sqrt(maxPixels / (width * height))
    );
    if (!isFinite(scale) || scale <= 0) return false;

    var output = document.createElement('canvas');
    output.width = Math.max(1, Math.floor(width * scale));
    output.height = Math.max(1, Math.floor(height * scale));
    var context = output.getContext('2d');
    if (!context) return false;
    context.setTransform(scale, 0, 0, scale, 0, 0);
    context.fillStyle = '#ffffff';
    context.fillRect(0, 0, width, height);

    visible.forEach(function (panel) {
      var paneRect = panel.pane.getBoundingClientRect();
      var canvasRect = panel.canvas.getBoundingClientRect();
      var x = paneRect.left - bounds.left + padding;
      var y = paneRect.top - bounds.top + padding;
      context.fillStyle = '#ffffff';
      context.fillRect(x, y, paneRect.width, paneRect.height);
      context.strokeStyle = '#d7dce3';
      context.lineWidth = 1;
      context.strokeRect(x + 0.5, y + 0.5, paneRect.width - 1, paneRect.height - 1);

      var title = panel.pane.querySelector('.cv-ptitle');
      context.fillStyle = '#202733';
      context.font = '600 13px sans-serif';
      context.textBaseline = 'middle';
      context.fillText(
        title && title.textContent ? title.textContent.trim() : 'Linked view',
        x + 12,
        y + 20
      );
      var panelScale = visibleRect(panel.pane.querySelector('.cv-panel-scale'));
      if (panelScale) {
        var panelField = fieldForMode(panelColorMode(panel));
        fillExportGradient(
          context,
          panelScale.left - bounds.left + padding,
          panelScale.top - bounds.top + padding,
          panelScale.width,
          panelScale.height,
          panelField && panelField.palette
        );
      }

      var canvasX = canvasRect.left - bounds.left + padding;
      var canvasY = canvasRect.top - bounds.top + padding;
      context.fillStyle = '#ffffff';
      context.fillRect(canvasX, canvasY, canvasRect.width, canvasRect.height);
      exportPanelLayers(
        context, panel, canvasX, canvasY, canvasRect.width, canvasRect.height
      );

      if (panel.mini) {
        var miniStyle = window.getComputedStyle(panel.mini);
        var miniRect = panel.mini.getBoundingClientRect();
        if (miniStyle.display !== 'none' && miniStyle.visibility !== 'hidden' &&
            Number(miniStyle.opacity) > 0 && miniRect.width > 0 && miniRect.height > 0) {
          context.drawImage(
            panel.mini,
            miniRect.left - bounds.left + padding,
            miniRect.top - bounds.top + padding,
            miniRect.width,
            miniRect.height
          );
        }
      }
    });

    var keyY = panelHeight + padding * 2;
    if (legendRect) {
      drawExportKey(context, legend, padding, keyY);
      keyY += legendRect.height + padding;
    }
    if (colorbarRect) {
      drawExportColorbar(context, colorbar, padding, keyY);
    }

    return downloadCanvasPNG(output, filename);
  }

  function downloadVisiblePanelsPNG(filename) {
    return downloadPanelsPNG(panels, filename);
  }

  function downloadWorkspacePNG() {
    return !singleActive && downloadVisiblePanelsPNG(
      pngFilename('linked-views')
    );
  }
  // The canonical rows of the selected points as a base64 bit set (bit r of
  // byte r >> 3 is row r): 1.3 M rows take 220 KB whatever the selection.
  // `rows` is 'all' when point i is row i. Null if a point has no row.
  function selectionRowBits(selection, rows) {
    var max = -1, all = rows === 'all';
    var ok = true;
    selection.forEach(function (index) {
      var row = all ? index : rows[index];
      if (!(row >= 0)) ok = false;
      else if (row > max) max = row;
    });
    if (!ok || max < 0) return null;
    var bits = new Uint8Array((max >> 3) + 1);
    selection.forEach(function (index) {
      var row = all ? index : rows[index];
      bits[row >> 3] |= 1 << (row & 7);
    });
    var text = '';
    for (var i = 0; i < bits.length; i += 0x8000) {
      text += String.fromCharCode.apply(null, bits.subarray(i, i + 0x8000));
    }
    return btoa(text);
  }

  // ---- single-view selection summary, drawn here --------------------------
  // The count, profile, composition card and selected-cells plot of a
  // selection reported by row are computed from the Viewer Pack's canonical
  // metadata columns, not on the server (viewerSelectionSpec() in
  // shiny_server.R). The browser writes them into elements next to the Shiny
  // outputs, which the server leaves empty while `client_summary` is set.
  // The ids of a cerebroSelectedCellsTableUI() box.
  function selectionTable(prefix, extra) {
    return Object.assign({
      ui: prefix + '_selected_cells_table_UI',
      output: prefix + '_details_selected_cells_table',
      formatting: prefix + '_details_selected_cells_table_number_formatting',
      highlighting: prefix + '_details_selected_cells_table_color_highlighting',
      file: prefix + '_details_of_selected_cells'
    }, extra);
  }
  var CLIENT_SUMMARY_VIEWS = {
    overview_projection: { prefix: 'overview', plot: true, table: selectionTable('overview') },
    expression_projection: { prefix: 'expression', plot: false, table: {
      ui: 'expression_details_selected_cells_UI', output: 'expression_details_selected_cells',
      formatting: 'expression_details_selected_cells_number_formatting',
      highlighting: 'expression_details_selected_cells_color_highlighting',
      file: 'expression_details_of_selected_cells', expression: true },
      expressionPlot: { ui: 'expression_in_selected_cells_UI', output: 'expression_in_selected_cells' } },
    spatial_projection: { prefix: 'spatial', plot: true, table: selectionTable('spatial') },
    trajectory_projection: { prefix: 'trajectory', plot: false,
      table: selectionTable('trajectory', { trajectory: true }) },
    // Summarised by the main group, cell type or first group (not the colour).
    ir_clonalUMAP_projection: { prefix: 'ir_clonalUMAP', plot: false, table: null,
      source: 'Clonal projection', ignoreColor: true }
  };
  var SELECTION_COLORS = ['#e74c3c', '#7f8c8d'];
  var selectionSpec = null, selectionSpecRequested = null;
  var clientColumnWaiters = {}, clientSummarySerial = 0, clientPlotSerial = 0;
  var metadataValuesResourceCache = new Map();

  function whenIdle(task) {
    if (window.requestIdleCallback) window.requestIdleCallback(task, { timeout: 2000 });
    else setTimeout(task, 200);
  }
  function requestSelectionSpec(context) {
    if (typeof Shiny === 'undefined' || !Shiny.setInputValue || !context) return;
    if (selectionSpec && sameDatasetContext(selectionSpec.dataset_context, context)) return;
    if (selectionSpecRequested && sameDatasetContext(selectionSpecRequested, context)) return;
    selectionSpecRequested = context;
    Shiny.setInputValue('cell_view_selection_spec_request',
      { dataset_context: context, nonce: Date.now() }, { priority: 'event' });
  }
  function receiveSelectionSpec(message) {
    if (!message || !datasetMessageFresh(message)) return;
    selectionSpec = message;
    // Fetch the columns while the user draws: the first selection then needs
    // no request (they are canonical files, cached by the browser).
    var view = singleActive ? singleView(singleActive) : null;
    var context = view ? view.dataset_context : D && D.dataset_context;
    var identity = view ? view.datasetIdentity : D && linkedBundleResourceIdentity(D);
    if (message.unavailable || !context || !sameDatasetContext(context, message.dataset_context)) return;
    var waits = 0;
    var prefetch = function () {
      if (selectionSpec !== message) return;
      // Linked views asks the same server for its second message (its
      // sections and other projections) at the same time: reading these
      // columns first held it back (three numeric columns of the Allen atlas,
      // 47 MB). They wait for it, up to 30 s.
      if (!singleActive && D && D.progressive && waits++ < 60) {
        setTimeout(function () { whenIdle(prefetch); }, 500);
        return;
      }
      (message.metadata_columns || []).forEach(function (name) {
        clientColumn(message, name, identity).catch(function () {});
      });
    };
    whenIdle(prefetch);
    // A trajectory table also reads the trajectory's own columns.
    if (singleActive === 'trajectory_projection') {
      whenIdle(function () {
        if (selectionSpec === message) requestTrajectoryTable(context).catch(function () {});
      });
    }
  }
  function clientSummarySpec(id, view) {
    var spec = selectionSpec;
    return CLIENT_SUMMARY_VIEWS[id] && view && !view._clientSummaryOff && spec &&
      !spec.unavailable && sameDatasetContext(spec.dataset_context, view.dataset_context)
      ? spec : null;
  }
  function fetchMetadataValuesResource(resource, identity) {
    var n = Number(resource && resource.cells);
    if (!resource || resource.protocol !== 'canonical-metadata-values-v1' ||
        resource.dtype !== 'float32' || !(n > 0) ||
        !canonicalResourceIdentityMatches(resource, identity)) {
      return Promise.reject(new Error('Metadata values resource mismatch'));
    }
    return fetchCachedResource(
      resource, metadataValuesResourceCache, 'Metadata values', '',
      function (buffer) {
        if (buffer.byteLength !== n * 4) {
          throw new Error('Metadata values byte count mismatch');
        }
        return { values: new Float32Array(buffer), bytes: buffer.byteLength };
      }
    );
  }
  // One metadata column in canonical order: categorical codes (index into
  // `levels`, -1 for missing) or numeric values. Kept on the spec, so a new
  // data set starts empty.
  function clientColumn(spec, name, identity) {
    var cache = spec._columns || (spec._columns = {});
    if (cache[name]) return cache[name];
    var described = spec.columns && spec.columns[name];
    var pending = (described ? Promise.resolve(described) : requestClientColumn(spec, name))
      .then(function (column) {
        if (!column || column.unavailable || !column.resource) {
          throw new Error('Metadata column unavailable');
        }
        if (column.kind === 'numeric') {
          return fetchMetadataValuesResource(column.resource, identity).then(function (result) {
            return { kind: 'numeric', name: name, values: result.values };
          });
        }
        return fetchValidatedMetadataCodesResource(
          column.resource, Number(column.resource.cells), identity
        ).then(function (result) {
          return { kind: 'categorical', name: name, levels: column.levels || [],
            colors: column.colors || [], palette: !!column.palette, values: result.values };
        });
      });
    cache[name] = pending;
    pending.catch(function () { if (cache[name] === pending) delete cache[name]; });
    return pending;
  }
  // Columns asked for in the same turn go in one request (an input sent twice
  // in one batch would keep only the last value).
  var clientColumnBatch = null;
  function requestClientColumn(spec, name) {
    return new Promise(function (resolve) {
      (clientColumnWaiters[name] = clientColumnWaiters[name] || []).push({ spec: spec, resolve: resolve });
      if (!clientColumnBatch) {
        clientColumnBatch = { spec: spec, names: [] };
        setTimeout(function () {
          var batch = clientColumnBatch;
          clientColumnBatch = null;
          Shiny.setInputValue('cell_view_column_request',
            { names: batch.names, dataset_context: batch.spec.dataset_context, nonce: Date.now() },
            { priority: 'event' });
        }, 0);
      }
      if (clientColumnBatch.names.indexOf(name) < 0) clientColumnBatch.names.push(name);
    });
  }
  function receiveClientColumn(message) {
    var columns = message && message.columns;
    if (!columns) return;
    Object.keys(columns).forEach(function (name) {
      var waiters = clientColumnWaiters[name] || [];
      delete clientColumnWaiters[name];
      waiters.forEach(function (waiter) {
        waiter.resolve(sameDatasetContext(waiter.spec.dataset_context, message.dataset_context)
          ? columns[name] : null);
      });
    });
  }
  // Canonical rows of the selected points, without the cells of legend groups
  // that are hidden (as viewerVisibleSelection() on the server).
  // `points` (optional) receives the point index of each row.
  function clientSelectedRows(points) {
    var rows = D.rows, all = rows === 'all';
    var group = hidden.size ? catOf(singleSpaceModes[singleLeadId()]) : null;
    var out = new Int32Array(sel.size), k = 0;
    sel.forEach(function (i) {
      if (group && hidden.has(+group.values[i])) return;
      if (points) points[k] = i;
      out[k++] = all ? i : rows[i];
    });
    return out.subarray(0, k);
  }
  function clientSummaryTargets(id) {
    var config = CLIENT_SUMMARY_VIEWS[id] || {};
    return {
      count: $(config.prefix + '_number_of_selected_cells'),
      composition: $(id + '_composition'),
      plot: config.plot ? $(config.prefix + '_details_selected_cells_plot') : null,
      variable: config.plot ? $(config.prefix + '_selected_cells_plot_select_variable') : null
    };
  }
  // The element the browser writes in place of a Shiny output, next to it
  // (without an id, so no output binding takes it): shown, the output hidden.
  function showClientTwin(el, tag, className) {
    if (!el || !el.parentNode) return null;
    var twin = el.nextElementSibling;
    if (!twin || twin.getAttribute('data-client-twin') !== el.id) {
      twin = document.createElement(tag);
      twin.setAttribute('data-client-twin', el.id);
      twin.className = className;
      el.parentNode.insertBefore(twin, el.nextSibling);
    }
    el.style.display = 'none';
    twin.style.display = '';
    return twin;
  }
  // The Shiny output shown again in place of its twin.
  function hideClientTwin(el) {
    if (!el) return;
    el.style.display = '';
    var twin = el.nextElementSibling;
    if (twin && twin.getAttribute('data-client-twin') === el.id) twin.style.display = 'none';
  }
  function hideClientSummary(id) {
    var targets = clientSummaryTargets(id), config = CLIENT_SUMMARY_VIEWS[id] || {};
    [targets.count, targets.composition, targets.plot,
      config.table && $(config.table.output),
      config.expressionPlot && $(config.expressionPlot.output)].forEach(hideClientTwin);
  }
  // A summary that cannot be drawn here goes back to the server.
  function clientSummaryFailed(id) {
    var view = singleView(id);
    if (view) view._clientSummaryOff = true;
    hideClientSummary(id);
    if (singleActive === id) reportSelection('interaction');
  }
  function countCodes(column, rows) {
    var counts = new Float64Array(column.levels.length), values = column.values;
    for (var k = 0; k < rows.length; k++) {
      var code = values[rows[k]];
      if (code >= 0) counts[code]++;
    }
    return counts;
  }
  function renderClientCount(el, spec, rows, profile, source) {
    if (!el) return;
    var html = '<span>Selected <b>' + fmt(rows.length) + '</b> / ' + fmt(spec.total) +
      ' ' + esc(spec.unit || 'cells') + '</span>';
    if (profile) {
      var counts = countCodes(profile, rows), top = -1, sum = 0;
      for (var c = 0; c < counts.length; c++) {
        sum += counts[c];
        if (counts[c] > 0 && (top < 0 || counts[c] > counts[top])) top = c;
      }
      if (top >= 0) {
        html += '<span class="cerebro-selection-status-profile">' +
          esc(profile.levels[top]) + ' · ' +
          Math.round(100 * counts[top] / sum) + '%</span>';
      }
    }
    if (source) {
      html += '<span class="cerebro-selection-status-origin">Selected in ' +
        esc(source) + '</span>';
    }
    el.innerHTML = html;
  }
  function renderClientComposition(el, spec, rows, column) {
    if (!el) return;
    if (!column || !rows.length) { el.innerHTML = ''; return; }
    var counts = countCodes(column, rows), order = [], total = 0;
    for (var c = 0; c < counts.length; c++) {
      if (counts[c] > 0 && String(column.levels[c]) !== '') { order.push(c); total += counts[c]; }
    }
    if (!total) { el.innerHTML = ''; return; }
    order.sort(function (a, b) { return counts[b] - counts[a] || a - b; });
    var shown = order.slice(0, 5).map(function (c) {
      return { label: column.levels[c], count: counts[c], color: column.colors[c] };
    });
    if (order.length > 5) {
      var other = 0;
      order.slice(5).forEach(function (c) { other += counts[c]; });
      shown.push({ label: 'Other', count: other, color: '#aeb5bb' });
    }
    var rowsHtml = shown.map(function (item) {
      var percent = 100 * item.count / total;
      var color = cssColor(item.color) || '#aeb5bb';
      return '<div class="cerebro-selection-composition-row">' +
        '<span class="cerebro-selection-composition-label"><i style="background:' + color +
        '"></i><span>' + esc(item.label) + '</span></span>' +
        '<span class="cerebro-selection-composition-track"><i style="width:' +
        percent.toFixed(1) + '%;background:' + color + '"></i></span>' +
        '<span class="cerebro-selection-composition-value">' +
        '<span class="cerebro-selection-composition-count">' + fmt(item.count) +
        '</span><b>' + Math.round(percent) + '%</b></span></div>';
    }).join('');
    // The whole selection in one bar, a segment per group: the summary that
    // stays when the card is collapsed.
    var stackHtml = shown.map(function (item) {
      var percent = 100 * item.count / total;
      return '<i style="flex-grow:' + item.count + ';background:' +
        (cssColor(item.color) || '#aeb5bb') + '" title="' + esc(item.label) + ' ' +
        Math.round(percent) + '%"></i>';
    }).join('');
    el.innerHTML = '<div class="cerebro-selection-composition-card" role="status" aria-live="polite">' +
      '<div class="cerebro-selection-composition-head">' +
      '<button type="button" class="cerebro-selection-composition-drag" ' +
      'aria-label="Move composition card; use arrow keys" title="Drag to move">' +
      '<span aria-hidden="true">&#10247;</span></button>' +
      '<strong>Composition</strong><span>' + fmt(rows.length) + ' / ' + fmt(spec.total) +
      '</span><button type="button" class="cerebro-selection-composition-toggle" ' +
      'aria-label="Collapse or expand the composition card" title="Collapse / expand">' +
      '</button></div><div class="cerebro-selection-composition-sub">Selected ' +
      esc(spec.unit || 'cells') + ' · by ' + esc(column.name) +
      '</div><div class="cerebro-selection-composition-stack" aria-hidden="true">' + stackHtml +
      '</div><div class="cerebro-selection-composition-rows">' + rowsHtml + '</div></div>';
  }
  // ---- where the Composition card sits ------------------------------------
  // With several panels the card sits at the bottom left of the panel the
  // cells were selected in, not of the whole workspace. It moves with a new
  // selection in another panel; a card dragged keeps its place until then.
  function compositionSourcePane() {
    if (!selectionSourceSpace) return null;
    var shown = panels.filter(function (p) {
      return p.spaceId && p.pane && !p.pane.classList.contains('cv-hidden') &&
        p.pane.getClientRects().length;
    });
    if (shown.length < 2) return null;
    var hit = shown.filter(function (p) { return p.spaceId === selectionSourceSpace; })[0];
    // A view made small by Enlarge has no room for the card: it waits over
    // the enlarged view instead.
    if (hit && focusPanel && !hit.pane.classList.contains('cv-focus-primary')) {
      var primary = shown.filter(function (p) {
        return p.pane.classList.contains('cv-focus-primary');
      })[0];
      if (primary) return primary.pane;
    }
    return hit ? hit.pane : null;
  }
  var COMPOSITION_LIFT = 60;
  function anchorCompositionSlot(slot, pane) {
    if (!slot || !slot.parentElement) return;
    var key = pane ? String(selectionSourceSpace) : '';
    if (slot.dataset.anchor !== key) {
      slot.dataset.anchor = key;
      delete slot.dataset.dragged;
      slot.style.left = slot.style.top = slot.style.bottom = slot.style.maxWidth = '';
    }
    if (!pane || slot.dataset.dragged === 'true' ||
        window.matchMedia('(max-width: 700px)').matches) return;
    var frame = slot.parentElement.getBoundingClientRect(), r = pane.getBoundingClientRect();
    slot.style.left = Math.round(r.left - frame.left + 12) + 'px';
    slot.style.top = 'auto';
    // Above the selection bar, which floats over the bottom of the plot.
    slot.style.bottom = Math.round(frame.bottom - r.bottom + COMPOSITION_LIFT) + 'px';
    slot.style.maxWidth = Math.max(120, Math.round(r.width - 24)) + 'px';
  }
  function anchorComposition(id) {
    var pane = compositionSourcePane();
    if (!id) { anchorCompositionSlot(linkedCompositionSlot(false), pane); return; }
    var output = $(id + '_composition');
    if (!output) return;
    anchorCompositionSlot(output, pane);
    var twin = output.nextElementSibling;
    if (twin && twin.getAttribute('data-client-twin') === output.id) {
      anchorCompositionSlot(twin, pane);
    }
  }
  // Linked views' card: the same floating card, over its panels.
  function linkedCompositionSlot(create) {
    var panes = document.querySelector('#shiny-tab-coordinated_views .cv-panes');
    var frame = panes && panes.parentElement;
    if (!frame) return null;
    var slot = frame.querySelector('.cerebro-selection-composition-slot[data-linked]');
    if (!slot && create) {
      slot = document.createElement('div');
      slot.className = 'cerebro-selection-composition-slot';
      slot.setAttribute('data-linked', 'true');
      if (getComputedStyle(frame).position === 'static') frame.style.position = 'relative';
      frame.appendChild(slot);
    }
    return slot;
  }
  function renderLinkedComposition() {
    var groupName = compGroupName(), g = catOf(groupName);
    var slot = linkedCompositionSlot(!singleActive && !!(sel && sel.size && g));
    if (!slot) return;
    if (singleActive || !sel || !sel.size || !g) {
      slot.innerHTML = '';
      slot.style.display = 'none';
      return;
    }
    slot.style.display = '';
    var rows = [];
    sel.forEach(function (i) { rows.push(i); });
    renderClientComposition(slot, { total: D.n, unit: 'cells' }, rows, {
      name: groupLabel(groupName),
      levels: g.levels,
      values: g.values,
      colors: g.levels.map(function (level, k) {
        return (g.colors && g.colors[k]) || PAL[k % PAL.length];
      })
    });
    anchorCompositionSlot(slot, compositionSourcePane());
  }
  if (window.jQuery) {
    window.jQuery(document).on('shiny:value', function (event) {
      var id = event.target && event.target.id;
      if (!id || !/_composition$/.test(id)) return;
      window.requestAnimationFrame(function () {
        anchorComposition(id.replace(/_composition$/, ''));
      });
    });
  }
  function updateClientSelectionSummary(id) {
    var view = singleView(id), spec = clientSummarySpec(id, view);
    if (!spec || !sel || !sel.size || !D || !D.rows) {
      hideClientSummary(id);
      return;
    }
    var targets = clientSummaryTargets(id);
    var countEl = showClientTwin(targets.count, 'span', 'cerebro-selection-status-count');
    var compositionEl = showClientTwin(targets.composition, 'div',
      'cerebro-selection-composition-slot');
    var serial = ++clientSummarySerial, rows = clientSelectedRows();
    var summaryConfig = CLIENT_SUMMARY_VIEWS[id];
    // A grid names the panel the cells were selected in: a section or its
    // embedding, not the frame.
    var source = summaryConfig.source ||
      (singleActive === id && singleGridSpaces.length && selectionSource) ||
      (view.meta && view.meta.space_label);
    renderClientCount(countEl, spec, rows, null, source);
    // The groups the server summarised by (cerebroSelectionSummary()).
    var groups = spec.groups || [];
    var colorVariable = !summaryConfig.ignoreColor && view.meta && view.meta.color_variable;
    var described = function (name) { return name && spec.columns && spec.columns[name]; };
    var cellType = groups.filter(function (name) {
      return String(name).toLowerCase().replace(/[^a-z0-9]/g, '').indexOf('celltype') === 0;
    })[0];
    var colored = groups.indexOf(colorVariable) >= 0 ? colorVariable : null;
    var profileName = [spec.main_group, cellType, colored].concat(groups).filter(described)[0];
    // The colour of the plot first, so the card reads like it.
    var compositionName = [colored, cellType].concat(groups).filter(described)[0];
    var names = [profileName, compositionName].filter(Boolean);
    Promise.all(names.map(function (name) {
      return clientColumn(spec, name, view.datasetIdentity);
    })).then(function (columns) {
      if (serial !== clientSummarySerial || singleActive !== id) return;
      var byName = {};
      names.forEach(function (name, k) { byName[name] = columns[k]; });
      renderClientCount(countEl, spec, rows, byName[profileName], source);
      renderClientComposition(compositionEl, spec, rows, byName[compositionName]);
      anchorComposition(id);
    }).catch(function () { clientSummaryFailed(id); });
    renderClientSelectionPlot(id);
  }
  // R's quantile(type = 7) of sorted values.
  function quantile7(sorted, p) {
    var h = (sorted.length - 1) * p, lo = Math.floor(h);
    return lo + 1 < sorted.length ? sorted[lo] + (h - lo) * (sorted[lo + 1] - sorted[lo]) : sorted[lo];
  }
  // R's quantile(type = 8) of sorted values (compactViolinData()'s sample).
  function quantile8(sorted, p) {
    var n = sorted.length, h = (n + 1 / 3) * p + 1 / 3, j = Math.floor(h);
    if (j < 1) return sorted[0];
    if (j >= n) return sorted[n - 1];
    return sorted[j - 1] + (h - j) * (sorted[j] - sorted[j - 1]);
  }
  // One violin of cerebroViolinData(): exact summary of every value, density
  // over at most 4096 mid-quantiles (cerebroViolinDensity()).
  function violinGroup(values, maxPoints) {
    maxPoints = maxPoints || 4096;
    var sorted = values.sort(), n = sorted.length, sum = 0;
    for (var i = 0; i < n; i++) sum += sorted[i];
    var q1 = quantile7(sorted, 0.25), median = quantile7(sorted, 0.5), q3 = quantile7(sorted, 0.75);
    var iqr = q3 - q1, lowerfence = sorted[n - 1], upperfence = sorted[0];
    for (i = 0; i < n; i++) if (sorted[i] >= q1 - 1.5 * iqr) { lowerfence = sorted[i]; break; }
    for (i = n - 1; i >= 0; i--) if (sorted[i] <= q3 + 1.5 * iqr) { upperfence = sorted[i]; break; }
    var m = Math.min(n, maxPoints), sample = new Float64Array(m);
    for (i = 0; i < m; i++) sample[i] = n > maxPoints ? quantile8(sorted, (i + 0.5) / m) : sorted[i];
    var lo = sorted[0], hi = sorted[n - 1], density = [];
    if (m >= 2 && hi > lo) {
      var mean = 0, ss = 0;
      for (i = 0; i < m; i++) mean += sample[i];
      mean /= m;
      for (i = 0; i < m; i++) ss += (sample[i] - mean) * (sample[i] - mean);
      var sd = Math.sqrt(ss / (m - 1));
      var spread = Math.min(sd, (quantile7(sample, 0.75) - quantile7(sample, 0.25)) / 1.349);
      if (!(spread > 0)) spread = sd;
      var bw = 1.059 * spread * Math.pow(m, -0.2);
      if (bw > 0 && isFinite(bw)) {
        var peak = 0;
        for (var g = 0; g < 96; g++) {
          var x = lo + (hi - lo) * g / 95, d = 0;
          for (i = 0; i < m; i++) { var z = (x - sample[i]) / bw; d += Math.exp(-0.5 * z * z); }
          density.push(d);
          if (d > peak) peak = d;
        }
        density = density.map(function (d) { return Number((d / peak).toPrecision(3)); });
      }
    }
    return {
      n: n, mean: sum / n, q1: q1, median: median, q3: q3, lowerfence: lowerfence,
      upperfence: upperfence, minimum: lo, maximum: hi, approximate: n > maxPoints,
      violin: { lo: lo, hi: hi, density: density }
    };
  }
  function selectionViolinChart(column, rows, universe, total, name) {
    var values = column.values, n = universe === 'all' ? total : universe.length;
    var chosen = new Uint8Array(values.length), k;
    for (k = 0; k < rows.length; k++) chosen[rows[k]] = 1;
    var picked = new Float32Array(rows.length), rest = new Float32Array(n);
    var a = 0, b = 0;
    for (k = 0; k < rows.length; k++) {
      var v = values[rows[k]];
      if (isFinite(v)) picked[a++] = v;
    }
    for (k = 0; k < n; k++) {
      var row = universe === 'all' ? k : universe[k];
      if (chosen[row]) continue;
      var w = values[row];
      if (isFinite(w)) rest[b++] = w;
    }
    return selectedViolins(name, picked.subarray(0, a), rest.subarray(0, b));
  }
  // cerebroViolinData() of the selected against the other values.
  // `fill` colours both violins (an RGB channel), `panel` titles a panel.
  function selectedViolins(title, selected, others, fill, maxPoints, panel) {
    var chart = { type: 'violin', mode: 'number', y_title: title, title: panel || null,
      groups: [], colors: [], n: [], mean: [], q1: [], median: [], q3: [],
      lowerfence: [], upperfence: [], minimum: [], maximum: [], approximate: [], violins: [] };
    [['selected', selected, 0], ['not selected', others, 1]].forEach(function (entry) {
      if (!entry[1].length) return;
      var group = violinGroup(entry[1], maxPoints);
      chart.groups.push(entry[0]); chart.colors.push(fill || SELECTION_COLORS[entry[2]]);
      ['n', 'mean', 'q1', 'median', 'q3', 'lowerfence', 'upperfence', 'minimum',
        'maximum', 'approximate'].forEach(function (key) { chart[key].push(group[key]); });
      chart.violins.push(group.violin);
    });
    return chart;
  }
  function selectionBarChart(column, rows) {
    var counts = countCodes(column, rows), categories = [], colors = [], values = [];
    for (var c = 0; c < counts.length; c++) {
      if (!(counts[c] > 0)) continue;
      categories.push(String(column.levels[c]));
      colors.push(column.colors[c] || '#898989');
      values.push(counts[c]);
    }
    return { type: 'bar', categories: categories, series: ['Number of cells'],
      category_colors: colors, values: [values], percent: false, format: 'integer',
      outline: null, y_title: 'Number of cells' };
  }
  // The expression column of a Gene expression table: the drawn values of
  // one flat panel (a gene, or the mean of several), else none.
  // The expression series of a Gene expression frame, as
  // expressionSummaryData() on the server: one (a gene, or the mean of
  // several; column expression_level), one per gene in separate panels, or one
  // per RGB channel. Null when the frame does not hold them.
  var RGB_CHANNELS = { r: '#dc2626', g: '#16a34a', b: '#2563eb' };
  function clientExpressionSeries(view) {
    var data = view && view.data, meta = view && view.meta || {};
    if (!data || !D) return null;
    var aligned = function (values) { return values instanceof Float64Array && values.length === D.n; };
    if (meta.color_type === 'rgb') {
      var genes = data.rgb_genes || {}, rgb = data.rgb || {};
      var channels = Object.keys(RGB_CHANNELS).filter(function (c) { return genes[c] != null; });
      if (!channels.length || !channels.every(function (c) { return aligned(rgb[c]); })) return null;
      return channels.map(function (c) {
        return { label: c.toUpperCase() + ' · ' + genes[c], values: rgb[c], color: RGB_CHANNELS[c] };
      });
    }
    if (meta.color_type !== 'continuous') return null;
    if (aligned(data.color)) {
      return [{ label: 'expression_level', values: data.color }];
    }
    var map = data.color && typeof data.color === 'object' ? data.color : null;
    var names = map ? Object.keys(map) : [];
    if (names.length < 2 || !names.every(function (name) { return aligned(map[name]); })) return null;
    return names.map(function (name) { return { label: name, values: map[name] }; });
  }
  function clientTableReady(id, view) {
    var config = CLIENT_SUMMARY_VIEWS[id];
    return !!(config && config.table && D && Array.isArray(D.cells) && D.cells.length === D.n &&
      (!config.table.expression || clientExpressionSeries(view)));
  }
  // The shown trajectory's DR_1, DR_2, pseudotime and state by canonical row
  // (trajectory_table_resource() on the server), for its table.
  var trajectoryTableWaiters = [], trajectoryTableFiles = new Map();
  function requestTrajectoryTable(context) {
    return new Promise(function (resolve) {
      trajectoryTableWaiters.push({ context: context, resolve: resolve });
      if (trajectoryTableWaiters.length === 1) {
        Shiny.setInputValue('trajectory_table_resource_request',
          { dataset_context: context, nonce: Date.now() }, { priority: 'event' });
      }
    }).then(function (message) {
      if (!message || message.unavailable || !message.url) throw new Error('Trajectory table unavailable');
      var url = String(message.url), n = Number(message.cells);
      if (!trajectoryTableFiles.has(url)) {
        var pending = window.fetch(url, { credentials: 'same-origin', cache: 'force-cache' })
          .then(function (response) {
            if (!response.ok) throw new Error('Trajectory table request failed');
            return response.arrayBuffer();
          }).then(function (buffer) {
            if (buffer.byteLength !== n * 20) throw new Error('Trajectory table byte count mismatch');
            return {
              rows: new Int32Array(buffer, 0, n), dr1: new Float32Array(buffer, 4 * n, n),
              dr2: new Float32Array(buffer, 8 * n, n), pseudotime: new Float32Array(buffer, 12 * n, n),
              state: new Int32Array(buffer, 16 * n, n), levels: message.state_levels || [], lookup: null
            };
          });
        trajectoryTableFiles.set(url, pending);
        pending.catch(function () { trajectoryTableFiles.delete(url); });
      }
      return trajectoryTableFiles.get(url);
    });
  }
  function receiveTrajectoryTable(message) {
    var waiters = trajectoryTableWaiters;
    trajectoryTableWaiters = [];
    waiters.forEach(function (waiter) {
      waiter.resolve(message && sameDatasetContext(waiter.context, message.dataset_context)
        ? message : null);
    });
  }
  // The metadata columns of a table, read at the listed canonical rows.
  function metadataTableColumns(loaded, rows) {
    return loaded.filter(Boolean).map(function (column) {
      var values = column.values;
      return { name: column.name, kind: column.kind, levels: column.levels,
        colors: column.colors, palette: column.palette,
        value: function (i) { return values[rows[i]]; } };
    });
  }
  // `holder` keeps whether the table is open across rebuilt boxes.
  function mountSelectionTable(twin, n, columns, table, spec, holder) {
    var formatting = $(table.formatting), highlighting = $(table.highlighting);
    window.CerebroSelectionTable.mount(twin, {
      n: n, columns: columns, fileName: table.file,
      numberFormatting: !formatting || formatting.checked,
      colorHighlighting: !highlighting || highlighting.checked,
      colors: spec.table_colors,
      open: !!holder._clientTableOpen,
      onToggle: function (open) { holder._clientTableOpen = open; }
    });
  }
  var clientTableSerial = 0;
  function renderClientSelectionTable(id) {
    var view = singleView(id), spec = clientSummarySpec(id, view);
    var config = CLIENT_SUMMARY_VIEWS[id], table = config && config.table;
    var output = table && $(table.output);
    if (!spec || !output || !window.CerebroSelectionTable || !sel || !sel.size ||
        !D || !D.rows || !clientTableReady(id, view)) return;
    var twin = showClientTwin(output, 'div', 'cerebro-selection-table');
    var points = new Int32Array(sel.size), rows = clientSelectedRows(points);
    var cells = D.cells, expression = table.expression ? clientExpressionSeries(view) : null;
    var names = (spec.metadata_columns || []).slice();
    var serial = ++clientTableSerial;
    var trajectory = table.trajectory
      ? requestTrajectoryTable(view.dataset_context)
      : Promise.resolve(null);
    Promise.all([trajectory].concat(names.map(function (name) {
      return clientColumn(spec, name, view.datasetIdentity).catch(function () { return null; });
    }))).then(function (all) {
      if (serial !== clientTableSerial || singleActive !== id || !twin.isConnected) return;
      var path = all[0], loaded = all.slice(1);
      var columns = [{ name: 'cell_barcode', kind: 'text',
        value: function (i) { return cells[points[i]]; } }];
      if (path) {
        // As the server's table: the trajectory's columns after the names,
        // then the metadata and the canonical row (cell_index).
        if (!path.lookup) {
          path.lookup = new Int32Array(spec.total).fill(-1);
          for (var r = 0; r < path.rows.length; r++) path.lookup[path.rows[r]] = r;
        }
        var at = function (i) { return path.lookup[rows[i]]; };
        [['DR_1', path.dr1], ['DR_2', path.dr2], ['pseudotime', path.pseudotime]].forEach(function (entry) {
          var values = entry[1];
          columns.push({ name: entry[0], kind: 'numeric',
            value: function (i) { var k = at(i); return k >= 0 ? values[k] : NaN; } });
        });
        columns.push({ name: 'state', kind: 'categorical', levels: path.levels, colors: [],
          value: function (i) { var k = at(i); return k >= 0 ? path.state[k] : -1; } });
      }
      (expression || []).forEach(function (series) {
        var values = series.values;
        columns.push({ name: series.label, kind: 'numeric',
          value: function (i) { return values[points[i]]; } });
      });
      columns = columns.concat(metadataTableColumns(loaded, rows));
      if (path) {
        columns.push({ name: 'cell_index', kind: 'numeric',
          value: function (i) { return rows[i] + 1; } });
      }
      mountSelectionTable(twin, rows.length, columns, table, spec, view);
    }).catch(function () { clientSummaryFailed(id); });
  }
  // Gene expression's "Expression in selected cells" for one flat panel: the
  // drawn values of the selected points against the other points the group
  // filters keep (plotExpressionSummary() on the server).
  function clientFilterPass(i) {
    for (var name in groupFilter) {
      if (name.indexOf(SINGLE_FILTER_PREFIX) !== 0 || !groupFilter[name]) continue;
      var group = D.groups[name];
      if (group && !groupFilter[name].has(+group.values[i])) return false;
    }
    return true;
  }
  var clientExpressionSerial = 0;
  function renderClientExpressionPlot(id) {
    var view = singleView(id), config = CLIENT_SUMMARY_VIEWS[id];
    var target = config && config.expressionPlot && $(config.expressionPlot.output);
    var series = clientExpressionSeries(view);
    if (!target || !series || !clientSummarySpec(id, view) || !window.CerebroCharts ||
        !sel || !sel.size || !D) return;
    var twin = showClientTwin(target, 'div', 'cerebro-chart');
    var serial = ++clientExpressionSerial, n = D.n, chosen = new Uint8Array(n), kept = new Uint8Array(n);
    sel.forEach(function (i) { chosen[i] = 1; });
    for (var i = 0; i < n; i++) kept[i] = clientFilterPass(i) ? 1 : 0;
    // The density budget of plotExpressionSummary(), shared by the panels.
    var points = Math.max(32, Math.min(4096, Math.floor(65536 / (2 * series.length))));
    var panels = series.map(function (entry) {
      var values = entry.values, picked = new Float32Array(sel.size), rest = new Float32Array(n);
      var a = 0, b = 0;
      for (var k = 0; k < n; k++) {
        var v = values[k];
        if (!kept[k] || !isFinite(v)) continue;
        if (chosen[k]) picked[a++] = v; else rest[b++] = v;
      }
      return selectedViolins('Expression level', picked.subarray(0, a), rest.subarray(0, b),
        entry.color, points, series.length > 1 ? entry.label : null);
    });
    if (serial === clientExpressionSerial && twin.isConnected) {
      window.CerebroCharts.render(twin, panels.length === 1 ? panels[0]
        : { type: 'violin', mode: 'number', y_title: 'Expression level', panels: panels });
    }
  }
  // Linked views' plot and table of selected cells. The panels hold every
  // cell in canonical order, so a selected index is a canonical row.
  var LINKED_SELECTION = {
    ui: 'coordviews_selected_cells_UI', plot: 'coordviews_selected_cells_plot',
    variable: 'coordviews_selected_cells_plot_variable', table: 'coordviews_selected_cells_table',
    formatting: 'coordviews_selected_cells_table_number_formatting',
    highlighting: 'coordviews_selected_cells_table_color_highlighting',
    file: 'linked_views_selected_cells'
  };
  var linkedClientOff = false, linkedSelectionSerial = 0;
  function linkedSelectionSpec() {
    var spec = selectionSpec;
    return !singleActive && D && !linkedClientOff && spec && !spec.unavailable &&
      sameDatasetContext(spec.dataset_context, D.dataset_context) ? spec : null;
  }
  function linkedSelectionRows() {
    var rows = new Int32Array(sel.size), k = 0;
    sel.forEach(function (i) { rows[k++] = i; });
    return rows;
  }
  function linkedSelectionFailed() {
    linkedClientOff = true;
    hideClientTwin($(LINKED_SELECTION.plot));
    hideClientTwin($(LINKED_SELECTION.table));
    if (!singleActive) reportSelection('interaction');
  }
  function renderLinkedSelection() {
    var spec = linkedSelectionSpec();
    if (!spec || !sel || !sel.size || !window.CerebroCharts || !window.CerebroSelectionTable) return;
    var identity = linkedBundleResourceIdentity(D), serial = ++linkedSelectionSerial;
    var rows = linkedSelectionRows(), total = D.n;
    var plot = $(LINKED_SELECTION.plot), variable = $(LINKED_SELECTION.variable);
    if (plot && variable && variable.value) {
      var plotTwin = showClientTwin(plot, 'div', 'cerebro-chart');
      var name = variable.value;
      clientColumn(spec, name, identity).then(function (column) {
        if (serial !== linkedSelectionSerial || singleActive || !plotTwin.isConnected) return;
        window.CerebroCharts.render(plotTwin, column.kind === 'numeric'
          ? selectionViolinChart(column, rows, 'all', total, name)
          : selectionBarChart(column, rows));
      }).catch(linkedSelectionFailed);
    }
    var table = $(LINKED_SELECTION.table);
    if (!table || !spec.cell_names) return;
    var tableTwin = showClientTwin(table, 'div', 'cerebro-selection-table');
    var names = (spec.metadata_columns || []).slice();
    Promise.all([fetchCellNames(spec.cell_names, identity)].concat(names.map(function (n) {
      return clientColumn(spec, n, identity).catch(function () { return null; });
    }))).then(function (loaded) {
      if (serial !== linkedSelectionSerial || singleActive || !tableTwin.isConnected) return;
      var cellNames = loaded[0].names;
      mountSelectionTable(tableTwin, rows.length, [{ name: 'cell_barcode', kind: 'text',
        value: function (i) { return cellNames[rows[i]]; } }]
        .concat(metadataTableColumns(loaded.slice(1), rows)), LINKED_SELECTION, spec, LINKED_SELECTION);
    }).catch(linkedSelectionFailed);
  }
  function renderClientSelectionPlot(id) {
    var view = singleView(id), spec = clientSummarySpec(id, view);
    var targets = clientSummaryTargets(id);
    if (!spec || !targets.plot || !targets.variable || !window.CerebroCharts ||
        !sel || !sel.size || !D || !D.rows) return;
    var name = targets.variable.value;
    if (!name) return;
    var twin = showClientTwin(targets.plot, 'div', 'cerebro-chart');
    var serial = ++clientPlotSerial, rows = clientSelectedRows(), universe = D.rows;
    clientColumn(spec, name, view.datasetIdentity).then(function (column) {
      if (serial !== clientPlotSerial || singleActive !== id || !twin.isConnected) return;
      window.CerebroCharts.render(twin, column.kind === 'numeric'
        ? selectionViolinChart(column, rows, universe, spec.total, name)
        : selectionBarChart(column, rows));
    }).catch(function () { clientSummaryFailed(id); });
  }
  // The plot box is rebuilt by the server for each selection, and its variable
  // is a Shiny input: draw again once either has changed.
  if (window.jQuery) {
    window.jQuery(document).on('shiny:value shiny:inputchanged', function (event) {
      if (!singleActive && [LINKED_SELECTION.ui, LINKED_SELECTION.variable,
        LINKED_SELECTION.formatting, LINKED_SELECTION.highlighting].indexOf(event.name) >= 0) {
        setTimeout(function () { if (!singleActive) renderLinkedSelection(); }, 0);
        return;
      }
      var id = singleActive, config = id && CLIENT_SUMMARY_VIEWS[id];
      var table = config && config.table;
      if (config && config.expressionPlot && event.name === config.expressionPlot.ui) {
        setTimeout(function () {
          if (singleActive === id && clientSummarySpec(id, singleView(id))) {
            renderClientExpressionPlot(id);
          }
        }, 0);
        return;
      }
      if (table && (event.name === table.ui || event.name === table.formatting ||
          event.name === table.highlighting)) {
        setTimeout(function () {
          if (singleActive === id && clientSummarySpec(id, singleView(id))) {
            renderClientSelectionTable(id);
          }
        }, 0);
        return;
      }
      if (!config || !config.plot) return;
      if (event.name !== config.prefix + '_selected_cells_plot_UI' &&
          event.name !== config.prefix + '_selected_cells_plot_select_variable') return;
      setTimeout(function () {
        if (singleActive === id && clientSummarySpec(id, singleView(id))) {
          renderClientSelectionPlot(id);
        }
      }, 0);
    });
  }
  function reportSelection(eventKind, restoreReport) {
    eventKind = eventKind || 'interaction';
    var hasSelection = !!(sel && sel.size);
    var shiny = typeof Shiny !== 'undefined' && Shiny.setInputValue;
    if (!singleActive) {
      if (D) requestSelectionSpec(D.dataset_context);
      var linkedSpec = hasSelection && linkedSelectionSpec();
      if (shiny) {
        Shiny.setInputValue('coordviews_selection_indices', {
          indices_bits: hasSelection ? selectionRowBits(sel, 'all') : null,
          client_plot: !!linkedSpec,
          client_table: !!(linkedSpec && linkedSpec.cell_names),
          dataset_context: D && D.dataset_context
        });
      }
      if (linkedSpec) renderLinkedSelection();
      window.dispatchEvent(new CustomEvent('cerebro:linkedviews-selection', {
        detail: { selectedCells: hasSelection ? sel.size : 0, dataset_context: D && D.dataset_context }
      }));
      return;
    }
    // Points with canonical rows are reported by row: the server reads the
    // selected cells by position instead of matching a million names, and the
    // browser never sends those names (tens of MB) back.
    var rowBits = hasSelection && D && D.rows ? selectionRowBits(sel, D.rows) : null;
    var specialistReport = rowBits
      ? {pending: false, ids: [], selectedCells: sel.size}
      : window.CBViewState.specialistSelectionReport(sel, D && D.cells, D && D.n);
    var pendingStableSelection = specialistReport.pending;
    var arr = specialistReport.ids;
    // The specialist-state event below reports these with or without Shiny.
    var activeView = singleView(singleActive);
    var renderKey = activeView && activeView.data && activeView.data.render_key;
    // Summarised here when the browser holds the codes to count the rows.
    var clientSummary = !!(rowBits && clientSummarySpec(singleActive, activeView));
    var clientTable = clientSummary && clientTableReady(singleActive, activeView);
    var clientExpression = clientSummary && !!(CLIENT_SUMMARY_VIEWS[singleActive].expressionPlot &&
      clientExpressionSeries(activeView));
    if (CLIENT_SUMMARY_VIEWS[singleActive] && activeView) {
      requestSelectionSpec(activeView.dataset_context);
    }
    if (shiny) {
      // Stable IDs identify the selection on their own. Send coordinates
      // only as the fallback key when some selected cell has no ID.
      var sp = spaceById[singleSpaceIds[0]], x = [], y = [];
      var needCoordinates = arr && arr.some(function (id) {
        return id == null || id === '';
      });
      if (needCoordinates && sp) sel.forEach(function (i) {
        x.push(sp.x[i]); y.push(sp.y[i]);
      });
      // Large specialist views paint before their stable cell IDs arrive.
      // Publish null during that window so every selected-cell result UI is
      // gated off instead of retaining stale/empty Plot and Table shells.
      // onSingleAuxBinary() reports only the then-current selection as soon
      // as the deferred IDs have been attached.
      Shiny.setInputValue(singleActive + '_persistent_selection', rowBits ? {
        x: [], y: [], ids: [],
        rows_bits: rowBits,
        client_summary: clientSummary,
        client_table: clientTable,
        client_expression: clientExpression,
        source: selectionSource || null,
        dataset_context: activeView && activeView.dataset_context
      } : {
        x: pendingStableSelection || !arr ? [] : x,
        y: pendingStableSelection || !arr ? [] : y,
        ids: pendingStableSelection || !arr ? [] : arr,
        // The panel the cells were selected in (a Spatial grid's section).
        source: selectionSource || null,
        dataset_context: activeView && activeView.dataset_context
      });
      if (eventKind === 'primary' && renderKey != null) {
        Shiny.setInputValue(singleActive + '_rendered_state', {
          render_key: String(renderKey),
          dataset_context: activeView.dataset_context
        }, { priority: 'event' });
      }
    }
    if (clientSummary) {
      updateClientSelectionSummary(singleActive);
      if (clientTable) renderClientSelectionTable(singleActive);
      if (clientExpression) renderClientExpressionPlot(singleActive);
    } else if (CLIENT_SUMMARY_VIEWS[singleActive]) {
      hideClientSummary(singleActive);
    }
    var guide = $(singleActive + '_selection_guide');
    var active = $(singleActive + '_selection_active');
    if (guide) guide.classList.toggle('cerebro-selection-status-hidden', hasSelection);
    if (active) active.classList.toggle('cerebro-selection-status-hidden', !hasSelection);
    var datasetFingerprint = D
      ? String(D.dataset_fingerprint || D.cell_fingerprint || '')
      : '';
    if (!/^md5-cell-set-v1:[0-9a-f]{32}$/.test(datasetFingerprint)) return;
    var timing = singleTiming[singleActive] || {};
    var renderedPanel = panels.filter(function (panel) {
      return panel && panel.spaceId && panel.canvas;
    })[0];
    window.dispatchEvent(new CustomEvent('cerebro:specialist-state', { detail: {
      viewId: singleActive,
      dataset_context: activeView && activeView.dataset_context,
      selectedCells: specialistReport.selectedCells,
      selectionRestore: restoreReport || null,
      selectionPending: pendingStableSelection,
      datasetFingerprint: datasetFingerprint,
      eventKind: eventKind,
      renderKey: renderKey == null ? null : String(renderKey),
      generation: Number(timing.generation) || 0,
      renderRequestSent: !!timing.renderRequestSent,
      renderedPointCount: Number(
        renderedPanel && renderedPanel.canvas.dataset.pointCount
      ) || 0
    } }));
  }

  function attachSingleDatasetIdentity(identity) {
    var fingerprint = identity && identity.cell_fingerprint;
    if (!fingerprint) return;
    var staleCache = Object.keys(singleViews).some(function (id) {
      var shown = singleViews[id] && singleViews[id].datasetIdentity;
      if (!shown || !shown.cell_fingerprint) return false;
      return String(shown.cell_fingerprint) !== String(fingerprint) ||
        Number(shown.cell_count) !== Number(identity.cell_count) ||
        String(shown.cell_order_fingerprint || '') !==
          String(identity.cell_order_fingerprint || '');
    });
    var staleActive = singleActive && D && D.dataset_fingerprint &&
      String(D.dataset_fingerprint) !== String(fingerprint);
    if (staleCache || staleActive) {
      resetSingleViews();
      return;
    }
    if (!singleActive || !D || D.dataset_fingerprint) return;
    D.dataset_fingerprint = String(fingerprint);
    reportSelection();
  }

  function reportSingleHiddenGroups() {
    if (!singleActive || typeof Shiny === 'undefined' || !Shiny.setInputValue) return;
    var group = catOf(singleSpaceModes[singleLeadId()]);
    var names = group ? Array.from(hidden).map(function (index) {
      return group.levels[index];
    }).filter(function (name) { return name != null; }) : [];
    var view = singleView(singleActive);
    Shiny.setInputValue(singleActive + '_hidden_groups', {
      groups: names,
      dataset_context: view && view.dataset_context
    });
    if (sel && sel.size && clientSummarySpec(singleActive, view) && D && D.rows) {
      updateClientSelectionSummary(singleActive);
    }
  }

  // ---- readouts (composition + top clonotypes) — fully client-side --------
  function compactSpaceLabel(space, fallback) {
    if (space && space._baseSpaceId) {
      space = spaceById[space._baseSpaceId] || space;
    }
    var label = String((space && space.label) || fallback || '');
    if (space && space.trajectory) return 'Trajectory';
    if (space && (space.id === 'clone' || space._role === 'clone')) return 'TCR';
    if ((space && space._projectionName) || /\((?:expression\b|3-D\b)[^)]*\)$/i.test(label)) {
      return label.replace(/\s*\((?:expression\b|3-D\b)[^)]*\)\s*$/i, '').toUpperCase();
    }
    return label;
  }

  // How many of the selected cells each lens maps: a chip per panel, counted
  // a slice of the main thread at a time and filled in as the counts come
  // (tens of thousands of cells in the 60 sections of the Allen atlas took
  // 0.2 s in the task that draws the selection).
  var coverageTimer = 0;
  function renderSelectionCoverage(sourceBaseId) {
    clearTimeout(coverageTimer);
    var coverage = $('cv-selcoverage');
    if (!coverage) return;
    var cohort = sel, total = sel.size, seenSpaces = {};
    var queue = panels.filter(function (p) { return p.spaceId && p.ok; });
    coverage.textContent = '';
    coverage.hidden = true;
    var step = function () {
      var began = performance.now();
      while (queue.length) {
        if (sel !== cohort) return;
        var p = queue.shift();
        var space = spaceById[p.spaceId];
        var baseId = (space && space._baseSpaceId) || p.spaceId;
        if (baseId === sourceBaseId || seenSpaces[baseId]) continue;
        seenSpaces[baseId] = true;
        var n = 0; cohort.forEach(function (i) { if (p.ok[i]) n++; });
        var baseSpace = spaceById[baseId] || space;
        var label = baseSpace ? baseSpace.label : baseId;
        var child = document.createElement('span');
        var description = label + ': ' + fmt(n) + ' of ' + fmt(total) +
          ' selected cells mapped';
        child.className = 'cv-coverage-item';
        child.textContent = compactSpaceLabel(baseSpace, label) + ' ' + fmt(n);
        child.title = description;
        child.setAttribute('aria-label', description);
        coverage.appendChild(child);
        coverage.hidden = false;
        if (queue.length && performance.now() - began > 12) {
          coverageTimer = setTimeout(step, 0);
          return;
        }
      }
    };
    step();
  }

  function renderSelbar() {
    var bar = $('cv-selbar');
    if (!bar) return;
    clearTimeout(coverageTimer);
    if (sel && sel.size) {
      var kicker = $('cv-sel-kicker');
      if (kicker) {
        kicker.hidden = true;
        kicker.textContent = '';
      }
      $('cv-seltext').innerHTML = '<b>' + fmt(sel.size) + '</b> / ' +
        fmt(D.n) + ' selected';

      // Give the geometry a compact biological identity. This is descriptive:
      // the dominant registered category and its observed share, not an inferred
      // interpretation of the selection.
      var profile = $('cv-selprofile'), compName = compGroupName();
      var g = catOf(compName), top = null, counts = {};
      if (g) {
        sel.forEach(function (i) {
          var lv = g.values[i];
          if (g.levels[+lv] != null) counts[lv] = (counts[lv] || 0) + 1;
        });
        Object.keys(counts).forEach(function (lv) {
          if (!top || counts[lv] > top[1]) top = [lv, counts[lv]];
        });
      }
      if (profile) {
        profile.textContent = top
          ? (g.levels[+top[0]] + ' · ' + Math.round(top[1] / sel.size * 100) + '%')
          : '';
        profile.hidden = !top;
      }

      var sourceSpace = selectionSourceSpace && spaceById[selectionSourceSpace];
      var sourceBaseId = (sourceSpace && sourceSpace._baseSpaceId) ||
        selectionSourceSpace;
      var sourceBaseSpace = sourceBaseId && spaceById[sourceBaseId];
      var origin = $('cv-selorigin');
      if (origin) {
        var sourceLabel = (sourceBaseSpace && sourceBaseSpace.label) || selectionSource;
        origin.textContent = selectionSource
          ? ('From ' + compactSpaceLabel(sourceSpace, selectionSource)) : '';
        origin.hidden = !selectionSource;
        if (selectionSource) {
          origin.title = 'Selected in ' + sourceLabel;
          origin.setAttribute('aria-label', 'Selected in ' + sourceLabel);
        } else {
          origin.removeAttribute('title');
          origin.removeAttribute('aria-label');
        }
      }

      // A cohort remains the same set even when one lens cannot place every
      // member. Report that coverage rather than silently making it look smaller.
      renderSelectionCoverage(sourceBaseId);
    } else if (pick != null && nicheSet) {
      // A picked Trekker nucleus is the single-cell counterpart of an active
      // cohort. Keep it in the same shared-state surface so its identity,
      // neighbourhood, and Clear action remain visible across every lens.
      var pickKicker = $('cv-sel-kicker');
      if (pickKicker) {
        pickKicker.hidden = false;
        pickKicker.textContent = 'Active cell';
      }
      $('cv-seltext').innerHTML = 'Picked nucleus <b>' + esc(cellLabel(pick)) + '</b>';

      var pickProfile = $('cv-selprofile'), pickGroup = catOf(compGroupName());
      if (pickProfile) {
        pickProfile.hidden = false;
        var pickLevel = pickGroup && pickGroup.values[pick];
        pickProfile.textContent = pickGroup && pickGroup.levels[pickLevel] != null
          ? pickGroup.levels[pickLevel] : 'Single nucleus';
      }
      var pickOrigin = $('cv-selorigin');
      if (pickOrigin) {
        pickOrigin.hidden = false;
        pickOrigin.removeAttribute('title');
        pickOrigin.removeAttribute('aria-label');
        pickOrigin.textContent = 'Single-cell neighbourhood';
      }
      var pickCoverage = $('cv-selcoverage');
      if (pickCoverage) {
        pickCoverage.hidden = false;
        pickCoverage.removeAttribute('title');
        pickCoverage.removeAttribute('aria-label');
        pickCoverage.textContent = Math.max(0, nicheSet.size - 1) +
          ' neighbours within ' + nicheRadius + ' µm';
      }
    }
    revealEl(bar, !!((sel && sel.size) || (pick != null && nicheSet)));
    renderWorkspaceGuide();
  }
  // Trekker: cell-type composition of the picked nucleus's physical neighbours
  // within the niche radius (µm). Uses the physical (spatial) space coords. Shown
  // in place of the empty readout when a single nucleus is picked.
  // Compute the niche: the picked nucleus + every cell within `nicheRadius` µm of
  // it in the Trekker physical space. Doubles as the highlight set — cells in
  // it stay solid, everything else fades. Null unless a single nucleus is picked
  // (and no lasso selection is active). The distance loop is CBGeom.nicheAround
  // inclusive=<=, skipNaN=true (unpositioned cells align to NaN here).
  function trekkerSpace() {
    return window.CBViewState.spaceByRole(spaceById, 'trekker');
  }
  function panelIsTrekker(panel) {
    var space = panel && spaceById[panel.spaceId];
    return !!(space && (space.id === 'trekker' || space._role === 'trekker'));
  }
  function rebuildNiche() {
    nicheSet = null;
    if (pick == null || (sel && sel.size) || !D.trekker) return;
    var sp = trekkerSpace();
    if (!sp || !sp.x) return;
    var px = sp.x[pick], py = sp.y[pick];
    if (px == null || isNaN(px)) return;   // picked cell not positioned
    nicheSet = CBGeom.nicheAround(
      sp.x, sp.y, D.n, pick, px, py,
      nicheRadius * nicheRadius, true, true
    );
  }
  // Composition bar-chart HTML for a {levelIdx: count} map under categorical
  // group g, sorted descending, bars scaled to the top count. Shared by the
  // selection readout and the Trekker niche readout (identical markup).
  function compBars(comp, g) {
    var rows = Object.keys(comp).map(function (k) { return [parseInt(k, 10), comp[k]]; })
      .sort(function (a, b) { return b[1] - a[1]; });
    var mx = rows.length ? rows[0][1] : 1;
    return rows.map(function (r) {
      var col = cssColor((g.colors && g.colors[r[0]]) || PAL[r[0] % PAL.length]);
      return '<div class="cv-bar"><span class="cv-bar-nm" style="color:' + col + '">' +
        esc(g.levels[r[0]]) + '</span><span class="cv-bar-tr"><span class="cv-bar-fl" style="width:' +
        (r[1] / mx * 100).toFixed(1) + '%;background:' + col + '"></span></span>' +
        '<span class="cv-bar-ct">' + r[1] + '</span></div>';
    }).join('');
  }
  function renderNiche(host) {
    if (!nicheSet) return false;
    var compGroup = compGroupName();
    var g = catOf(compGroup); if (!g) return false;
    var comp = {}, tot = 0;
    nicheSet.forEach(function (i) {
      if (i === pick) return;   // the composition is of the neighbours
      var lv = g.values[i]; comp[lv] = (comp[lv] || 0) + 1; tot++;
    });
    var head = '<div class="cv-readcol cv-rise"><h4 class="cv-read-h">Niche of picked nucleus ' +
      '<span class="cv-read-sub">' + fmt(tot) + ' neighbours within ' + nicheRadius +
      ' µm · by ' + esc(groupLabel(compGroup)) + '</span></h4>';
    if (!tot) {
      host.innerHTML = head + '<div class="cv-empty-sm">No other nuclei within this ' +
        'radius — increase the niche radius.</div></div>';
      return true;
    }
    host.innerHTML = head + '<div class="cv-bars">' + compBars(comp, g) + '</div></div>';
    return true;
  }
  function fieldSummaryHtml() {
    var fld = fieldOf();
    if (!fld || fld.source !== 'trekker') return '';
    var desc = fld.desc
      ? '<div class="cv-field-desc">' + esc(fld.desc) + '</div>' : '';
    var g = catOf(compGroupName()), selected = !!(sel && sel.size), rows = [];
    if (g) {
      var all = {}, chosen = {}, i, asc = function (a, b) { return a - b; };
      for (i = 0; i < D.n; i++) {
        if (!visible(i)) continue;
        var value = fieldValue(fld, i); if (value == null) continue;
        var level = g.values[i];
        (all[level] || (all[level] = [])).push(value);
        if (selected && sel.has(i)) (chosen[level] || (chosen[level] = [])).push(value);
      }
      Object.keys(all).forEach(function (level) {
        rows.push({
          label: g.levels[+level],
          all: quantile7(all[level].sort(asc), 0.5),
          selected: chosen[level] ? quantile7(chosen[level].sort(asc), 0.5) : null
        });
      });
    } else if (fld.by_type && fld.by_type.length) {
      rows = fld.by_type.map(function (row) {
        return { label: row.type, all: +row.median, selected: null };
      });
    }
    rows.sort(function (a, b) { return (b.all || 0) - (a.all || 0); });
    var max = 0;
    rows.forEach(function (row) {
      max = Math.max(max, row.all || 0, row.selected || 0);
    });
    var table = rows.length ? '<div class="cv-field-table-title">Median by cell type' +
      (selected ? ' <span>Selected vs all visible cells</span>' : '') + '</div>' +
      '<div class="cv-field-table">' + rows.map(function (row) {
        var allWidth = max ? row.all / max * 100 : 0;
        var selectedWidth = max && row.selected != null ? row.selected / max * 100 : 0;
        return '<div class="cv-field-row"><div class="cv-field-type">' + esc(row.label) + '</div>' +
          '<div class="cv-field-bars"><div class="cv-field-track"><span style="width:' +
          allWidth.toFixed(1) + '%"></span></div>' +
          (selected ? '<div class="cv-field-track is-selected"><span style="width:' +
            selectedWidth.toFixed(1) + '%"></span></div>' : '') + '</div>' +
          '<div class="cv-field-values"><span>' + fmtVal(row.all) + '</span>' +
          (selected ? '<b>' + (row.selected == null ? '—' : fmtVal(row.selected)) + '</b>' : '') +
          '</div></div>';
      }).join('') + '</div>' : '';
    return '<div class="cv-readcol cv-rise cv-field-summary"><h4 class="cv-read-h">' +
      esc(fld.label || 'Trekker field') +
      ' <span class="cv-read-sub">physical field</span></h4>' + desc + table + '</div>';
  }
  // The niche radius only means something once a single nucleus is picked (and no
  // lasso selection is active), so its slider is disabled — with a hint tooltip —
  // until then.
  function updateNicheEnabled() {
    var on = (pick != null && !(sel && sel.size));
    setLinkedSliderDisabled('cv-niche', !on);
    var wrap = $('cv-niche-wrap');
    if (wrap) {
      wrap.classList.toggle('cv-disabled', !on);
      wrap.title = on ? '' : 'Click a nucleus in a panel first to set its niche';
    }
  }
  function requestCloneDetails(ids) {
    if (!D || !D.clone || !D.clone.details_deferred ||
        typeof Shiny === 'undefined' || !Shiny.setInputValue) return;
    var missing = [];
    ids.forEach(function (raw) {
      var id = Number(raw);
      if (!Number.isInteger(id) || id < 0 || id >= D.clone.n_clones ||
          D.clone.label[id] != null || pendingCloneDetails.has(id)) return;
      pendingCloneDetails.add(id);
      missing.push(id);
    });
    if (!missing.length) return;
    Shiny.setInputValue('coordviews_clone_details_request', {
      dataset_context: D.dataset_context,
      dataset_fingerprint: configFingerprint(),
      ids: missing,
      nonce: Date.now()
    }, { priority: 'event' });
  }
  function renderReadout() {
    renderLinkedComposition();
    var host = $('cv-readout'); if (!host) return;
    host.style.display = '';
    updateNicheEnabled();
    if (!sel || !sel.size) {
      if (renderNiche(host)) return;   // Trekker: picked-nucleus niche composition
      var fieldOnly = fieldSummaryHtml();
      if (fieldOnly) { host.innerHTML = fieldOnly; return; }
      host.innerHTML = '';
      host.style.display = 'none';
      return;
    }
    var idxs = []; sel.forEach(function (i) { idxs.push(i); });

    // Composition by cell_type if present, else the active categorical colouring,
    // else the first available one. A data set with NO categorical column at all
    // (only numeric meta) has no composition to show — the clonotype readout and
    // the selected-cell panels below still work, so we simply omit this column
    // instead of throwing on g.values.
    // The composition is the floating card over the panels
    // (renderLinkedComposition()).
    var compHtml = '';

    // top clonotypes among the selection (the immune axis in the loop)
    var cloneHtml = '';
    if (D.clone) {
      var cc = {};
      idxs.forEach(function (i) { var ci = D.clone.id[i]; if (ci >= 0) cc[ci] = (cc[ci] || 0) + 1; });
      var crows = Object.keys(cc).map(function (k) { return [parseInt(k, 10), cc[k]]; })
        .sort(function (a, b) { return b[1] - a[1]; }).slice(0, 8);
      requestCloneDetails(crows.map(function (row) { return row[0]; }));
      var withRcp = idxs.filter(function (i) { return D.clone.id[i] >= 0; }).length;
      if (crows.length) {
        cloneHtml = '<div class="cv-readcol cv-rise" style="--cv-rise-delay:60ms"><h4 class="cv-read-h">Top clonotypes in selection' +
          ' <span class="cv-read-sub">' + fmt(withRcp) + ' of ' + fmt(sel.size) +
          ' carry a receptor</span></h4><table class="cv-ctable"><thead><tr>' +
          '<th>#</th><th>Clonotype</th><th class="num">in sel.</th>' +
          '<th class="num">clone size</th><th class="num">% of sel.</th></tr></thead><tbody>' +
          crows.map(function (r, k) {
            var lab = D.clone.label[r[0]] || '(clone ' + r[0] + ')';
            if (lab.length > 42) lab = lab.slice(0, 40) + '…';
            // A clone is called on the V(D)J genes, and one such clone can cover
            // several CDR3s. The label names its dominant sequence; saying so is
            // the difference between a handle and a false identification, since
            // clicking the row selects every cell of the clone, not the ones
            // carrying that sequence.
            var nseq = (D.clone.n_cdr3 && D.clone.n_cdr3[r[0]]) || 1;
            var extra = nseq > 1
              ? ' <span class="cv-cdr3-more" title="' + esc(String(nseq)) +
                ' distinct CDR3 sequences in this clone">+' + (nseq - 1) + '</span>'
              : '';
            return '<tr class="cv-crow" data-clone="' + r[0] + '"><td class="num">' + (k + 1) +
              '</td><td class="cv-cdr3">' + esc(lab) + extra + '</td><td class="num">' + r[1] +
              '</td><td class="num">' + D.clone.size[r[0]] + '</td><td class="num">' +
              (r[1] / sel.size * 100).toFixed(1) + '%</td></tr>';
          }).join('') + '</tbody></table>' +
          '<div class="cv-hint">Click a clonotype row to select all its cells across every panel.</div></div>';
      } else {
        cloneHtml = '<div class="cv-readcol cv-rise" style="--cv-rise-delay:60ms"><h4 class="cv-read-h">Clonotypes</h4>' +
          '<div class="cv-empty-sm">No receptor-bearing cells in this selection.</div></div>';
      }
    }

    host.innerHTML = fieldSummaryHtml() + compHtml + cloneHtml;
    if (!host.innerHTML) host.style.display = 'none';

    // wire clonotype-row -> select its cells (repertoire selection into the loop)
    Array.prototype.forEach.call(host.querySelectorAll('.cv-crow'), function (tr) {
      tr.onclick = function () {
        var cid = parseInt(tr.getAttribute('data-clone'), 10);
        var s = new Set();
        for (var i = 0; i < D.n; i++) if (D.clone.id[i] === cid) s.add(i);
        clearLassos();   // this selection didn't come from a lasso
        setSelection(s, 'Clonotype table');
      };
    });
  }

  // ---- legend (categorical) / colourbar (gene) ----------------------------
  function renderColorbar(show, maxVal, label, minVal) {
    var C = $('cv-cbar'); if (!C) return;
    C.classList.remove('cv-shared-range');
    C.style.display = show ? 'flex' : 'none';
    var g = $('cv-grad');
    if (g) g.style.display = '';
    if (!show) return;
    if (g) {
      var field = fieldOf();
      var stops = [];
      for (var i = 0; i <= 10; i++) {
        var color = field && field.palette
          ? field.palette[Math.round(i / 10 * 255)] : viridisCss(i / 10);
        stops.push(color + ' ' + (i * 10) + '%');
      }
      g.style.background = 'linear-gradient(90deg,' + stops.join(',') + ')';
    }
    // The bar has to show the range the COLOURS actually span. Printing the
    // data's min and max while the colours stop short of them would misreport
    // every cell at the ends: they saturate, and the reader would take the
    // brightest ones for the maximum. The chevrons say where that happens.
    var lo = (minVal == null ? 0 : +minVal), hi = (maxVal == null ? null : +maxVal);
    var r = clipRange(), clipped = false;
    if (r && hi != null) {
      var span = (colorBy === GENE_MODE) ? 255 : ((fieldOf() || {}).scale || 255);
      if (r.lo > 0 || r.hi < span) {
        var lo0 = lo, hi0 = hi;
        lo = lo0 + (hi0 - lo0) * (r.lo / span);
        hi = lo0 + (hi0 - lo0) * (r.hi / span);
        clipped = true;
      }
    }
    var cb0 = $('cv-cb0');
    if (cb0) cb0.textContent = (clipped ? '≤' : '') + lo.toFixed(1);
    var cb1 = $('cv-cb1');
    if (cb1) cb1.textContent = hi == null ? '' : (clipped ? '≥' : '') + hi.toFixed(1);
    var note = $('cv-cbar-note'); if (note) note.textContent = label || 'expression';
  }
  function renderPanelScales(show) {
    panels.forEach(function (panel) {
      if (!panel.pane) return;
      var old = panel.pane.querySelector('.cv-panel-scale');
      if (old) old.remove();
      if (!show || !panel.spaceId) return;
      var field = fieldForMode(panelColorMode(panel));
      if (!field || !field.palette) return;
      var stops = [0, 64, 128, 192, 255].map(function (at, index) {
        return field.palette[at] + ' ' + (index * 25) + '%';
      });
      var scale = document.createElement('span');
      scale.className = 'cv-panel-scale';
      scale.style.background = 'linear-gradient(90deg,' + stops.join(',') + ')';
      scale.title = field.rgbChannel
        ? field.label + ': 0 to ' + field.max + ' (channel maximum)'
        : field.label + ' colour scale; numeric range shared across panels';
      if (field.rgbChannel) {
        scale.setAttribute('aria-label', scale.title);
      }
      var title = panel.pane.querySelector('.cv-ptitle');
      if (title) title.insertAdjacentElement('afterend', scale);
    });
  }
  function renderSharedExpressionRange(field) {
    var C = $('cv-cbar'); if (!C || !field) return;
    C.style.display = 'flex';
    C.classList.add('cv-shared-range');
    var g = $('cv-grad'); if (g) g.style.display = 'none';
    var lo = $('cv-cb0');
    if (lo) lo.textContent = 'Shared expression range:';
    var hi = $('cv-cb1');
    if (hi) hi.textContent = Number(field.min).toFixed(1) + '–' +
      Number(field.max).toFixed(1);
    var note = $('cv-cbar-note'); if (note) note.textContent = '';
  }
  // Each group's cell counts by its values array (renderLegend()).
  var legendCounts = new WeakMap();
  // The split's reference panel is coloured by the Split by column, which the
  // colour legend above does not name: its own row follows the legend.
  function appendSplitLegend() {
    var L = $('cv-legend'); if (!L || !D) return;
    var ref = null;
    panels.forEach(function (p) {
      var space = p.spaceId && spaceById[p.spaceId];
      if (!ref && space && space._splitRef) ref = p;
    });
    var group = ref && catOf(panelColorMode(ref));
    if (!group) return;
    // The main legend already lists these groups when it colours by the column.
    if (panelColorMode(ref) === colorBy) return;
    var row = document.createElement('div');
    row.className = 'cv-split-legend';
    var title = document.createElement('span');
    title.className = 'cv-split-legend-title';
    title.textContent = String(spaceById[ref.spaceId].label).replace(/\s+\u00b7\s.*$/, '') + ':';
    row.appendChild(title);
    var LIMIT = 24;
    group.levels.slice(0, LIMIT).forEach(function (name, index) {
      var item = document.createElement('span');
      item.className = 'cv-lg cv-split-lg';
      var dot = document.createElement('span');
      dot.className = 'cv-dot';
      dot.style.background = cssColor((group.colors && group.colors[index]) ||
        PAL[index % PAL.length]);
      item.appendChild(dot);
      item.appendChild(document.createTextNode(String(name)));
      row.appendChild(item);
    });
    if (group.levels.length > LIMIT) {
      var more = document.createElement('span');
      more.className = 'cv-lg-ct';
      more.textContent = '+' + (group.levels.length - LIMIT) + ' more';
      row.appendChild(more);
    }
    L.appendChild(row);
  }
  function renderLegend() {
    renderLegendMain();
    appendSplitLegend();
  }
  function renderLegendMain() {
    var L = $('cv-legend'); if (!L) return;
    var singlePayload = singleActive && singleView(singleActive);
    L.innerHTML = '';
    L.classList.remove('cv-legend-long');
    if (singlePayload && singlePayload.meta && singlePayload.meta.show_color_scale === false) {
      renderColorbar(false);
      renderPanelScales(false);
      return;
    }
    var distinctPanels = !!(singlePayload && singlePayload.data &&
      singlePayload.data.panel_colorscales &&
      Object.keys(singlePayload.data.panel_colorscales).length > 1);
    renderPanelScales(distinctPanels);
    function item(className, html) {
      var d = document.createElement('div');
      d.className = className;
      d.innerHTML = html;
      L.appendChild(d);
      return d;
    }
    function appendEvidenceLegend() {
      if (evidenceOn) {
        item('cv-lg cv-rgb-lg', '<span class="cv-evidence-dot"></span>Positioning evidence');
      }
    }
    // Continuous modes: colourbar for a single gene; nothing for RGB.
    if (colorBy === GENE_MODE) {
      renderColorbar(!!D.gene, D.gene ? D.gene.max : null,
        D.gene ? (D.gene.gene + ' (log-normalised)') : 'select a gene');
      appendEvidenceLegend();
      return;
    }
    if (colorBy === GENE_PANELS_MODE) {
      var firstPanelField = panels.length ? fieldOf(panels[0]) : null;
      if (firstPanelField) renderSharedExpressionRange(firstPanelField);
      renderPanelScales($('cv-gene-panel-color') &&
        $('cv-gene-panel-color').value === 'distinct');
      return;
    }
    var fld = fieldOf();
    if (fld && fld.rgbChannel) {
      renderColorbar(false);
      renderPanelScales(true);
      // One entry per channel: the Spatial grid draws each channel once per
      // section, all on that channel's one range.
      var listed = {};
      panels.forEach(function (panel) {
        var field = fieldOf(panel);
        if (!panel.spaceId || !field || !field.rgbChannel || listed[field.rgbChannel]) return;
        listed[field.rgbChannel] = true;
        item('cv-lg cv-rgb-lg', '<span class="cv-dot" style="background:' +
          RGB_CHANNELS[field.rgbChannel] + '"></span>' + esc(field.label) +
          ' <span class="cv-rgb-range">0–' + esc(Number(field.max).toPrecision(3)) + '</span>');
      });
      return;
    }
    if (distinctPanels && fld) {
      renderSharedExpressionRange(fld);
      return;
    }
    if (fld && fld.colors) {
      renderColorbar(false);
      (fld.channelLabels || []).forEach(function (label, index) {
        item('cv-lg cv-rgb-lg', '<span class="cv-dot" style="background:' +
          cssColor((fld.channelColors || [])[index]) + '"></span>' + esc(label));
      });
      return;
    }
    if (fld) {   // Trekker physical / meta field → viridis colourbar (min..max)
      // Several panels (one per gene) on one scale: the bar is theirs, not
      // the first panel's gene.
      var shownLabels = {};
      panels.forEach(function (panel) {
        if (!panel.spaceId || !panel.pane || panel.pane.classList.contains('cv-hidden')) return;
        var f = fieldOf(panel);
        if (f && f.label) shownLabels[f.label] = true;
      });
      var shared = Object.keys(shownLabels).length > 1;
      renderColorbar(true, fld.max, shared ? 'Expression · shared scale' : fld.label, fld.min);
      appendEvidenceLegend();
      return;
    }
    if (colorBy === RGB_MODE) {
      // RGB needs both the channel assignments and their blends: without the
      // latter, yellow/cyan/magenta/black points have no visible explanation.
      renderColorbar(false);
      var chans = [['R', '#e11d1d'], ['G', '#12a150'], ['B', '#2563eb']];
      var genes = (D.rgb && D.rgb.genes) || ['', '', ''];
      chans.forEach(function (ch, k) {
        var gene = genes[k] || '';
        item('cv-lg cv-rgb-lg' + (gene ? '' : ' off'),
          '<span class="cv-dot" style="background:' + ch[1] + '"></span>' +
          '<b style="color:' + ch[1] + '">' + ch[0] + '</b> ' +
          (gene ? esc(gene) : '<span class="cv-rgb-none">not set</span>'));
      });
      [
        ['Low expression', RGB_GREY], ['R + G', '#ffff00'], ['R + B', '#ff00ff'],
        ['G + B', '#00ffff'], ['R + G + B', '#000000']
      ].forEach(function (blend) {
        item('cv-lg cv-rgb-lg', '<span class="cv-dot" style="background:' +
          blend[1] + '"></span>' + blend[0]);
      });
      var note = document.createElement('div');
      note.className = 'cv-rgb-note';
      note.textContent = 'Each channel is scaled independently to its gene’s expression range.';
      L.appendChild(note);
      appendEvidenceLegend();
      return;
    }
    renderColorbar(false);
    var g = catOf(colorBy);
    if (!g) { appendEvidenceLegend(); return; }
    // A single view counts the cells it shows, also when "% of cells" and the
    // group filters are applied here rather than by the server.
    var values = g.values;
    var mask = singleActive ? pctMask : null;
    var filtered = !!singleActive && Object.keys(groupFilter).length > 0;
    // Unmasked counts depend on the values alone: counted once per array, not
    // at each of the several renders of a load (1.3 million cells: 10 ms each).
    var cacheable = !mask && !filtered && values && typeof values === 'object';
    var counts = cacheable ? legendCounts.get(values) : null;
    if (!counts || counts.length !== g.levels.length + 1 || counts.n !== D.n) {
      counts = new Float64Array(g.levels.length + 1);
      for (var i = 0; i < D.n; i++) {
        if (mask && !mask[i]) continue;
        if (filtered && !activeCell(i)) continue;
        var level = values[i];
        if (level != null && level >= 0 && level < g.levels.length) counts[level]++;
      }
      counts.n = D.n;
      if (cacheable) legendCounts.set(values, counts);
    }
    // Named like the split's own row below: which column the colours are. A
    // colouring the viewer builds itself (__single_group__...) has no column.
    var legendName = g.label || (String(colorBy).indexOf('__') === 0 ? '' : groupLabel(colorBy));
    if (legendName) {
      var legendTitle = document.createElement('span');
      legendTitle.className = 'cv-split-legend-title cv-lg-title';
      legendTitle.textContent = legendName + ':';
      L.appendChild(legendTitle);
    }
    g.levels.forEach(function (nm, li) {
      var col = cssColor((g.colors && g.colors[li]) || PAL[li % PAL.length]);
      var entry = item('cv-lg' + (hidden.has(li) ? ' off' : ''),
        '<span class="cv-dot" style="background:' + col + '"></span>' +
        // A single group (such as "No gene selected") is every cell: no count.
        esc(nm) + (g.levels.length > 1
          ? ' <span class="cv-lg-ct">(' + (counts[li] || 0) + ')</span>' : '')
      );
      entry.onclick = function () {
        if (hidden.has(li)) hidden.delete(li); else hidden.add(li);
        if (hidden.has(li)) setLegendFocus(null);
        reportSingleHiddenGroups(); renderLegend(); drawAll();
      };
      if (g.levels.length > 1) {
        entry.onmouseenter = function () { setLegendFocus(li); };
      }
    });
    L.onmouseleave = function () { setLegendFocus(null); };
    // Another colouring (or other groups) cascades in; the same legend
    // re-rendered (a group hidden or shown, counts after a filter) does not.
    var legendPage = document.querySelector('.tab-pane.active[id^="shiny-tab-"]');
    var legendKey = (legendPage ? legendPage.id : '') + '\u0003' + String(colorBy) +
      '\u0001' + g.levels.join('\u0002');
    var samePage = shownLegendKey != null &&
      shownLegendKey.split('\u0003')[0] === legendKey.split('\u0003')[0];
    if (samePage && shownLegendKey !== legendKey &&
        typeof L.animate === 'function' && !morphReduced()) {
      var entries = L.querySelectorAll(':scope > .cv-lg');
      var legendStep = entries.length > 1 ? Math.min(18, 240 / (entries.length - 1)) : 0;
      Array.prototype.forEach.call(entries, function (node, index) {
        if (index > 40) return;
        node.animate([
          { opacity: 0, transform: 'translateY(3px)' },
          { opacity: 1, transform: 'none' }
        ], {
          duration: 260, delay: Math.round(index * legendStep),
          easing: 'cubic-bezier(.22, 1, .36, 1)', fill: 'backwards'
        });
      });
    }
    shownLegendKey = legendKey;
    appendEvidenceLegend();
    // More than LEGEND_LONG groups: the legend shows the first three and
    // "Show more"; open, every group (a very long list scrolls) and "Show less".
    if (g.levels.length > LEGEND_LONG) {
      L.classList.add('cv-legend-long');
      L.classList.toggle('cv-legend-open', legendOpen);
      var more = document.createElement('button');
      more.type = 'button';
      more.className = 'cv-legend-more';
      more.textContent = legendOpen ? 'Show less' : 'Show more';
      more.title = legendOpen ? 'Show the first three groups'
        : 'Show all ' + g.levels.length + ' groups';
      more.setAttribute('aria-expanded', legendOpen ? 'true' : 'false');
      more.onclick = function (event) {
        event.stopPropagation();
        legendOpen = !legendOpen;
        renderLegend();
        _layoutKey = null; resizeAll();
      };
      L.appendChild(more);
    }
  }
  var LEGEND_LONG = 30, legendOpen = false, shownLegendKey = null;

  // ---- hover tooltip -------------------------------------------------------
  // Three depths, and each is reached deliberately from the one before:
  //
  //   hover   what the cell IS under the current colouring -- a glance, so it
  //           stays short. It follows the cursor and cannot be interacted with.
  //   pinned  after a click: the same, plus every registered grouping variable,
  //           and the two actions. It stops following the cursor, which is what
  //           makes those buttons reachable at all.
  //   card    everything, via Details.
  //
  // The hover used to carry the pinned set, which is a paragraph to read past
  // while moving the mouse and, on a data set with several grouping variables,
  // a tooltip taller than what it is pointing at.
  var HOVER_MAX_GROUPS = 6;
  // The group (trace) holding cell `i`, by binary search of its start offsets.
  function hoverGroupAt(offsets, i) {
    var lo = 0, hi = offsets.length - 1;
    while (lo + 1 < hi) {
      var mid = (lo + hi) >> 1;
      if (i < offsets[mid]) hi = mid; else lo = mid;
    }
    return lo;
  }
  function singleNestedValue(space, values, i) {
    if (!space || !space._hoverOffsets) return values && values[i];
    var lo = hoverGroupAt(space._hoverOffsets, i);
    var group = values && values[lo];
    return group && group[i - space._hoverOffsets[lo]];
  }
  function singleHoverEnabledAt(space, i) {
    var modes = space && space._hoverModes;
    if (space && space._hoverMask && !space._hoverMask[i]) return false;
    if (!space || !space._hoverOffsets || !Array.isArray(modes)) {
      return modes !== 'skip';
    }
    return modes[hoverGroupAt(space._hoverOffsets, i)] !== 'skip';
  }
  function singleHoverColumnValue(column, i, space) {
    var value = singleNestedValue(space, column.values, i);
    if (column.levels != null && value != null) {
      // JSON auto-unboxing can represent a one-level dictionary as a string.
      var levels = Array.isArray(column.levels) ? column.levels : [column.levels];
      value = levels[Number(value)];
    }
    if (value == null || (typeof value === 'number' && !isFinite(value))) {
      return 'NA';
    }
    if (column.format === 'integer') {
      var number = Number(value);
      return isFinite(number) ? Math.round(number).toLocaleString('en-US') : 'NA';
    }
    if (column.format === 'fixed') {
      var fixed = Number(value);
      return isFinite(fixed) ? fixed.toFixed(Number(column.digits) || 0) : 'NA';
    }
    return String(value);
  }
  function hoverHtml(i, pinned, panel) {
    var actions = pinned ? '<div class="cv-tip-act">' +
      '<button type="button" class="cv-tip-btn cv-tip-details">Details</button>' +
      '<button type="button" class="cv-tip-btn cv-tip-close" aria-label="Close">Close</button></div>' : '';
    if (singleActive && singleActive !== 'hla_motif_network') {
      var view = singleView(singleActive), mode = panelColorMode(panel);
      var lines = [];
      var cell = Array.isArray(D && D.cells) && D.cells[i];
      lines.push(cell ? 'Cell: ' + cell : 'Cell identifier available in Details');
      // The dictionary already present on the client for this view IS the
      // tooltip's content: pinning adds the Details/Close actions, it must not
      // decide whether the columns are shown. Nothing is requested here.
      var space = panel && spaceById[panel.spaceId] || spaceById[singleSpaceIds[0]];
      var awaiting = !!(view && view.hover && view.hover.pending);
      var columns = space && space._hoverColumns;
      if (!awaiting && Array.isArray(columns) && columns.length) {
        columns.slice(0, HOVER_MAX_GROUPS).forEach(function (column) {
          var line = column.label + ': ' + singleHoverColumnValue(column, i, space);
          if (lines.indexOf(line) < 0) lines.push(line);
        });
        return '<div class="cv-tip-row">' + esc(lines.join('\n')).replace(/\n/g, '<br>') + '</div>' + actions;
      }
      // Without a dictionary, summarise what the client already knows: the
      // active level and the continuous variable in play.
      var category = catOf(mode), field = fieldOf(panel);
      if (category && category.values) {
        var level = category.levels[category.values[i]];
        lines.push(((view && view.meta && view.meta.color_variable) || groupLabel(mode)) +
          ': ' + (level == null ? 'NA' : level));
      }
      if (field) {
        var number = fieldValue(field, i);
        if (number != null) lines.push(field.label + ': ' + fmtVal(number));
      }
      return '<div class="cv-tip-row">' + esc(lines.join('\n')).replace(/\n/g, '<br>') + '</div>' + actions;
    }
    if (singleActive) {
      var singleSpace = spaceById[singleSpaceIds[0]];
      var activeSingleView = singleView(singleActive);
      if (activeSingleView && activeSingleView.hover && activeSingleView.hover.pending) {
        var basic = ['Cell: ' + cellLabel(i)];
        var group = catOf(colorBy), value = fieldOf();
        if (group) {
          var level = group.levels[group.values[i]];
          basic.push(activeSingleView.meta.color_variable + ': ' + (level == null ? 'NA' : level));
        }
        if (value && value.v) {
          var numeric = fieldValue(value, i);
          basic.push(value.label + ': ' + (numeric == null ? 'NA' : fmtVal(numeric)));
        }
        basic.push('Additional metadata loading…');
        return '<div class="cv-tip-row">' +
          esc(basic.join('\n')).replace(/\n/g, '<br>') + '</div>';
      }
        var columns = singleSpace && singleSpace._hoverColumns;
        if (Array.isArray(columns) && columns.length) {
          var lines = ['Cell: ' + cellLabel(i)];
          columns.forEach(function (column) {
            var value = singleHoverColumnValue(column, i, singleSpace);
            if (value !== '') lines.push(column.label + ': ' + value);
          });
        return '<div class="cv-tip-row">' +
          esc(lines.join('\n')).replace(/\n/g, '<br>') + '</div>';
      }
      var raw = singleSpace && singleNestedValue(singleSpace, singleSpace._hover, i);
      var codedGroup = !raw && activeSingleView && activeSingleView.data &&
        activeSingleView.data.group_code != null && catOf(colorBy);
      if (codedGroup) {
        // Coded frames carry no per-cell text: name the cell and its colour level.
        var codedLevel = codedGroup.levels[codedGroup.values[i]];
        raw = 'Cell: ' + cellLabel(i) + '\n' + activeSingleView.meta.color_variable +
          ': ' + (codedLevel == null ? 'NA' : codedLevel);
      }
      var text = String(raw || cellLabel(i))
        .replace(/<br\s*\/?>/gi, '\n').replace(/<[^>]*>/g, '');
      return '<div class="cv-tip-row">' + esc(text).replace(/\n/g, '<br>') + '</div>';
    }
    var rows = [];
    var g = catOf(panelColorMode(panel));
    // headline = the active categorical level, else the barcode
    var head = g ? g.levels[g.values[i]] : cellLabel(i);
    var h = '<div class="cv-tip-row"><b>' + esc(head) + '</b></div>';
    if (g) rows.push(['Cell', cellLabel(i)]);
    // the continuous variable in play, at its true value
    var fld = fieldOf(panel);
    if (fld) rows.push([fld.label, fmtVal(fieldValue(fld, i))]);
    if (colorBy === GENE_MODE && D.gene) {
      rows.push([D.gene.gene, fmtVal(D.gene.v[i] / 255 * D.gene.max)]);
    }
    if (pinned) {
      // every grouping variable, as the Projection tab does (capped so a data
      // set with many registered groups cannot outgrow the panel)
      var gn = D.groups ? Object.keys(D.groups) : [];
      gn.slice(0, HOVER_MAX_GROUPS).forEach(function (k) {
        if (k === colorBy) return;
        var gg = D.groups[k];
        // Pinned summaries show available groups without loading deferred columns.
        // The Details action already requests the complete metadata row on demand.
        if (!gg || gg.values == null) return;
        rows.push([groupLabel(k), gg.levels[gg.values[i]]]);
      });
    }
    rows.forEach(function (r) {
      if (r[1] == null || r[1] === '') return;
      h += '<div class="cv-tip-row"><span class="cv-tip-k">' + esc(r[0]) +
        ':</span> ' + esc(r[1]) + '</div>';
    });
    if (pinned) {
      // The way to the full record, offered rather than imposed. Clicking a cell
      // used to throw a large card over the middle of the workspace -- a lot of
      // screen for a question the user may not have asked, landing on top of the
      // panels at the moment a Trekker user was clicking nuclei to read their
      // niche. Close dismisses this tooltip and nothing else: the pick it came
      // from stays, because the niche readout is what the click was for.
      h += actions;
    }
    return h;
  }
  // ---- single-cell detail card ---------------------------------------------
  // Clicking a cell promotes the hover tooltip into a card parked in the middle
  // of the panel grid: the same facts plus everything the tooltip has to cut
  // (the full CDR3, every meta column, the cell's coordinates in each space),
  // held still so it can be read and copied.
  //
  // The card opens with what the client already has and asks the server for the
  // complete meta row in parallel — the bundle carries categorical levels and
  // quantised numerics, not the original values, and a cell's meta row is
  // exactly the kind of thing worth being exact about.
  var cardCell = null;          // cell index the card is showing, or null
  var cardMeta = null;          // { cell, rows } from the server, when it lands
  var cardRequest = null, cardRequestSerial = 0;

  function requestCardMetadata() {
    if (!cardOpen() || !D || (cardRequest && cardRequest.sent)) return;
    var cell = Array.isArray(D.cells) && D.cells[cardCell];
    if (cell == null) { requestSingleAux(); return; }
    var request = cardRequest = {
      request_id: ++cardRequestSerial, cell: String(cell), client_index: cardCell,
      view_id: singleActive || 'linked', dataset_context: D.dataset_context, sent: true
    };
    Shiny.setInputValue('coordviews_cell_detail', request, { priority: 'event' });
  }

  function receiveCardMetadata(message) {
    if (!D || !cardOpen() || !cardRequest || !message || !datasetMessageFresh(message) ||
        !sameDatasetContext(message.dataset_context, D.dataset_context) ||
        message.request_id !== cardRequest.request_id || message.view_id !== (singleActive || 'linked') ||
        message.cell !== cardRequest.cell || Number(message.client_index) !== cardCell) return;
    cardMeta = { index: cardCell, cell: message.cell, rows: message.rows || [], error: message.error };
    renderCard();
  }

  function cardOpen() { return cardCell != null; }

  function cardCoordRows() {
    var rows = [];
    orderedSpaces().forEach(function (id) {
      var sp = spaceById[id];
      if (!sp) return;
      // Sections share their position arrays: a cell of another section has
      // a position in them but none in this one.
      var held = !sp._cells || sortedIndexOf(sp._cells, cardCell) >= 0;
      var x = held ? sp.x[cardCell] : NaN, y = held ? sp.y[cardCell] : NaN;
      rows.push([sp.label, (x == null || isNaN(x)) ? 'not positioned'
        : (fmtVal(x) + ',  ' + fmtVal(y))]);
    });
    return rows;
  }

  // What Trekker knows about THIS nucleus's position. Empty for a data set that
  // carries none, so the card gains a section only where there is one to gain.
  //
  // The physical fields are read out of the same list the colour picker offers,
  // which is what keeps this honest: whatever Trekker exported -- bead noise,
  // spatial-barcode counts, purity -- appears here without this code being told
  // its name, and cannot disagree with what colouring by it would show.
  function trekkerCellRows(i) {
    var rows = [];
    if (!D || !D.trekker) return rows;
    var tk = D.trekker;
    // Trekker's own physical fields FIRST, and they already include
    // position_confidence -- it is one of the colourings. Adding a row from
    // D.trekker.conf as well printed that number twice under two names. `conf`
    // is still what the dissolve slider indexes; it is just not a separate fact.
    Object.keys(D.fields || {}).forEach(function (k) {
      if (k.indexOf('meta:') === 0) return;   // a meta column, not Trekker's own
      var f = D.fields[k];
      var v = fieldValue(f, i);
      if (v == null) return;
      rows.push([f.label || k, fmtVal(v)]);
    });
    // ... then the rest of what was recorded about the placement, named and
    // formatted as the dedicated Trekker page names it, so a reader moving
    // between the two is reading the same quantities.
    var pct = function (v) {
      return (v == null || isNaN(v)) ? null : Math.round(v * 100) + '%';
    };
    if (tk.conf_noise) {
      var noise = pct(tk.conf_noise[i]);
      if (noise != null) rows.push(['bead noise', noise]);
    }
    if (tk.conf_sb && tk.conf_sb[i] != null && !isNaN(tk.conf_sb[i])) {
      rows.push(['spatial barcodes', fmt(tk.conf_sb[i])]);
    }
    if (tk.evidence) {
      rows.push(['positioning evidence',
        tk.evidence[i] === 1 ? 'recorded' : 'none']);
    }
    return rows;
  }

  function kvHtml(rows) {
    if (!rows.length) return '';
    return '<div class="cv-card-kv">' + rows.map(function (r) {
      return '<div class="cv-card-k">' + esc(r[0]) + '</div>' +
        '<div class="cv-card-v">' + esc(r[1]) + '</div>';
    }).join('') + '</div>';
  }

  function renderCard() {
    if (cardCell == null || !D) return;
    var i = cardCell;
    var g = catOf(colorBy);
    var t = $('cv-card-title'), b = $('cv-card-bc'), body = $('cv-card-body');
    var it = $('cv-tk-cell-title'), ib = $('cv-tk-cell-bc');
    var inspectorBody = $('cv-tk-cell-body');
    var barcode = cardMeta && cardMeta.index === i ? cardMeta.cell : cellLabel(i);
    if (t) t.textContent = g ? g.levels[g.values[i]] : 'Cell';
    if (b) b.textContent = barcode;
    if (it) it.textContent = g ? g.levels[g.values[i]] : 'Cell';
    if (ib) ib.textContent = barcode;
    if (!body && !inspectorBody) return;
    var html = '';
    var inspectorSections = [];
    var inspectorClass = {
      position: 'cv-tk-cell-block--position',
      positioning: 'cv-tk-cell-block--positioning',
      evidence: 'cv-tk-cell-block--evidence',
      metadata: 'cv-tk-cell-block--metadata',
      clonotype: 'cv-tk-cell-block--clonotype'
    };
    var addSection = function (key, label, content) {
      html += '<div class="cv-card-sec">' + esc(label) + '</div>' + content;
      inspectorSections.push(
        '<section class="cv-tk-cell-block ' + inspectorClass[key] + '">' +
        '<div class="cv-card-sec">' + esc(label) + '</div>' + content +
        '</section>'
      );
    };
    // clonotype, in full — the tooltip can only ever show a prefix of this
    if (D.clone && D.clone.id[i] >= 0) {
      var ci = D.clone.id[i];
      requestCloneDetails([ci]);
      addSection('clonotype', 'Clonotype',
        '<div class="cv-card-seq">' + esc(D.clone.label[ci] || 'Loading…') + '</div>' +
        '<div class="cv-card-sub">' + fmt(D.clone.size[ci]) +
        ' cells in this clone</div>');
    }
    addSection('position', 'Position', kvHtml(cardCoordRows()));
    // Trekker: how much to trust where this nucleus was put. A physical position
    // is an inference, not a measurement, and the card is where a reader decides
    // whether to believe the one they just clicked -- otherwise the only way to
    // ask was to colour the whole map by confidence and squint at one dot.
    // Everything here is already in the bundle: the per-cell confidence, the
    // evidence flag, and Trekker's own physical fields, which are offered as
    // colourings and therefore carry a value for every cell.
    var tkRows = trekkerCellRows(i);
    if (tkRows.length) {
      addSection('positioning', 'Positioning', kvHtml(tkRows));
    }
    var evidenceImg = D.trekker && D.trekker.evidence_img &&
      D.trekker.evidence_img[i];
    if (evidenceImg && /^data:image\//.test(evidenceImg)) {
      addSection('evidence', 'Positioning evidence',
        '<button type="button" class="cv-evidence-thumb" ' +
        'data-cell="' + esc(cellLabel(i)) + '" aria-label="Enlarge positioning evidence">' +
        '<img src="' + esc(evidenceImg) + '" alt="Positioning evidence for ' +
        esc(cellLabel(i)) + '"></button>' +
        '<div class="cv-card-sub">Why this nucleus was placed here. Click to enlarge.</div>');
    } else if (D.trekker && D.trekker.evidence_deferred &&
        D.trekker.evidence && D.trekker.evidence[i] === 1) {
      requestDeferredAsset('trekker-evidence:' + i);
      addSection('evidence', 'Positioning evidence',
        '<div class="cv-card-skel"><span></span><span></span></div>');
    }
    // the full meta row, or a placeholder until the server answers
    var metaHtml = '';
    if (cardMeta && cardMeta.index === i && cardMeta.rows) {
      metaHtml = cardMeta.error ? '<div class="cv-card-sub">' + esc(cardMeta.error) + '</div>' :
        kvHtml(cardMeta.rows.map(function (r) { return [r.k, r.v]; }));
    } else {
      metaHtml = '<div class="cv-card-skel"><span></span><span></span><span></span></div>';
    }
    addSection('metadata', 'Meta data', metaHtml);
    if (body) body.innerHTML = html;
    if (inspectorBody) inspectorBody.innerHTML = inspectorSections.join('');
    var empty = $('cv-tk-cell-empty'), content = $('cv-tk-cell-content');
    if (empty) empty.style.display = 'none';
    if (content) content.style.display = '';
    // The meta row arriving makes the card taller, so where it was centred is no
    // longer the centre. Re-centre (left/top are transitioned, so it glides).
    if (cardOpen() && $('cv-card').classList.contains('is-open')) centreCard();
  }

  // Centre the card on the VISIBLE part of the panel grid, and keep it inside
  // the grid's bounds. Centring on the whole grid is wrong whenever the grid is
  // taller than the window — the card then opens below the fold, which on a
  // small screen looks exactly like nothing happened. Clamped as well, so a
  // short grid cannot push it out the other side.
  function centreCard() {
    var card = $('cv-card'), host = document.querySelector('.cv-panes');
    if (!card || !host) return;
    var hr = host.getBoundingClientRect();
    var vw = window.innerWidth, vh = window.innerHeight;
    var l = Math.max(hr.left, 0), rgt = Math.min(hr.right, vw);
    var t = Math.max(hr.top, 0), b = Math.min(hr.bottom, vh);
    // no overlap with the viewport at all → fall back to the grid's own centre
    if (rgt <= l || b <= t) { l = hr.left; rgt = hr.right; t = hr.top; b = hr.bottom; }
    var m = 10;
    // Cap the height to the band that is actually visible BEFORE measuring. The
    // stylesheet can only cap against the grid and the viewport as wholes, which
    // says nothing about how much of the grid is on screen — and when the grid
    // starts near the bottom of the window, there is no position that fits a
    // card sized against either. Capping first means a fit always exists; the
    // body scrolls instead.
    card.style.maxHeight = Math.max(200, Math.min(560, (b - t) - 2 * m)) + 'px';
    var cw = card.offsetWidth, ch = card.offsetHeight;
    // Clamped against BOTH boxes: inside the grid it belongs to, and on screen.
    // The grid alone is not enough — it can extend well past the bottom of the
    // window, and a card merely "inside the grid" can still be off screen.
    var clamp = function (v, lo, hi) {
      return hi < lo ? lo : Math.max(lo, Math.min(v, hi));
    };
    var x = clamp((l + rgt) / 2 - hr.left - cw / 2,
      Math.max(m, m - hr.left),
      Math.min(hr.width - cw - m, vw - cw - m - hr.left));
    var y = clamp((t + b) / 2 - hr.top - ch / 2,
      Math.max(m, m - hr.top),
      Math.min(hr.height - ch - m, vh - ch - m - hr.top));
    card.style.left = Math.round(x) + 'px';
    card.style.top = Math.round(y) + 'px';
  }

  // Fly in FROM the clicked point: the card is placed and measured where it will
  // land, then offset back onto the point and released, so it travels under its
  // own transform. Position and scale only — no layout is touched mid-flight.
  function cardFlyFrom(p, i) {
    var card = $('cv-card'), host = document.querySelector('.cv-panes');
    if (!card || !host) return;
    card.classList.add('is-open');
    card.classList.remove('is-in');
    centreCard();                       // land it before measuring the landing
    var cr = card.getBoundingClientRect();
    var from = null;
    if (p && p.ok && p.canvas) {
      var canv = p.canvas.getBoundingClientRect();
      from = {
        x: canv.left + pointScreenX(p, i),
        y: canv.top + pointScreenY(p, i)
      };
    }
    // The start state must be written with transitions OFF. Left on, the browser
    // coalesces "jump to the point" and "go back to centre" into a single
    // no-op change and the card simply appears, already landed.
    card.style.transition = 'none';
    if (from) {
      var dx = from.x - (cr.left + cr.width / 2);
      var dy = from.y - (cr.top + cr.height / 2);
      card.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.28)';
    } else {
      card.style.transform = 'scale(.9)';
    }
    void card.offsetWidth;        // commit the start state
    card.style.transition = '';   // hand the transition back to the stylesheet
    card.style.transform = '';
    card.classList.add('is-in');
  }

  function openCard(p, i) {
    cardCell = i;
    cardRequest = null;
    if (!cardMeta || cardMeta.index !== i) cardMeta = null;
    renderCard();
    if (D && D.trekker) {
      // Trekker shows the cell in its insights inspector, not a floating card.
      openTrekkerInsights('cell');
    } else {
      // The tooltip has just been promoted into the card — leaving it up would
      // show the same cell twice, once truncated. It returns on the next hover.
      unpinTip();
      cardFlyFrom(p, i);
    }
    // ask for the exact meta row; the card is already on screen either way
    requestCardMetadata();
  }

  function closeCard() {
    var card = $('cv-card');
    cardCell = null;
    cardRequest = null;
    var empty = $('cv-tk-cell-empty'), content = $('cv-tk-cell-content');
    if (empty) empty.style.display = '';
    if (content) content.style.display = 'none';
    if (!card || !card.classList.contains('is-open')) return;
    card.classList.remove('is-in');
    // let the fade finish before it leaves the flow
    setTimeout(function () {
      if (cardCell == null) { card.classList.remove('is-open'); card.style.transform = ''; }
    }, 220);
  }

  // Place a panel's tooltip beside cell `i`: above-right, flipping to the other
  // side of either axis when that would overflow, then clamped into the canvas
  // on both. Flipping alone is not enough: near a corner the flipped position
  // can overflow the OTHER edge, which is how a tooltip ends up half outside the
  // panel with its labels cut off — leaving the values on screen with nothing to
  // say what they are.
  function placeTip(p, tip, i) {
    var tw = tip.offsetWidth, th = tip.offsetHeight, m = 4;
    var px = pointScreenX(p, i), py = pointScreenY(p, i);
    var tx = px + 14, ty = py - th - 10;
    if (tx + tw > p.W - m) tx = px - tw - 14;   // flip left
    if (ty < m) ty = py + 14;                   // flip below
    tx = Math.max(m, Math.min(tx, p.W - tw - m));
    ty = Math.max(m, Math.min(ty, p.H - th - m));
    tip.style.left = tx + 'px'; tip.style.top = ty + 'px';
  }

  // Pin a panel's tooltip to a cell: it stops following the cursor, gains the
  // grouping variables and the two actions, and stays until closed. This is what
  // makes the buttons usable -- a tooltip that tracks the pointer moves out from
  // under any attempt to click it.
  function pinTip(p, i) {
    var tip = $(p.tipId); if (!tip) return;
    pinnedTip = { panel: p, cell: i };
    tip.classList.add('cv-tip-pinned');
    tip.innerHTML = hoverHtml(i, true, p);
    var detailHandled = false;
    var runDetails = function (e) {
      e.preventDefault(); e.stopPropagation();
      if (detailHandled) return;
      detailHandled = true;
      openCard(p, i);
    };
    var details = tip.querySelector('.cv-tip-details');
    if (details) {
      details.addEventListener('pointerdown', runDetails);
      details.addEventListener('click', runDetails);
    }
    var closeHandled = false;
    var runClose = function (e) {
      e.preventDefault(); e.stopPropagation();
      if (closeHandled) return;
      closeHandled = true;
      unpinTip();
    };
    var close = tip.querySelector('.cv-tip-close');
    if (close) {
      close.addEventListener('pointerdown', runClose);
      close.addEventListener('click', runClose);
    }
    tip.style.opacity = 1;
    placeTip(p, tip, i);
  }
  function unpinTip() {
    var p = pinnedTip.panel;
    pinnedTip = { panel: null, cell: null };
    if (!p) return;
    var tip = $(p.tipId); if (!tip) return;
    tip.classList.remove('cv-tip-pinned');
    tip.style.opacity = 0;
  }
  // Keep a pinned tooltip on its cell through pans, zooms and rotations, and
  // take it away when that cell leaves the panel — a tooltip clamped to an edge,
  // pointing at nothing, is worse than none.
  function repositionPinned(p) {
    if (pinnedTip.panel !== p) return;
    var i = pinnedTip.cell, tip = $(p.tipId);
    if (!tip) return;
    var x = pointScreenX(p, i), y = pointScreenY(p, i);
    if (x == null || isNaN(x) || x < 0 || y < 0 || x > p.W || y > p.H) {
      tip.style.opacity = 0;
      return;
    }
    tip.style.opacity = 1;
    placeTip(p, tip, i);
  }

  // Mark the hovered cell everywhere. The rings have their own lightweight
  // canvas, so a change never redraws clouds or trajectory underlays.
  function setHoverCell(i) {
    if (hoverCell === i) return;
    hoverCell = i;
    drawHoverAll();
  }

  function interactionIsStatic() {
    return singleActive ? singleInteractionIsStatic() : false;
  }

  function syncLinkedHoverDefault(dataChanged) {
    // This is a user preference, not a dataset display default. The control is
    // a dropdown of "on" / "off" (a switch in older layouts).
    var control = $('cv-hover');
    if (!control) return;
    if (control.type === 'checkbox') { control.checked = linkedHoverOn; return; }
    var value = linkedHoverOn ? 'on' : 'off';
    if (control.selectize) {
      if (control.selectize.getValue() !== value) control.selectize.setValue(value, true);
    } else if (control.value !== value) {
      control.value = value;
    }
  }
  function linkedHoverChosen(control) {
    if (control.type === 'checkbox') return !!control.checked;
    var value = String(control.value);
    return value !== 'off' && value !== 'false';
  }

  function setLinkedHover(enabled) {
    linkedHoverOn = !!enabled;
    syncLinkedHoverDefault(false);
    setHoverCell(null);
    panels.forEach(refreshPanelHover);
  }

  function setCellTooltips(enabled) {
    cellTooltipsOn = !!enabled;
    var control = $('hover_info_in_projections_checkbox');
    if (control) control.checked = cellTooltipsOn;
    panels.forEach(function (panel) {
      var tip = $(panel.tipId);
      if (!cellTooltipsOn && pinnedTip.panel !== panel && tip) {
        tip.style.opacity = 0;
      }
    });
    setHoverCell(null);
    panels.forEach(refreshPanelHover);
  }

  function syncLinkedBackgroundsDefault(dataChanged) {
    if (dataChanged) linkedBackgroundsOn = true;
    var control = $('cv-backgrounds');
    if (control) control.checked = linkedBackgroundsOn;
  }

  function setLinkedBackgrounds(enabled) {
    linkedBackgroundsOn = !!enabled;
    syncLinkedBackgroundsDefault(false);
    if (!singleActive) {
      panels.forEach(function (panel) { panel.miniBg = null; });
      renderImagePicker();
      drawAll();
      viewOperation('linked', linkedBackgroundsOn
        ? 'Background images shown' : 'Background images hidden');
    }
  }

  function refreshPanelHover(p) {
    var tip = $(p.tipId);
    if (!p.hoverPointer) {
      if (tip && pinnedTip.panel !== p) tip.style.opacity = 0;
      return;
    }
    if (interactionIsStatic()) return;
    // Point tooltips, including HLA motif nodes, share the global preference.
    // Cross-view highlighting remains independent of tooltip text.
    var showText = cellTooltipsOn;
    var crossHighlight = !singleActive && linkedHoverOn;
    if (!showText && !crossHighlight) {
      if (tip && pinnedTip.panel !== p) tip.style.opacity = 0;
      setHoverCell(null); return;
    }
    var space = singleActive && spaceById[p.spaceId];
    if (singleActive === 'hla_motif_network' && space && space._hoverEnabled === false) {
      tip.style.opacity = 0; setHoverCell(null); return;
    }
    var r = p.canvas.getBoundingClientRect();
    var mx = p.hoverPointer.x - r.left, my = p.hoverPointer.y - r.top;
    // A pinned tooltip owns this panel's tooltip element until it is closed —
    // but the cross-panel mark still follows the cursor.
    var own = pinnedTip.panel !== p;
    if (p.drag || p.panning || p.orbiting) {
      if (own) tip.style.opacity = 0;
      setHoverCell(null);
      return;
    }
    var i = nearest(p, mx, my);
    if (i < 0 || (singleActive === 'hla_motif_network' && space && !singleHoverEnabledAt(space, i))) {
      if (own) tip.style.opacity = 0;
      setHoverCell(null);
      return;
    }
    // These views paint with indices before stable IDs are needed. A real point
    // hover must request them, and requestAux() deduplicates while one is in
    // flight, so sweeping the pointer across the cloud asks once.
    requestSingleAux();
    if (hoverPanel !== p) { hoverPanel = p; drawHoverAll(); }
    setHoverCell(i);
    if (!own) return;
    if (!showText) { tip.style.opacity = 0; return; }
    tip.innerHTML = hoverHtml(i, false, p); tip.style.opacity = 1;
    placeTip(p, tip, i);
  }

  function wireHover(p) {
    var tip = $(p.tipId);
    p.canvas.addEventListener('mousemove', function (e) {
      p.hoverPointer = { x: e.clientX, y: e.clientY };
      refreshPanelHover(p);
    });
    p.canvas.addEventListener('mouseleave', function () {
      p.hoverPointer = null;
      hoverPanel = null;
      setHoverCell(null);
      if (pinnedTip.panel === p) return;
      tip.style.opacity = 0;
    });
  }

  // ---- brush + pick --------------------------------------------------------
  function pickCell(p, index) {
    requestSingleAux();
    pick = index >= 0 && index !== pick ? index : null;
    closeCard(); unpinTip();
    if (pick != null) pinTip(p, pick);
    // Picking still drives Trekker's niche readout. Full metadata is opened
    // deliberately through Details, as on the other cell views.
    rebuildNiche(); updateSelActions(); renderSelbar(); drawAll();
    if (!sel) renderReadout();
  }

  function clearTransientHover() {
    hoverPanel = null;
    setHoverCell(null);
    panels.forEach(function (panel) {
      panel.hoverPointer = null;
      var tip = $(panel.tipId);
      if (tip && pinnedTip.panel !== panel) tip.style.opacity = 0;
    });
  }

  function wireBrush(p) {
    var brushTarget = p.pane || p.canvas;
    var pos = function (e) {
      var r = p.canvas.getBoundingClientRect();
      return [e.clientX - r.left, e.clientY - r.top];
    };
    // Drags run on pointer events, so a mouse, a pen and a finger share one
    // path. One pointer owns a gesture at a time (`p.pointerId`). A second
    // finger is the page's pinch-zoom (the canvas allows it through
    // `touch-action: pinch-zoom`), so it drops the gesture rather than joining
    // it, and so does `pointercancel`. A finger wobbles more than a mouse: a
    // touch only counts as moved past TAP_SLOP, so a tap still picks one cell.
    var TAP_SLOP = 8;
    var gestureActive = function () { return p.drag || p.panning || p.orbiting; };
    var abortGesture = function () {
      if (!gestureActive()) return;
      if (dragFrame) { cancelAnimationFrame(dragFrame); dragFrame = 0; }
      dragProjects = false;
      var moved = p.moved, from = p.gestureFrom || {};
      var orbited = p.orbiting, panned = p.panning;
      p.drag = false; p.panning = false; p.orbiting = false;
      p.moved = false; p.pointerId = null; p.lasso = null;
      p.canvas.classList.remove('cv-grabbing');
      if (!moved) { drawHoverOverlay(p); return; }
      // Nothing was committed: put the view back as it was.
      if (orbited) { p.rot = from.rot; p.miniBg = null; project(p); drawAll(); }
      else if (panned) { p.view = from.view; project(p); drawPanel(p); syncGridView(p); }
      else drawHoverOverlay(p);
    };
    brushTarget.addEventListener('pointerdown', function (e) {
      if (!e.isPrimary) {
        if (e.pointerType === 'touch') { p.tap = null; abortGesture(); }
        return;
      }
      if (interactionIsStatic() || isFocusThumbnail(p)) return;
      if (e.target.closest && e.target.closest('button, select, input, a, .cv-tip')) return;
      clearTransientHover();
      // Until a tool is chosen a finger scrolls the page (the canvas leaves it
      // to the browser): a tap still picks the cell under it, and a swipe, which
      // the browser takes over with pointercancel, picks nothing.
      if (e.pointerType === 'touch' && !touchDrag) {
        p.tap = { id: e.pointerId, x: e.clientX, y: e.clientY };
        return;
      }
      requestSingleAux();
      // A rotatable panel NAVIGATES; it does not select. Selection here is done
      // on screen coordinates, and once the cloud has depth those stop being a
      // faithful key to it: cells at different depths overlap on screen, so a
      // lasso would take in cells the user cannot see it taking in, and the set
      // it produced would change with the viewing angle. That is a selection
      // nobody can check. Selecting happens on a flat panel and highlights here.
      //
      // Hiding the box/lasso buttons is NOT enough on its own: selectMode is
      // shared by every panel, so a lasso chosen on a flat panel would still
      // arm a drag on this one. The mode is therefore overridden at the event,
      // and a drag that would have selected orbits instead — the gesture stays
      // useful rather than dying silently.
      var dragKind = CBGeom.dragKind(
        selectMode,
        panelIs3D(p),
        e.button,
        e.shiftKey
      );
      // A new press starts over, whatever a lost release left behind.
      abortGesture();
      p.pointerId = e.pointerId; p.pointerType = e.pointerType;
      p.gestureFrom = { view: p.view, rot: p.rot };
      if (dragKind === 'orbit') {
        p.orbiting = true; p.orbitFrom = pos(e);
        p.moved = false;
        p.orbitBase = p.rot ? { rx: p.rot.rx, ry: p.rot.ry } : { rx: 0, ry: 0 };
        p.canvas.classList.add('cv-grabbing');
        return;
      }
      // Pan: the toolbar's hand mode, or middle-drag / shift-drag from any mode
      // (the shortcut plotly users reach for without switching tools). Orbit
      // mode lands here too when the panel is FLAT — there is nothing to turn,
      // and panning is the nearest useful reading of the same drag.
      if (dragKind === 'pan') {
        p.panning = true; p.panFrom = pos(e);
        p.moved = false;
        p.panView = p.view
          ? { cx: p.view.cx, cy: p.view.cy, span: p.view.span }
          : { cx: 0.5, cy: 0.5, span: 1 };
        p.canvas.classList.add('cv-grabbing');
        return;
      }
      // The committed outline stays until this brush selects (it replaces every
      // panel's) or comes up empty (the selection goes); a click keeps it.
      p.drag = true; p.moved = false; p.start = pos(e); p.lasso = [p.start];
    });
    // The compatibility mouse events follow `pointerdown` for a mouse; keep a
    // pan or orbit drag from selecting the page's text.
    brushTarget.addEventListener('mousedown', function (e) {
      if (p.orbiting || p.panning) e.preventDefault();
    });
    // A drag updates its state on every pointermove but draws at most once per
    // frame; the release takes over (and drops) a frame still waiting.
    var dragFrame = 0, dragProjects = false;
    var drawDragFrame = function (projects) {
      dragProjects = dragProjects || projects;
      if (dragFrame) return;
      dragFrame = requestAnimationFrame(function () {
        dragFrame = 0;
        var projects = dragProjects; dragProjects = false;
        // A data set switch ends the drag before the frame comes.
        if (!p.panning && !p.orbiting && !p.drag) return;
        if (projects) project(p);
        // A lasso or box only moves its outline: redraw the interaction layer,
        // not the points. Pan and orbit move the points.
        if (p.panning || p.orbiting || !p.interactionCtx) draw(p);
        else drawHoverOverlay(p);
        if (p.panning) syncGridView(p);
      });
    };
    var settleDragFrame = function () {
      if (!dragFrame) return;
      cancelAnimationFrame(dragFrame); dragFrame = 0;
      if (dragProjects) { dragProjects = false; project(p); }
    };
    window.addEventListener('pointermove', function (e) {
      if (!gestureActive() || e.pointerId !== p.pointerId) return;
      if (p.pointerType === 'touch' && !p.moved) {
        var from = p.orbiting ? p.orbitFrom : p.panning ? p.panFrom : p.start;
        var at = pos(e);
        if (Math.hypot(at[0] - from[0], at[1] - from[1]) <= TAP_SLOP) return;
      }
      if (p.orbiting) {
        var oq = pos(e), RAD = 0.009;   // radians per pixel dragged
        if (Math.hypot(oq[0] - p.orbitFrom[0], oq[1] - p.orbitFrom[1]) > 4) p.moved = true;
        p.rot = {
          ry: p.orbitBase.ry + (oq[0] - p.orbitFrom[0]) * RAD,
          // Pitch stops short of ±90°: past vertical the cloud reads as
          // upside-down and the drag direction appears to invert.
          rx: Math.max(-1.4, Math.min(1.4,
            p.orbitBase.rx + (oq[1] - p.orbitFrom[1]) * RAD))
        };
        drawDragFrame(true);
        return;
      }
      if (p.panning) {
        var pq = pos(e), SX = p._SX || 1, SY = p._SY || 1, v = p.panView;
        if (Math.hypot(pq[0] - p.panFrom[0], pq[1] - p.panFrom[1]) > 4) p.moved = true;
        // screen delta -> view units; y is inverted (canvas y grows downward).
        // Clamped, so dragging on past the edge simply stops instead of sailing
        // off into blank canvas.
        p.view = clampView(p, CBGeom.panView(
          v,
          (pq[0] - p.panFrom[0]) / SX,
          (pq[1] - p.panFrom[1]) / SY
        ));
        drawDragFrame(true);
        return;
      }
      if (!p.drag) return;
      // A frame that lands mid-drag (a late section, a new colouring) clears
      // the outline under the pointer: the drag ends there.
      if (!p.lasso) { p.drag = false; p.moved = false; return; }
      var q = pos(e);
      if (selectMode === 'box') {
        // rectangle from the drag origin to the cursor; inPoly treats it as a
        // 4-point polygon, so the release selects as it does for a lasso.
        var a = p.start;
        if (Math.abs(q[0] - a[0]) + Math.abs(q[1] - a[1]) > 3) {
          p.lasso = [[a[0], a[1]], [q[0], a[1]], [q[0], q[1]], [a[0], q[1]]];
          p.moved = true; drawDragFrame(false);
        }
      } else {
        var last = p.lasso[p.lasso.length - 1];
        if (Math.abs(q[0] - last[0]) + Math.abs(q[1] - last[1]) > 3) {
          p.lasso.push(q); p.moved = true; drawDragFrame(false);
        }
      }
    });
    window.addEventListener('pointercancel', function (e) {
      if (p.tap && e.pointerId === p.tap.id) p.tap = null;
      if (gestureActive() && e.pointerId === p.pointerId) abortGesture();
    });
    // Zooming is a toolbar action only. Wheel-zoom made the panels hostile to
    // scroll past: a page scroll that happened to cross a panel silently rescaled
    // it instead, and on a trackpad the two gestures are the same one. The wheel
    // is therefore left to the page.
    window.addEventListener('pointerup', function (e) {
      if (p.tap && e.pointerId === p.tap.id) {
        var tap = p.tap; p.tap = null;
        if (Math.hypot(e.clientX - tap.x, e.clientY - tap.y) <= TAP_SLOP) {
          var tapAt = pos(e); pickCell(p, nearest(p, tapAt[0], tapAt[1]));
        }
        return;
      }
      if (!gestureActive() || e.pointerId !== p.pointerId) return;
      p.pointerId = null;
      settleDragFrame();
      if (p.orbiting) {
        p.orbiting = false;
        p.canvas.classList.remove('cv-grabbing');
        p.miniBg = null;    // the thumbnail is of the old angle
        drawAll();
        if (!p.moved) { var orbitPoint = pos(e); pickCell(p, nearest(p, orbitPoint[0], orbitPoint[1])); }
        return;
      }
      if (p.panning) {
        p.panning = false;
        p.canvas.classList.remove('cv-grabbing');
        drawPanel(p);   // only this panel's view moved
        if (!p.moved) { var panPoint = pos(e); pickCell(p, nearest(p, panPoint[0], panPoint[1])); }
        return;
      }
      if (!p.drag) return;
      p.drag = false;
      // A box or lasso drawn with a finger is a one-off: the page scrolls again.
      var drawnByFinger = p.pointerType === 'touch' && p.moved && isCompact();
      if (!D || !p.ok) { p.lasso = null; drawHoverOverlay(p); return; }  // not projected yet
      if (p.moved && p.lasso && p.lasso.length > 2) {
        ensureScreenProjection(p);
        var s = lassoHits(p, p.lasso);
        // A real lasso selection supersedes any prior single-cell pick — clear it
        // BEFORE setSelection so its drawAll() drops the stale orange pick ring
        // (that ring is not gated on `!sel`). An empty lasso keeps the pick.
        // a lasso is a different question from "tell me about this one cell"
        var brushed = s.size ? lassoToUnit(p, p.lasso) : null;
        clearLassos();
        if (s.size) {
          pick = null; unpinTip(); closeCard();
          p.lassoData = brushed; setSelection(s, p);
        } else { setSelection(null); }
      } else {
        var m = pos(e), k = nearest(p, m[0], m[1]);
        p.lasso = null;   // pickCell() draws every panel
        // A click PICKS -- it no longer opens the detail card. On a Trekker data
        // set picking a nucleus is how its niche is read, and having a card
        // covering the panels every time made that unusable. The card is opened
        // deliberately, from the tooltip's Details button.
        //
        // Clicking the picked cell again drops the pick, so the click that made
        // it is also the click that undoes it.
        pickCell(p, k);
      }
      // Both branches drew every panel (setSelection/pickCell), after
      // clearLassos() or the line above dropped the drag outline. An unchanged
      // selection draws nothing, so clear the dragged outline here as well.
      p.lasso = null;
      drawHoverOverlay(p);
      if (drawnByFinger) setTouchDrag(false);
    });
  }

  // ---- build panels from DOM ----------------------------------------------
  function panelKey(index) {
    return index < 26 ? String.fromCharCode(65 + index) : ('P' + (index + 1));
  }
  function ensurePanelSlots(count) {
    var host = document.querySelector('.coordviews-page .cv-panes');
    if (!host) return;
    var panes = host.querySelectorAll(':scope > .cv-pane');
    var source = panes[0];
    if (!source) return;
    for (var index = panes.length; index < count; index++) {
      var key = panelKey(index), low = key.toLowerCase();
      var clone = source.cloneNode(true);
      clone.className = 'cv-pane cv-hidden';
      clone.querySelectorAll('.cv-gpu-layer').forEach(function (canvas) {
        canvas.remove();
      });
      clone.querySelectorAll('[id]').forEach(function (el) {
        el.id = el.id.replace(/-a$/, '-' + low);
      });
      clone.querySelectorAll('[data-panel]').forEach(function (el) {
        el.dataset.panel = key;
      });
      var title = clone.querySelector('.cv-ptitle'); if (title) title.textContent = '—';
      var insertBefore = $('cv-card-pos');
      host.insertBefore(clone, insertBefore || null);
    }
  }

  // A panel shown as a thumbnail in the strip of an enlarged view: it takes no
  // hover, selection or zoom (coordviews.css), only a click that enlarges it.
  function isFocusThumbnail(p) {
    var pane = p && p.pane;
    return !!(focusPanel && pane && p.key !== focusPanel &&
      pane.classList.contains('cv-focus-context') &&
      pane.parentElement && pane.parentElement.classList.contains('cv-focus-grid'));
  }
  // Pane-level gestures: any press in a spatial pane makes its section the
  // active one; its title (click) or plot (double-click) focuses the panel.
  function wirePane(p) {
    p.pane.addEventListener('pointerdown', function () {
      if (isSpatialSpace(spaceById[p.spaceId])) activateSpatial(p.spaceId);
    });
    p.pane.addEventListener('click', function (e) {
      if (!p.spaceId) return;
      // With a panel enlarged, a thumbnail only leads to its panel: a click
      // anywhere on it enlarges it (its Enlarge button acts by itself).
      if (isFocusThumbnail(p)) {
        if (!e.target.closest('.cv-focus-btn')) setFocusPanel(p.key);
        return;
      }
      if (e.target.closest('.cv-ptitle') && canFocusPanel()) {
        setFocusPanel(p.key);
      }
    });
    p.pane.addEventListener('dblclick', function (e) {
      // The plot, not the toolbar and badges floating on it.
      if (!e.target.closest('.cv-canvas-wrap') || e.target.closest('button') ||
          !canFocusPanel() || !p.spaceId) return;
      e.preventDefault();
      setFocusPanel(p.key);
    });
  }

  // The canvas elements persist across dataset switches, so panel objects and
  // their event listeners are created EXACTLY ONCE. Re-wiring on every onData
  // would stack duplicate listeners whose stale closures fire on unprojected
  // panels. Subsequent onData calls reuse these objects; project() resets their
  // per-dataset arrays.
  function buildPanels() {
    var paneEls = document.querySelectorAll('.coordviews-page .cv-panes > .cv-pane');
    for (var index = panels.length; index < paneEls.length; index++) {
      var key = panelKey(index), low = key.toLowerCase();
      var cv = $('cv-cv-' + low); if (!cv) continue;
      var mini = $('cv-mini-' + low);
      var p = { key: key, canvas: cv, ctx: cv.getContext('2d'), tipId: 'cv-tip-' + low,
        // the canvas sits in .cv-canvas-wrap now, so the pane is two levels up
        pane: cv.closest('.cv-pane'), spaceId: null, W: 0, H: 0,
        sx: null, sy: null, ok: null, lasso: null, lassoData: null, drag: false, moved: false,
        view: null, mini: mini, mctx: null, miniBg: null, miniUnit: null,
        underlayCanvas: null, underlayCtx: null,
        interactionCanvas: null, interactionCtx: null,
        gpu: null, gpuCanvas: null, gpuData: null, gpuDataState: null,
        gpuTransformOnly: false, _gpuDisabled: false };
      prepareCanvasSemantics(p);
      // Interaction and minimap canvases allocate lazily on first hover/drag or
      // zoom (drawHoverOverlay() / drawMinimap()), keeping multi-section grids
      // down to a single 2D canvas per card until interacted with.
      panels.push(p);
      wireHover(p); wireBrush(p);
      if (p.pane) wirePane(p);
      if (resizeObserver && p.pane) resizeObserver.observe(p.pane);
    }
    // Re-project + redraw whenever the panes gain/lose size — critically, when
    // the tab flips from display:none to visible (0 -> real width).
    if (!resizeObserver) {
      // Next frame, not after a 30ms debounce: the observer fires before paint,
      // so a container that changed size (a collapsing sidebar) waits one frame
      // for its panes instead of three. Bursts still coalesce into one pass.
      resizeObserver = new ResizeObserver(function () {
        if (resizeObserverFrame) return;
        resizeObserverFrame = requestAnimationFrame(function () {
          resizeObserverFrame = 0;
          if (!D || focusAnimating) return;
          // The sidebar is sliding: follow it without drawing (glideFrame()).
          if (sidebarGlide) { glideFrame(); return; }
          resizeAll(true);
          reportWorkspaceReady();
        });
      });
      panels.forEach(function (p) {
        if (p.pane) resizeObserver.observe(p.pane);
      });
    }
    // Only flow chrome changes the available panel height. More is an overlay,
    // and observing it would make an innocuous settings click re-fit the grid.
    // The legend wraps as categories are added or the workspace narrows, so its
    // live height must participate in the same fit as the cohort status row.
    if (!resizeObserver._cvChromeObserved) {
      ['cv-workspace-guide', 'cv-selbar', 'cv-legend', 'cv-cbar'].forEach(function (id) {
        var el = $(id);
        if (el) resizeObserver.observe(el);
      });
      resizeObserver._cvChromeObserved = true;
    }
    // The pane container gains its final width only after a hidden workspace is
    // restored. Observe it directly so the grid recomputes at that width.
    if (!resizeObserver._cvPanesObserved) {
      var panesHost = document.querySelector('.coordviews-page .cv-panes');
      if (panesHost) resizeObserver.observe(panesHost);
      resizeObserver._cvPanesObserved = true;
    }
  }

  function canFocusPanel() {
    return !singleActive;
  }

  // Coordinate-source / QC / positioning / Moran's I detail for a Trekker data
  // set. The three depth views share one default-collapsed region beneath the
  // linked grid, rather than three old-page boxes or a hidden modal.
  var trekkerInsightCurrent = 'cell';
  var trekkerInsightTimer = null;
  var trekkerInsightFrame = null;

  function updateTrekkerInsightTabs(name) {
    var names = ['cell', 'qc', 'moran'];
    if (names.indexOf(name) < 0) name = 'cell';
    names.forEach(function (candidate) {
      var tab = $('cv-tk-tab-' + candidate);
      var active = candidate === name;
      if (tab) {
        tab.classList.toggle('is-active', active);
        tab.setAttribute('aria-selected', active ? 'true' : 'false');
      }
    });
    return name;
  }

  function trekkerScrollHost(region) {
    var node = region && region.parentElement;
    while (node && node !== document.body && node !== document.documentElement) {
      var style = window.getComputedStyle(node);
      if (/(auto|scroll|overlay)/.test(style.overflowY) &&
        node.scrollHeight > node.clientHeight) return node;
      node = node.parentElement;
    }
    return document.scrollingElement || document.documentElement;
  }

  function scrollTrekkerHostBy(host, delta) {
    if (!host || Math.abs(delta) <= .5) return;
    if (host === document.scrollingElement || host === document.documentElement ||
      host === document.body) {
      window.scrollBy(0, delta);
    } else {
      host.scrollTop += delta;
    }
  }

  // The insight card sits at the end of the document. If a tall panel is simply
  // replaced by a short one, the browser has to clamp scrollY to the new document
  // height and the whole card jumps down the viewport. Keep an invisible tail only
  // as large as the missing viewport space; the card itself can still shrink, but
  // its heading remains where the reader left it.
  function setTrekkerAnchorSpace(stageHeight) {
    var region = $('cv-tk-insights');
    var stage = $('cv-tk-panel-stage');
    if (!region || !stage || !stageHeight) return;
    var host = trekkerScrollHost(region);
    var viewportHeight = host === document.scrollingElement ||
      host === document.documentElement || host === document.body
      ? window.innerHeight : host.clientHeight;
    var chrome = Math.max(0, region.offsetHeight - stage.offsetHeight);
    var space = Math.max(0, viewportHeight - chrome - stageHeight - 18);
    region.style.setProperty('--cv-tk-anchor-space', Math.round(space) + 'px');
  }

  function settleTrekkerInsight(name) {
    var stage = $('cv-tk-panel-stage');
    ['cell', 'qc', 'moran'].forEach(function (candidate) {
      var panel = $('cv-tk-panel-' + candidate);
      if (!panel) return;
      var active = candidate === name;
      panel.style.display = active ? '' : 'none';
      panel.style.position = '';
      panel.style.visibility = '';
      panel.style.width = '';
      panel.classList.toggle('is-active', active);
      panel.classList.remove('is-entering', 'is-leaving');
    });
    if (stage) {
      stage.classList.remove('is-switching');
      stage.style.height = '';
      setTrekkerAnchorSpace(stage.getBoundingClientRect().height);
    }
    trekkerInsightCurrent = name;
  }

  function animateTrekkerInsight(name) {
    var stage = $('cv-tk-panel-stage');
    var region = $('cv-tk-insights');
    var oldPanel = $('cv-tk-panel-' + trekkerInsightCurrent);
    var nextPanel = $('cv-tk-panel-' + name);
    if (!stage || !region || !oldPanel || !nextPanel) {
      settleTrekkerInsight(name);
      return;
    }

    clearTimeout(trekkerInsightTimer);
    if (trekkerInsightFrame) cancelAnimationFrame(trekkerInsightFrame);
    if (stage.classList.contains('is-switching')) {
      settleTrekkerInsight(trekkerInsightCurrent);
      oldPanel = $('cv-tk-panel-' + trekkerInsightCurrent);
    }

    var anchorTop = region.getBoundingClientRect().top;
    var scrollHost = trekkerScrollHost(region);
    var startHeight = stage.getBoundingClientRect().height;
    var minHeight = parseFloat(window.getComputedStyle(stage).minHeight) || 0;
    nextPanel.style.display = '';
    nextPanel.style.position = 'absolute';
    nextPanel.style.visibility = 'hidden';
    nextPanel.style.width = '100%';
    var targetHeight = Math.max(minHeight, nextPanel.scrollHeight);
    nextPanel.style.visibility = '';

    stage.style.height = Math.max(minHeight, startHeight) + 'px';
    stage.classList.add('is-switching');
    oldPanel.classList.add('is-leaving');
    nextPanel.classList.add('is-entering');
    nextPanel.classList.add('is-active');
    setTrekkerAnchorSpace(targetHeight);
    void stage.offsetHeight;

    var motionReduced = window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    if (motionReduced) {
      settleTrekkerInsight(name);
      var reducedDelta = region.getBoundingClientRect().top - anchorTop;
      scrollTrekkerHostBy(scrollHost, reducedDelta);
      return;
    }

    var started = performance.now();
    var holdAnchor = function () {
      var delta = region.getBoundingClientRect().top - anchorTop;
      scrollTrekkerHostBy(scrollHost, delta);
      if (performance.now() - started < 320) {
        trekkerInsightFrame = requestAnimationFrame(holdAnchor);
      }
    };
    trekkerInsightFrame = requestAnimationFrame(function () {
      stage.style.height = targetHeight + 'px';
      nextPanel.classList.remove('is-entering');
      oldPanel.classList.remove('is-active');
      holdAnchor();
    });
    trekkerInsightTimer = setTimeout(function () {
      settleTrekkerInsight(name);
      var delta = region.getBoundingClientRect().top - anchorTop;
      scrollTrekkerHostBy(scrollHost, delta);
    }, 330);
  }

  function selectTrekkerInsight(name) {
    name = updateTrekkerInsightTabs(name);
    var body = $('cv-tk-insights-body');
    var stage = $('cv-tk-panel-stage');
    var hidden = !body || window.getComputedStyle(body).display === 'none';
    if (hidden || !stage || name === trekkerInsightCurrent) {
      settleTrekkerInsight(name);
      return;
    }
    animateTrekkerInsight(name);
  }

  function setTrekkerInsightsOpen(on) {
    var toggle = $('cv-tk-insights-toggle');
    var body = $('cv-tk-insights-body');
    if (!toggle || !body) return;
    toggle.setAttribute('aria-expanded', on ? 'true' : 'false');
    toggle.classList.toggle('is-open', on);
    body.style.display = on ? '' : 'none';
    if (on) {
      requestAnimationFrame(function () {
        var stage = $('cv-tk-panel-stage');
        if (stage) setTrekkerAnchorSpace(stage.getBoundingClientRect().height);
      });
    } else {
      var region = $('cv-tk-insights');
      if (region) region.style.setProperty('--cv-tk-anchor-space', '0px');
    }
  }

  function trekkerStatsGrid(q) {
    var pass2p = q.pct_2plus < 20;
    return [
      ['Total nuclei', fmt(q.total_nuclei), 'single-nuclei library', ''],
      ['In Trekker library', q.pct_in_lib.toFixed(2) + '%', fmt(q.in_lib) + ' nuclei · ref >95%', q.pct_in_lib > 95 ? 'ok' : 'warn'],
      ['Valid spatial barcodes', q.pct_valid_sb.toFixed(2) + '%', 'ref >95%', q.pct_valid_sb > 95 ? 'ok' : 'warn'],
      ['At least 1 location', q.pct_positioned.toFixed(2) + '%', fmt(q.positioned) + ' nuclei · ref >60%', q.pct_positioned > 60 ? 'ok' : 'warn'],
      ['Confidently positioned', q.pct_conf.toFixed(2) + '%', fmt(q.conf) + ' nuclei · ref >40%', q.pct_conf > 40 ? 'ok' : 'warn'],
      ['2+ locations', q.pct_2plus.toFixed(2) + '%', 'ref <20% ' + (pass2p ? '' : '← over'), pass2p ? 'ok' : 'warn']
    ].map(function (r) {
      return '<div class="tk-stat ' + r[3] + '"><div class="tk-k">' + r[0] + '</div><div class="tk-v">' +
        r[1] + '</div><div class="tk-m">' + r[2] + '</div></div>';
    }).join('');
  }

  function trekkerPositionTable(q) {
    var total = q.total_nuclei;
    return [
      ['0 (unpositioned)', q.n_0, 'Excluded · coordinate is the <code>0,0</code> sentinel'],
      ['1', q.n_1, '<b>Imported</b> (incl. salvaged)'],
      ['2', q.n_2, 'Excluded'], ['3', q.n_3, 'Excluded'], ['≥4', q.n_4p, 'Excluded']
    ].map(function (r) {
      return '<tr><td>' + r[0] + '</td><td class="num">' + fmt(r[1]) + '</td><td class="num">' +
        (r[1] / total * 100).toFixed(2) + '%</td><td class="tk-muted">' + r[2] + '</td></tr>';
    }).join('');
  }

  function trekkerSalvageFlag(q) {
    var salvaged = q.salv_2 + q.salv_3;
    return '<b>Confidently positioned ≠ exactly one location.</b> The ' +
      fmt(q.n_1) + ' imported nuclei = native single-location ' + fmt(q.o_1) +
      ' + vendor-salvaged from 2 (' + esc(q.salv_2) + ') + from 3 (' + esc(q.salv_3) +
      '), i.e. <b>' + esc(salvaged) +
      ' (' + (salvaged / q.n_1 * 100).toFixed(2) + '%)</b> are upstream-salvaged multi-location nuclei. ' +
      'The label must be <code>vendor_confidently_positioned</code>.';
  }

  function trekkerProvenance(q) {
    return [
      ['Platform / assay', esc(q.assay)], ['Sample ID', esc(q.sample_id)], ['Tile ID', esc(q.tile_id)],
      ['Pipeline version', '<span class="tk-muted">missing (metric absent)</span>'],
      ['Coordinate source', 'Location CSV (canonical)'],
      ['Coordinate unit', 'µm <span class="tk-muted">(per manual; not declared in file)</span>'],
      ['DBSCAN eps', esc(q.eps)], ['minPts', esc(q.min_sb)],
      ['Histology image', '<span class="tk-muted">none (not provided in bundle)</span>'],
      ['Moran\'s I source', '<span class="tk-badge tk-badge-soft" style="font-size:10px">Upstream</span>']
    ].map(function (r) { return '<dt>' + r[0] + '</dt><dd>' + r[1] + '</dd>'; }).join('');
  }

  function trekkerRangeFlag(q) {
    return '<b>The vendor\'s own demo crosses the vendor\'s own reference line.</b> ' +
      'The 2+ location rate ' + esc(q.pct_2plus) + '% &gt; the manual\'s suggested &lt;20%. The app should only show ' +
      '"below vendor reference range" and must not adjudicate sample usability for the user.';
  }

  function trekkerMoranRows(moran, linkable) {
    return moran.map(function (r) {
      var link = linkable
        ? '<td><a href="#" class="tk-link" data-g="' + esc(r.gene) + '">Show in plot →</a></td>'
        : '';
      return '<tr><td class="num tk-muted">' + esc(r.rank) + '</td>' +
        '<td style="font-weight:600">' + esc(r.gene) + '</td><td class="num">' + r.I.toFixed(4) + '</td>' +
        link + '</tr>';
    }).join('');
  }

  function fillTrekkerInsights() {
    if (!D || !D.trekker) return;
    var q = D.trekker.qc || {};
    // Each box is filled independently. The builders read a couple of dozen QC
    // fields and throw on one that is absent, so a .crb carrying a partial QC
    // record used to lose the WHOLE detail view to whichever box failed first --
    // including the Moran table, which does not depend on any of them.
    var fill = function (id, build) {
      var el = $(id); if (!el) return;
      try { el.innerHTML = build(q); } catch (err) { el.innerHTML = ''; }
    };
    fill('cv-tk-stats', trekkerStatsGrid);
    fill('cv-tk-postbl', trekkerPositionTable);
    fill('cv-tk-salvflag', trekkerSalvageFlag);
    fill('cv-tk-prov', trekkerProvenance);
    fill('cv-tk-rangeflag', trekkerRangeFlag);
    // Linkable: the table names the genes whose expression is spatially
    // structured, and this workspace can colour by a gene, so each row is one
    // click from the map that makes the number mean something. It was built
    // unlinked back when there was no gene mode here to send it to.
    $('cv-tk-morantbl').innerHTML = D.trekker.moran
      ? trekkerMoranRows(D.trekker.moran, true) : '';
    Array.prototype.forEach.call(
      $('cv-tk-morantbl').querySelectorAll('a[data-g]'),
      function (a) {
        a.onclick = function (e) {
          e.preventDefault();
          colourByGene(a.getAttribute('data-g'));
        };
      }
    );
  }

  function openTrekkerInsights(tab, reveal) {
    var region = $('cv-tk-insights');
    if (!region || !D || !D.trekker) return;
    fillTrekkerInsights();
    selectTrekkerInsight(tab || 'cell');
    setTrekkerInsightsOpen(true);
    if (reveal && region.scrollIntoView) {
      region.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
    }
  }

  // Mark a gene as asked-for and clear what is on screen for the previous one.
  function requestGene(gene) {
    geneWanted = gene;
    D.gene = null;
    clipRange();
    if (colorBy === GENE_MODE) {
      renderColorbar(true, null, 'loading ' + gene + '…');
    }
  }

  // Colour every panel by `gene`, from anywhere that names one. The gene picker
  // is a server-side selectize, so the option has to be added before it can be
  // selected -- it holds only the page of names the server last sent, and the
  // one being asked for is usually not in it. Setting the value through the
  // widget rather than the input keeps the control showing what is on screen.
  function colourByGene(gene) {
    if (!gene) return;
    var sel = $('cv-pick-color');
    if (sel && sel.selectize) sel.selectize.setValue(GENE_MODE, true);
    // Drop the previous gene BEFORE switching: the picker is about to say
    // `gene`, and until the reply arrives the old vector would be drawn under
    // that name. Cells fall back to the neutral "no gene" colour meanwhile.
    requestGene(gene);
    setColorBy(GENE_MODE);
    var el = $('coordviews_gene');
    if (el && el.selectize) {
      el.selectize.addOption({ value: gene, label: gene });
      el.selectize.setValue(gene, false);   // false: do fire change → Shiny
    } else if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      Shiny.setInputValue('coordviews_gene', gene);
    }
    var trekkerControls = window.CBViewState.trekkerGeneControls(
      singleActive,
      gene
    );
    if (trekkerControls) {
      var mode = $('trekker_mode');
      var picker = $('trekker_gene_pick');
      if (mode && mode.selectize) {
        mode.selectize.setValue(trekkerControls.trekker_mode, false);
      }
      if (picker && picker.selectize) {
        picker.selectize.addOption({ value: gene, label: gene });
        picker.selectize.setValue(trekkerControls.trekker_gene_pick, false);
      } else if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
        Shiny.setInputValue('trekker_mode', trekkerControls.trekker_mode);
        Shiny.setInputValue(
          'trekker_gene_pick',
          trekkerControls.trekker_gene_pick
        );
      }
    }
  }
  // Controls that belong to a specific right-panel space (the clonal-layout switch,
  // the histology-image bar) are shown only while that space is the one on screen —
  // they used to key off "the dataset HAS this space", which is wrong now that the
  // right panel can switch away from it.
  function updateSpaceScopedControls() {
    if (!D || !D.spaces) return;
    // Every space now has its own always-on panel, so these controls show whenever
    // the data set HAS the space they act on: the clonal-layout switch when a
    // clone panel exists, the histology-image bar when a spatial panel carries an
    // image. revealEl fades them in/out (see .cv-collapse CSS).
    var hasClone = !!spaceById['clone'];
    // The alignment bar adjusts the image ON SCREEN, so it follows the choice
    // rather than the data set: with "None" chosen there is nothing to align.
    var sp = activeSpatial();
    var hasImg = !!(sp && currentImage(sp));
    revealEl($('cv-clone-layout-ctl'), hasClone);
    revealEl(imageBarEl(), hasImg);
  }

  // ---- clonal-panel layout (client-side, instant) -------------------------
  // The clone space has abstract axes, so it is re-laid-out here between
  // representations without a server round-trip, using only D.clone (per-cell
  // clone id + per-clone size). No-receptor cells are left NA (not plotted):
  // they have no clonal identity, so they belong in the UMAP/Spatial panels.
  var CLONE_MODE = 'stack';
  // The bins arrive with the data (clone_contract.R owns them, and the Immune
  // repertoire tab reads the same file). They were hard-coded here as four
  // tiers topping out at "Large (>20)" while that tab used five -- so a
  // 500-cell clone was Hyperexpanded on one page and Large on the other, from
  // the same object. Every bundle carries them, so these start empty.
  var TIER_UB = [];
  var TIER_LAB = [];
  function syncCloneTiers() {
    var c = D && D.clone;
    if (!c) return;
    TIER_UB = c.tiers.slice();
    TIER_LAB = c.tier_labels.slice();
  }
  function tierOf(sz) {
    for (var k = 0; k < TIER_UB.length; k++) if (sz <= TIER_UB[k]) return k;
    return TIER_LAB.length - 1;
  }

  function applyCloneLayout(mode) {
    var sp = spaceById['clone'];
    if (!sp || !D || !D.clone) return;
    CLONE_MODE = mode;
    var n = D.n, id = D.clone.id, size = D.clone.size, i, ci;
    var x = new Float32Array(n), y = new Float32Array(n);
    for (i = 0; i < n; i++) { x[i] = NaN; y[i] = NaN; }

    if (mode === 'bands') {
      // Horizontal bands by expansion tier; band height fixed, band width grows
      // with the number of cells in that tier (so the eye reads tier size).
      var present = {};
      for (i = 0; i < n; i++) { ci = id[i]; if (ci >= 0) present[tierOf(size[ci])] = 1; }
      var tiers = Object.keys(present).map(Number).sort(function (a, b) { return a - b; });
      var band = {}; tiers.forEach(function (t, bi) { band[t] = bi; });
      var count = {};
      for (i = 0; i < n; i++) {
        ci = id[i]; if (ci < 0) continue;
        var b = band[tierOf(size[ci])];
        count[b] = (count[b] || 0) + 1;
        x[i] = count[b] - 1;
        // stable per-cell jitter fills the band strip (0.1 .. 0.9 within band b)
        y[i] = b + 0.1 + cellHash(i) * 0.8;
      }
      sp._axisSpec = {
        xlab: 'cells in tier  (width ∝ count) →',
        ylab: 'clonal expansion tier ↑',
        bands: tiers.map(function (t, bi) {
          return { label: TIER_LAB[t], lo: bi, mid: bi + 0.5 };
        })
      };
    } else { // 'stack' — one column per clonotype, cells stacked within it
      var seen = {};
      for (i = 0; i < n; i++) {
        ci = id[i]; if (ci < 0) continue;
        seen[ci] = (seen[ci] || 0) + 1;
        x[i] = ci;               // clone id is already the size rank (0 = largest)
        y[i] = seen[ci] - 1;
      }
      sp._axisSpec = {
        xlab: 'clonotypes, ranked  (largest at left)',
        ylab: 'cells stacked in clone  (expansion ↑)'
      };
    }
    sp.x = x; sp.y = y; sp.stretch = true; sp._unit = null;
  }

  function setSegOn(mode) {
    var host = $('cv-clone-layout'); if (!host) return;
    Array.prototype.forEach.call(host.querySelectorAll('.cv-seg-btn'), function (b) {
      b.classList.toggle('is-on', b.getAttribute('data-mode') === mode);
    });
  }

  // Colour picker: categorical groups + two special continuous modes. Selecting
  // a gene mode reveals its picker(s); the server answers with the value vector.
  var GENE_MODE = '__gene__', GENE_PANELS_MODE = '__gene_panels__';
  var RGB_MODE = '__rgb__', FIELD_PREFIX = '__field__';
  var genePanelBaseCount = 1;
  // Trekker continuous field currently selected in "Colour by", or null.
  // Memoised on (D, colorBy): fieldOf() is called per cell inside colorOf()/
  // visible() on the draw hot path, but its result only changes when the dataset
  // or the colour mode changes — so the string work runs once, not ~3n/draw.
  var _fldCacheD = null, _fldCacheKey = null, _fldCacheVal = null;
  function fieldOf(p) {
    var mode = panelColorMode(p);
    if (_fldCacheD === D && _fldCacheKey === mode) return _fldCacheVal;
    var v = null;
    if (D && D.fields && mode && mode.indexOf(FIELD_PREFIX) === 0) {
      v = D.fields[mode.slice(FIELD_PREFIX.length)] || null;
    }
    _fldCacheD = D; _fldCacheKey = mode; _fldCacheVal = v;
    return v;
  }
  function fieldForMode(mode) {
    return D && D.fields && typeof mode === 'string' &&
      mode.indexOf(FIELD_PREFIX) === 0
      ? (D.fields[mode.slice(FIELD_PREFIX.length)] || null) : null;
  }

  // Spatial autocorrelation belongs to the spatial lens that gives it meaning.
  // Keep the score on each spatial card, and only while a continuous quantity
  // (one gene or one numeric field) is actually being drawn.
  function continuousValues() {
    if (colorBy === GENE_MODE && D && D.gene) {
      return { label: D.gene.gene, values: D.gene.v };
    }
    var fld = fieldOf();
    return fld
      ? { label: fld.label || 'Continuous value', values: fld.raw || fld.v }
      : null;
  }
  // The six nearest other points of each point, nearest first and, at one
  // distance, the lower index first: what comparing every pair gives, found
  // through a grid of buckets instead (a section's 1,000 sampled cells: about
  // 30 candidates a point instead of 1,000, 25 ms to 2 ms).
  function sixNearest(px, py) {
    var n = px.length, K = Math.min(6, n - 1), i, out = new Array(n);
    var x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
    for (i = 0; i < n; i++) {
      if (px[i] < x0) x0 = px[i]; if (px[i] > x1) x1 = px[i];
      if (py[i] < y0) y0 = py[i]; if (py[i] > y1) y1 = py[i];
    }
    var side = Math.max(1, Math.floor(Math.sqrt(n / 3)));
    var size = Math.max(x1 - x0, y1 - y0) / side || 1;
    var gx = Math.floor((x1 - x0) / size) + 1, gy = Math.floor((y1 - y0) / size) + 1;
    var head = new Int32Array(gx * gy).fill(-1), next = new Int32Array(n);
    var cx = new Int32Array(n), cy = new Int32Array(n);
    for (i = 0; i < n; i++) {
      cx[i] = Math.min(gx - 1, Math.floor((px[i] - x0) / size));
      cy[i] = Math.min(gy - 1, Math.floor((py[i] - y0) / size));
      var cell = cy[i] * gx + cx[i];
      next[i] = head[cell]; head[cell] = i;
    }
    var maxRing = Math.max(gx, gy);
    for (i = 0; i < n; i++) {
      var best = [], xi = px[i], yi = py[i];
      for (var r = 0; r <= maxRing; r++) {
        for (var by = cy[i] - r; by <= cy[i] + r; by++) {
          if (by < 0 || by >= gy) continue;
          // Only the ring's border: its first and last rows whole, the others
          // at their two ends.
          var edge = by === cy[i] - r || by === cy[i] + r;
          for (var bx = cx[i] - r; bx <= cx[i] + r; bx += edge || r === 0 ? 1 : 2 * r) {
            if (bx < 0 || bx >= gx) continue;
            for (var j = head[by * gx + bx]; j >= 0; j = next[j]) {
              if (j === i) continue;
              var dx = xi - px[j], dy = yi - py[j], d = dx * dx + dy * dy;
              if (best.length === K && (d > best[K - 1].d ||
                  (d === best[K - 1].d && j > best[K - 1].j))) continue;
              var at = best.length;
              while (at > 0 && (best[at - 1].d > d ||
                  (best[at - 1].d === d && best[at - 1].j > j))) at--;
              best.splice(at, 0, { j: j, d: d });
              if (best.length > K) best.pop();
            }
          }
        }
        // A point beyond this ring is at least (r - 1) buckets away, kept
        // one bucket short of the bound for points on a bucket's edge.
        var reach = (r - 1) * size;
        if (best.length === K && r >= 1 && best[K - 1].d < reach * reach) break;
      }
      out[i] = best;
    }
    return out;
  }
  function spatialMoran(space, values) {
    var valid = [], i;
    // A section of a grid shares its position arrays with the others and
    // names its own cells.
    var cells = space._cells && space._cells.length <= D.n ? space._cells : null;
    var visits = cells ? cells.length : D.n;
    for (var at = 0; at < visits; at++) {
      i = cells ? cells[at] : at;
      var x = space.x[i], y = space.y[i], v = values[i];
      if (x == null || y == null || v == null || isNaN(x) || isNaN(y) || isNaN(v)) continue;
      valid.push(i);
    }
    if (valid.length < 7) return null;
    // Stable, evenly-spaced sampling avoids a random-looking score after every
    // redraw while bounding the six-neighbour search on large slides.
    var cap = 1000, idx = valid;
    if (valid.length > cap) {
      idx = new Array(cap);
      for (i = 0; i < cap; i++) idx[i] = valid[Math.floor(i * valid.length / cap)];
    }
    var n = idx.length, z = new Float64Array(n), mean = 0;
    for (i = 0; i < n; i++) mean += +values[idx[i]];
    mean /= n;
    var denom = 0;
    for (i = 0; i < n; i++) { z[i] = +values[idx[i]] - mean; denom += z[i] * z[i]; }
    if (!denom) return 0;
    var adj = new Array(n);
    for (i = 0; i < n; i++) adj[i] = new Set();
    var px = new Float64Array(n), py = new Float64Array(n);
    for (i = 0; i < n; i++) { px[i] = +space.x[idx[i]]; py[i] = +space.y[idx[i]]; }
    var neighbours = sixNearest(px, py);
    for (i = 0; i < n; i++) {
      neighbours[i].forEach(function (q) { adj[i].add(q.j); adj[q.j].add(i); });
    }
    var num = 0, weight = 0;
    for (i = 0; i < n; i++) {
      var degree = adj[i].size;
      if (!degree) continue;
      weight += 1;
      var neighbourSum = 0;
      adj[i].forEach(function (j) { neighbourSum += z[j]; });
      num += z[i] * neighbourSum / degree;
    }
    return weight ? (n / weight) * num / denom : null;
  }
  // Moran's I of each spatial panel, for the continuous values drawn. A score
  // is kept per values array and space, and the panels are scored a slice of
  // the main thread at a time: the 59 sections of the Allen atlas took 1.7 s
  // in one task each time a gene was chosen. `only` (spaces by id) adds those
  // panels alone, such as the sections a streaming grid has just received.
  var moranScores = typeof WeakMap === 'function' ? new WeakMap() : null;
  var moranQueue = [], moranTimer = 0, MORAN_SLICE_MS = 16;
  // Kept while the space keeps its unit positions: cells that arrive later
  // (a streaming grid) give it new ones. A panel without enough cells yet
  // (no score) is scored again.
  function moranScore(sp, values) {
    var byValues = moranScores && moranScores.get(values);
    var kept = byValues && byValues.get(sp);
    if (kept && kept.unit === sp._unit) return kept.score;
    var score = spatialMoran(sp, values);
    if (moranScores && score != null) {
      if (!byValues) { byValues = new Map(); moranScores.set(values, byValues); }
      byValues.set(sp, { unit: sp._unit, score: score });
    }
    return score;
  }
  function hideMoranBadge(badge) {
    badge.style.display = 'none'; badge.textContent = '';
    delete badge.dataset.value; delete badge.dataset.field;
  }
  function scoreMoranPanel(p, continuous) {
    var badge = $('cv-moran-' + p.key.toLowerCase());
    if (!badge) return;
    var sp = spaceById[p.spaceId];
    if (!isSpatialSpace(sp) || !continuous) { hideMoranBadge(badge); return; }
    var score = moranScore(sp, continuous.values);
    if (score == null || !isFinite(score)) {
      badge.style.display = 'none'; return;
    }
    var value = Math.max(-1, Math.min(1, score));
    badge.dataset.value = value.toFixed(6);
    badge.dataset.field = continuous.label;
    badge.textContent = "Moran's I " + value.toFixed(3);
    badge.title = continuous.label +
      " · each cell's six nearest spatial neighbours · click for details";
    badge.style.display = '';
  }
  function updateMoranBadges(only) {
    var add = panels.filter(function (p) { return !only || only[p.spaceId]; });
    moranQueue = only ? moranQueue.concat(add.filter(function (p) {
      return moranQueue.indexOf(p) < 0;
    })) : add;
    clearTimeout(moranTimer);
    var run = function () {
      moranTimer = 0;
      var continuous = continuousValues(), began = performance.now();
      while (moranQueue.length) {
        scoreMoranPanel(moranQueue.shift(), continuous);
        if (moranQueue.length && performance.now() - began > MORAN_SLICE_MS) {
          moranTimer = setTimeout(run, 0);
          return;
        }
      }
    };
    run();
  }
  function openMoranDialog(badge) {
    if (!badge || !badge.dataset.value) return;
    var dlg = $('cv-moran-modal'); if (!dlg || !dlg.showModal) return;
    var title = $('cv-moran-modal-title'), value = $('cv-moran-modal-value');
    var pane = badge.closest('.cv-pane'), panel = null;
    panels.forEach(function (candidate) { if (candidate.pane === pane) panel = candidate; });
    var sp = panel && spaceById[panel.spaceId];
    if (title) title.textContent = (badge.dataset.field || 'Continuous value') +
      ' in ' + ((sp && sp.label) || 'spatial data');
    if (value) value.textContent = "Moran's I " + Number(badge.dataset.value).toFixed(3);
    dlg.showModal();
  }
  // Registered groups are the only metadata options. Specialist continuous
  // fields and gene-expression modes remain available as non-metadata modes.
  function destroyPicker(select) {
    if (!select.selectize) return;
    select.selectize.destroy();
    // Selectize leaves an unnamespaced validation listener on reused selects.
    // It retains the old dropdown and its full option catalogue.
    if (window.jQuery) window.jQuery(select).off('invalid');
    delete select.dataset.cerebroDropdownReady;
    delete select.dataset.cerebroMultiSelectReady;
  }

  function fillColorPicker() {
    var sel = $('cv-pick-color'); if (!sel) return;
    var optsOf = function (keys, prefix, labelOf) {
      return keys.map(function (k) {
        return '<option value="' + esc(prefix + k) + '">' +
          esc(labelOf(k)) + '</option>';
      }).join('');
    };
    var grp = function (label, body) {
      return body ? '<optgroup label="' + esc(label) + '">' + body + '</optgroup>' : '';
    };
    var html = grp('Grouping variables',
      optsOf(Object.keys(D.groups || {}), '', groupLabel));
    html += grp('Other categorical',
      optsOf(Object.keys(D.cat_extra || {}), '', function (k) { return k; }) +
      // Columns with too many levels to colour by are listed but disabled. They
      // exist in the meta data and appear on the Projection tab, so omitting
      // them silently left the two tabs disagreeing with no way to see why.
      Object.keys(D.cat_skipped || {}).map(function (k) {
        return '<option disabled>' + esc(k) + ' — ' +
          fmt(D.cat_skipped[k]) + ' levels, too many to colour</option>';
      }).join(''));
    html += grp('Continuous',
      optsOf(Object.keys(D.fields || {}), FIELD_PREFIX, function (k) {
        return D.fields[k].label || k;
      }));
    // Named as Gene expression's Display mode names them.
    html += grp('Gene expression',
      '<option value="' + GENE_MODE + '">Mean expression</option>' +
      '<option value="' + GENE_PANELS_MODE + '">Separate panels</option>' +
      '<option value="' + RGB_MODE + '">RGB co-expression</option>');
    destroyPicker(sel);
    sel.innerHTML = html;
    // The Linked views page always loads selectize (its gene pickers use it).
    window.jQuery(sel).selectize({
      persist: false,
      onChange: function (value) { setColorBy(value); }
    });
    sel.selectize.setValue(colorBy, true);
    reportColorMode();
  }
  // The Linked views inspector (coordinated_views/inspector.R) counts the
  // groups the panels are coloured by: tell the server which colouring that is.
  function reportColorMode() {
    if (singleActive || !D || typeof Shiny === 'undefined' || !Shiny.setInputValue) return;
    Shiny.setInputValue('coordviews_color_mode', {
      mode: colorBy == null ? '' : String(colorBy),
      dataset_context: D.dataset_context
    });
  }
  // The colour-range control belongs to a continuous colouring and nothing else:
  // a categorical one has no range to trim, and RGB blends three of them.
  function updateClipControl() {
    var el = $('cv-clip-ctl'); if (!el) return;
    var on = (colorBy === GENE_MODE) || !!fieldOf();
    el.style.display = on ? '' : 'none';
  }
  // Only registered groups arrive deferred (values fetched on first use).
  function deferredColor(mode) {
    var value = D.groups && D.groups[mode];
    return value && value.deferred ? { kind: 'groups', name: mode, value: value } : null;
  }
  // The group colouring is waiting for, so its values switch the colouring;
  // values fetched only for a group filter re-apply the filters instead.
  var deferredColorRequest = null;
  function requestDeferredGroup(name) {
    var value = D.groups && D.groups[name];
    if (!value || !value.deferred || value.requested ||
        typeof Shiny === 'undefined') return;
    value.requested = true;
    sendAttributeRequest(name, false);
  }
  // `wireOnly`: the Viewer Pack codes failed, so send the values themselves.
  function sendAttributeRequest(name, wireOnly) {
    if (typeof Shiny === 'undefined') return;
    Shiny.setInputValue('coordviews_attribute_request', {
      dataset_context: D.dataset_context,
      dataset_id: D.dataset_id,
      dataset_fingerprint: configFingerprint(),
      kind: 'groups',
      name: name,
      wire_only: !!wireOnly,
      nonce: Date.now()
    }, { priority: 'event' });
  }
  // A field that appears because of another (the genes once Colour by or Display
  // mode asks for them) slides in beside it, then breathes twice so the eye
  // finds it. Hiding it, or a reader who asked for less motion, is instant.
  function slideIn(el) {
    var still = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    // A box is animated once at a time, however many records name it.
    if (still || !el.offsetWidth || el._cvFx) return;
    el._cvFx = true;
    el.style.transition = 'none';
    el.style.marginRight = -(el.offsetWidth + 10) + 'px';
    el.style.opacity = '0';
    void el.offsetWidth;
    el.style.transition = 'margin-right 260ms cubic-bezier(.22, .7, .25, 1), opacity 260ms ease-out';
    el.style.marginRight = '0px';
    el.style.opacity = '1';
    setTimeout(function () {
      el.style.transition = '';
      el.style.marginRight = '';
      el.style.opacity = '';
      el.classList.add('cv-field-ring');
      setTimeout(function () {
        el.classList.remove('cv-field-ring');
        el._cvFx = false;
      }, 2300);
    }, 270);
  }
  function revealField(el, show) {
    if (!el) return;
    if (!show) {
      el.style.display = 'none';
      el.classList.remove('cv-field-ring');
      return;
    }
    var wasHidden = el.style.display === 'none';
    el.style.display = '';
    if (wasHidden) slideIn(el);
  }
  // The other pages show a field by a conditional panel (Spatial's Gene and RGB
  // channels, Gene expression's Gene(s) and RGB channels). A panel that comes up
  // within a moment of a reader changing a toolbar field animates its fields;
  // one that comes up with the page, or a data set, does not.
  var toolbarChangeAt = 0, toolbarBefore = null;
  function toolbarBoxes(root, out) {
    Array.prototype.forEach.call(root.children, function (child) {
      if (getComputedStyle(child).display === 'contents') {
        toolbarBoxes(child, out);
      } else if (child.offsetWidth && child.matches('.form-group, .cerebro-groups-switches')) {
        out.push(child);
      }
    });
    return out;
  }
  function boxInput(box) {
    var control = box.querySelector('select[id], input[id]');
    return control ? control.id : '';
  }
  function watchToolbarReveals() {
    if (!window.jQuery || !document.body) return;
    // A reader's change in the toolbar: the fields on show then are noted, so a
    // field that is drawn again with the same input is not taken for a new one.
    window.jQuery(document).on('change', '.cerebro-viz-toolbar select, .cerebro-viz-toolbar input',
      function () {
        toolbarChangeAt = Date.now();
        toolbarBefore = new Set();
        Array.prototype.forEach.call(document.querySelectorAll('.cerebro-viz-toolbar .form-group'), function (box) {
          if (box.offsetWidth && boxInput(box)) toolbarBefore.add(boxInput(box));
        });
      });
    new MutationObserver(function (records) {
      var since = Date.now() - toolbarChangeAt;
      if (since > 3000) return;
      var seen = new Set();
      records.forEach(function (record) {
        var found = [];
        if (record.type === 'attributes') {
          var el = record.target;
          if (since > 1500 || !el.classList || !el.classList.contains('shiny-conditional--shown') ||
              (record.oldValue || '').indexOf('shiny-conditional--shown') >= 0) return;
          found = toolbarBoxes(el, []);
        } else {
          // An output drawn by the server (Panel colours, a note's controls).
          Array.prototype.forEach.call(record.addedNodes, function (node) {
            if (node.nodeType !== 1 || !node.closest('.cerebro-viz-toolbar')) return;
            if (getComputedStyle(node).display === 'contents') toolbarBoxes(node, found);
            else if (node.matches('.form-group, .cerebro-groups-switches') && node.offsetWidth) found.push(node);
            else Array.prototype.forEach.call(node.querySelectorAll('.form-group'), function (box) {
              if (box.offsetWidth && !box.parentElement.closest('.form-group')) found.push(box);
            });
            found = found.filter(function (box) {
              var id = boxInput(box);
              return !(id && toolbarBefore && toolbarBefore.has(id));
            });
          });
        }
        found.forEach(function (box) {
          if (!seen.has(box) && box.closest('.cerebro-viz-toolbar') && !box.closest('.coordviews-page')) {
            seen.add(box);
            slideIn(box);
          }
        });
      });
    }).observe(document.body, { attributes: true, attributeFilter: ['class'],
      attributeOldValue: true, childList: true, subtree: true });
  }
  if (typeof document !== 'undefined' && typeof MutationObserver !== 'undefined') {
    if (document.readyState === 'loading') {
      document.addEventListener('DOMContentLoaded', watchToolbarReveals);
    } else {
      watchToolbarReveals();
    }
  }
  function setColorBy(mode) {
    var deferred = deferredColor(mode);
    if (deferred) {
      viewOperation('linked', 'Loading colour field: ' + deferred.name + '…');
      deferredColorRequest = deferred.name;
      requestDeferredGroup(deferred.name);
      return;
    }
    var previousMode = colorBy;
    colorBy = mode; hidden = new Set();
    var geneCtl = $('cv-gene-ctl'), rgbCtl = $('cv-rgb-ctl');
    var panelColorCtl = $('cv-gene-panel-color-ctl');
    var geneMode = mode === GENE_MODE || mode === GENE_PANELS_MODE;
    revealField(geneCtl, geneMode);
    revealField(rgbCtl, mode === RGB_MODE);
    revealField(panelColorCtl, mode === GENE_PANELS_MODE);
    if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      Shiny.setInputValue(
        'coordviews_gene_controls_active',
        mode === RGB_MODE ? 'rgb' : (geneMode ? 'gene' : ''),
        { priority: 'event' }
      );
      Shiny.setInputValue('coordviews_expression_mode',
        mode === GENE_PANELS_MODE ? 'panels' : 'mean', { priority: 'event' });
    }
    updateClipControl();
    clipRange();                 // seed the cache the colours read from
    if (previousMode === GENE_PANELS_MODE || mode === GENE_PANELS_MODE) {
      var order = orderedSpaces();
      ensurePanelSlots(Math.min(12, order.length)); buildPanels(); layoutPanels();
    }
    // Colour by the Split by column is its own global view: the reference
    // panel comes and goes with it.
    if (!singleActive && linkedSplitBy &&
        (previousMode === linkedSplitBy) !== (mode === linkedSplitBy) &&
        !(previousMode === GENE_PANELS_MODE || mode === GENE_PANELS_MODE)) {
      ensurePanelSlots(orderedSpaces().length); buildPanels(); layoutPanels();
    }
    // The new legend can change height and with it the panels: lay them out
    // before drawing, or the resize that follows redraws everything again.
    renderLegend(); if (!resizeAll(true)) drawAll(); renderReadout(); updateMoranBadges();
    if (!singleActive && mode !== GENE_MODE) viewOperation('linked', 'Colour mode changed');
    reportColorMode();
  }

  // ---- projection multi-picker --------------------------------------------
  // Every projection's coordinates are in the bundle. A selected projection is
  // represented by a lightweight client-side space and therefore gets its own
  // canvas, viewport and optional 3-D rotation while sharing all cell state.
  function projDims(nm) {
    var pj = D.projections && D.projections[nm];
    return (pj && pj.ndim) || 2;
  }
  // What a panel is actually showing. Only the first three dimensions are
  // rendered, which needs saying whenever there are more: a PCA is routinely
  // exported with 50 components, and calling that "50-D" would claim a view
  // nothing here provides.
  function projDimLabel(nd) {
    if (nd <= 2) return '';
    return nd === 3 ? '3-D' : '3-D of ' + nd;
  }
  function projOptionLabel(nm) {
    var t = projDimLabel(projDims(nm));
    return t ? nm + ' (' + t + ')' : nm;
  }
  function projSpaceLabel(nm) {
    var t = projDimLabel(projDims(nm));
    return nm + (t ? ' (' + t + ')' : '');
  }
  function rebuildProjectionInstances(previousSpaces) {
    var keep = {};
    selectedProjections.forEach(function (name) { keep[projectionId(name)] = true; });
    Object.keys(spaceById).forEach(function (id) {
      if (id.indexOf('projection::') === 0 && !keep[id]) delete spaceById[id];
    });
    selectedProjections.forEach(function (name) {
      var pj = D.projections && D.projections[name];
      if (!pj) return;
      var id = projectionId(name), old = spaceById[id];
      if (old) return;
      var previous = previousSpaces && previousSpaces[id];
      var reusable = previous && previous.x === pj.x && previous.y === pj.y &&
        previous.z === (pj.z || undefined);
      var sp = spaceById[id] = {
        id: id,
        label: projSpaceLabel(name),
        x: pj.x,
        y: pj.y,
        _projectionName: name,
        _unit: reusable ? previous._unit : null
      };
      if (Array.isArray(pj.xRange)) sp.xRange = pj.xRange;
      if (Array.isArray(pj.yRange)) sp.yRange = pj.yRange;
      if (pj.z) { sp.z = pj.z; sp.axes = pj.axes; }
    });
  }
  function fillProjPicker() {
    var selEl = $('cv-pick-proj'); if (!selEl) return;
    var names = D.projections ? Object.keys(D.projections) : [];
    var ctl = $('cv-proj-ctl');
    destroyPicker(selEl);
    if (ctl) ctl.style.display = names.length ? '' : 'none';
    if (!names.length) return;
    selEl.innerHTML = names.map(function (nm) {
      return '<option value="' + esc(nm) + '">' +
        esc(projOptionLabel(nm)) + '</option>';
    }).join('');
    window.jQuery(selEl).selectize({
      plugins: ['remove_button'],
      persist: false,
      closeAfterSelect: false,
      onChange: function (values) {
        values = values == null ? [] : [].concat(values);
        var kept = values.slice(0, capRoom('proj'));
        if (kept.length < values.length) this.setValue(kept, true);
        setSelectedProjections(kept);
      }
    });
    selEl.selectize.setValue(selectedProjections, true);
  }
  // How many more panels a picker may take under the panel limit: the limit
  // less what the other picker shows.
  function capRoom(kind) {
    var cap = panelCap();
    if (!cap) return Infinity;
    return Math.max(0, cap - (kind === 'proj' ? selectedSpatial : selectedProjections).length);
  }
  // At most the limit of panels, the embeddings first; whether it cut anything.
  function trimSelectionToCap() {
    var cap = panelCap();
    if (!cap || selectedProjections.length + selectedSpatial.length <= cap) return false;
    selectedProjections = selectedProjections.slice(0, cap);
    selectedSpatial = selectedSpatial.slice(0, cap - selectedProjections.length);
    return true;
  }
  // The limit came or went (cell_points_gpu.js): Linked views shows what it may,
  // the Spatial grid is arranged again, the Columns field is fixed or freed.
  function applyPanelCap() {
    if (!D) return;
    if (trimSelectionToCap()) {
      setSelectedProjections(selectedProjections);
      setSelectedSpatial(selectedSpatial);
      fillProjPicker();
      fillSpatialPicker();
    }
    lockColumns(document.getElementById('coordviews_columns'));
    lockColumns(document.getElementById('spatial_projection_grid_columns'));
    if (singleActive) lockColumns(document.getElementById(singleActive + '_split_columns'));
    if (sectionGridActive()) applySectionGrid();
    else { _layoutKey = null; resizeAll(); drawAll(); }
  }
  if (window.CerebroPanelCap) window.CerebroPanelCap.onChange(applyPanelCap);
  function setSelectedProjections(names) {
    var available = D && D.projections ? Object.keys(D.projections) : [];
    names = names.filter(function (name, index) {
      return available.indexOf(name) >= 0 && names.indexOf(name) === index;
    });
    selectedProjections = names;
    rebuildProjectionInstances();
    ensurePanelSlots(orderedSpaces().length);
    buildPanels();
    layoutPanels();
    updateSpaceScopedControls();
    renderMeta();
    resizeAll();
  }

  // Preload a space's histology image + seed the transform state from its preset.
  // Reused by onData and by the Spatial-sample switch below.
  // ---- background images ---------------------------------------------------
  // A section can be shown against several backgrounds (its own embedded
  // histology, whatever the deployment configured), each with its own identity
  // and its own calibration. These read whichever is currently chosen.
  // The picker's value for "no background", kept out of the id space a builder
  // can produce.
  var IMG_NONE = window.CerebroBackgroundModel.NONE;
  function isSpatialSpace(sp) {
    return !!(sp && (sp._spatialSample || sp.background_scope));
  }
  function backgroundSpaces() {
    // Spatial shows its own sections, one panel each; not Linked views' picks.
    if (singleActive) {
      return singleSpaceIds.map(function (spaceId) { return spaceById[spaceId]; })
        .filter(isSpatialSpace);
    }
    var out = selectedSpatial.map(function (name) {
      return spaceById[spatialId(name)];
    }).filter(Boolean);
    Object.keys(spaceById).forEach(function (id) {
      var sp = spaceById[id];
      if (isSpatialSpace(sp) && out.indexOf(sp) < 0) out.push(sp);
    });
    return out;
  }
  function activeSpatial() {
    if (activeSpatialId && spaceById[activeSpatialId]) return spaceById[activeSpatialId];
    for (var id in spaceById) if (isSpatialSpace(spaceById[id])) return spaceById[id];
    return null;
  }
  // Put away what the user has done to the image currently on screen, so coming
  // back to it returns their work rather than the preset. Losing it on every
  // switch would make comparing two backgrounds mean re-aligning each time.
  function stashImgState(sp) {
    sp = sp || activeSpatial();
    if (sp) {
      // Which background this section was showing, so returning to it returns
      // the view that was left rather than resetting to its first image.
      var stateKey = backgroundStateKey(sp);
      if (stateKey) imgChoice[stateKey] = sp._customImageId || null;
    }
    var k = imgKey(sp, currentImage(sp));
    if (!k || !sp || !sp._imgState) return;
    var copy = {};
    for (var f in sp._imgState) copy[f] = sp._imgState[f];
    imgStates[k] = copy;
  }
  function viewOperation(id, text) {
    window.dispatchEvent(new CustomEvent('cerebro:view-operation', {
      detail: { id: id, text: text, dataset_context: currentDatasetContext() }
    }));
  }
  // Decoded pictures by file MD5, least recently used first, up to a total
  // pixel count (about 400 MB decoded): enough for several data sets' sections.
  var decodedImages = new Map();
  var DECODED_IMAGE_PIXELS = 1e8;
  function decodedImageKey(uri) {
    var match = /cerebro-image-([0-9a-f]{32})/.exec(String(uri || ''));
    return match ? match[1] : null;
  }
  function rememberDecodedImage(key, im) {
    var pixels = function (el) { return (el.naturalWidth || 0) * (el.naturalHeight || 0); };
    if (pixels(im) > DECODED_IMAGE_PIXELS) return;
    decodedImages.delete(key);
    decodedImages.set(key, im);
    var total = 0;
    decodedImages.forEach(function (el) { total += pixels(el); });
    while (total > DECODED_IMAGE_PIXELS && decodedImages.size > 1) {
      var oldest = decodedImages.keys().next().value;
      total -= pixels(decodedImages.get(oldest));
      decodedImages.delete(oldest);
    }
  }

  // In a grid of many panels a picture that is ready paints the panels showing
  // its space, in the next frame, together with the pictures that arrive
  // meanwhile. Drawing every panel for every picture was 52 x 52 draws for the
  // 52 sections of a Kukanja data set in Linked views.
  var imageRedraw = null;
  function redrawForImage(space) {
    // Few panels: draw them all at once, as before.
    if (stagePanels < OFFSTAGE_MIN_PANELS ||
        typeof window.requestAnimationFrame !== 'function') { drawAll(); return; }
    if (!imageRedraw) {
      imageRedraw = [];
      window.requestAnimationFrame(function () {
        var spaces = imageRedraw;
        imageRedraw = null;
        panels.forEach(function (p) {
          if (p.spaceId && spaces.indexOf(spaceById[p.spaceId]) >= 0) drawPanel(p);
        });
      });
    }
    if (imageRedraw.indexOf(space) < 0) imageRedraw.push(space);
  }
  function loadSpaceImage(space) {
    if (!space) return;
    space._imgEl = null; space._imgReady = false;
    // A newer request invalidates whatever is still decoding, including when
    // the newer request is "none".
    space._imgToken = ++imgToken;
    // A new bundle is a reason to lay out whatever the window is doing. The
    // guard below exists to stop the layout retriggering ITSELF, not to skip a
    // relayout the data asked for.
    _layoutKey = null;
    var img = currentImage(space);
    if (!img) {
      if (singleActive === 'spatial_projection') viewOperation(singleActive, 'No background image');
      return;
    }
    var feedbackId = singleActive || 'linked';
    // Select the image's own transform before deferred pixels arrive. Otherwise
    // the editor briefly shows (and can overwrite) the previous image's values.
    var k = imgKey(space, img);
    space._imgState = (k && imgStates[k]) ? imgStates[k] : presetState(img);
    viewOperation(feedbackId, feedbackId === 'linked' && !linkedBackgroundsOn
      ? 'Background images hidden' : 'Loading background: ' + (space.label || space.id) + '…');
    if (!img.uri && img.asset_key) {
      requestDeferredAsset(img.asset_key);
      return;
    }
    if (!img.uri) {
      viewOperation(feedbackId, 'Background unavailable: ' + (space.label || space.id));
      return;
    }
    // Only the newest request may paint. Without the token a large image chosen
    // first can finish decoding after a small one chosen second and replace it.
    var mine = space._imgToken;
    var imageDatasetContext = currentDatasetContext();
    var imageIdentity = canonicalIdentity(img.id || img.uri);
    var stillCurrent = function () {
      var activeImage = currentImage(space);
      return mine === space._imgToken &&
        sameDatasetContext(imageDatasetContext, currentDatasetContext()) &&
        datasetContextApi().phase() === 'ready' &&
        canonicalIdentity(activeImage && (activeImage.id || activeImage.uri)) === imageIdentity;
    };
    // A picture already decoded (the same file, by its MD5) paints at once:
    // switching back to a data set fetched and decoded every picture again.
    var cacheKey = decodedImageKey(img.uri);
    var cached = cacheKey && decodedImages.get(cacheKey);
    if (cached) {
      decodedImages.delete(cacheKey);
      decodedImages.set(cacheKey, cached);
      space._imgEl = cached;
      space._imgReady = true; redrawForImage(space);
      viewOperation(feedbackId, feedbackId === 'linked' && !linkedBackgroundsOn
        ? 'Background images hidden' : 'Background loaded: ' + (space.label || space.id));
      return;
    }
    var im = new Image();
    im.onload = function () {
      if (cacheKey) rememberDecodedImage(cacheKey, im);
      if (!stillCurrent()) return;
      space._imgReady = true; redrawForImage(space);
      viewOperation(feedbackId, feedbackId === 'linked' && !linkedBackgroundsOn
        ? 'Background images hidden' : 'Background loaded: ' + (space.label || space.id));
    };
    im.onerror = function () {
      if (!stillCurrent()) return;
      space._imgReady = false;
      viewOperation(feedbackId, 'Background unavailable: ' + (space.label || space.id));
      if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
        Shiny.setInputValue('coordviews_spatial_image_load_error', {
          space: space.label || space.id || 'Spatial', image: img.label || img.id || 'background image',
          dataset_context: imageDatasetContext, nonce: Date.now()
        }, {priority:'event'});
      }
    };
    im.src = img.uri;
    space._imgEl = im;
  }

  function deferredAssetCacheKey(key) {
    return currentDatasetContextKey() + '\u0000' + String(configFingerprint() || '') + '\u0000' + String(key || '');
  }

  function requestDeferredAsset(key) {
    if (!D || !key || typeof Shiny === 'undefined' || !Shiny.setInputValue) return;
    var cacheKey = deferredAssetCacheKey(key);
    if (assetCache[cacheKey]) {
      applyDeferredAsset(key, assetCache[cacheKey]);
      return;
    }
    if (pendingAssets.has(cacheKey)) return;
    pendingAssets.add(cacheKey);
    Shiny.setInputValue('coordviews_asset_request', {
      dataset_context: D.dataset_context,
      dataset_id: D.dataset_id,
      dataset_fingerprint: configFingerprint(),
      key: key,
      nonce: Date.now()
    }, { priority: 'event' });
  }

  function applyDeferredAsset(key, uri) {
    if (!D || !key || !uri) return;
    var visit = function (images) {
      (images || []).forEach(function (image) {
        if (image && image.asset_key === key) {
          image.uri = uri;
          image.deferred = false;
        }
      });
    };
    (D.spaces || []).forEach(function (space) {
      visit(space.images);
      (space.samples || []).forEach(function (sample) { visit(sample.images); });
    });
    if (key.indexOf('trekker-evidence:') === 0 && D.trekker) {
      var index = Number(key.slice('trekker-evidence:'.length));
      if (Number.isInteger(index) && index >= 0 && index < D.n) {
        if (!D.trekker.evidence_img) D.trekker.evidence_img = [];
        D.trekker.evidence_img[index] = uri;
        if (cardOpen() && cardCell === index) renderCard();
      }
      return;
    }
    Object.keys(spaceById).forEach(function (id) {
      var space = spaceById[id];
      var image = currentImage(space);
      if (image && image.asset_key === key) loadSpaceImage(space);
    });
  }

  // The line above the panels names the spaces on screen, so it has to be
  // rebuilt when one of them changes -- switching spatial section left it naming
  // the section the user had just moved away from.
  function renderMeta() {
    var meta = $('cv-meta');
    if (!meta || !D) return;
    var ids = orderedSpaces();
    var spaceLabels = ids.map(function (id) {
      return esc((spaceById[id] && spaceById[id].label) || id);
    }).join(' · ');
    if (!ids.length) {
      meta.textContent = fmt(D.n) + ' cells · no views chosen: pick a projection or a section above';
      return;
    }
    meta.innerHTML = fmt(D.n) + ' cells · ' + ids.length +
      ' linked spaces (' + spaceLabels + ')' +
      (D.clone ? ' · ' + fmt(D.clone.n_receptor) + ' receptor-bearing cells, ' +
        fmt(D.clone.n_clones) + ' clonotypes' : '');
  }

  function setTrekkerSettingsVisible(visible) {
    var controls = $('cv-trekker-ctl');
    if (!controls) return;
    controls.style.display = visible ? '' : 'none';
    var section = controls.closest('.cerebro-settings-section');
    if (section) section.style.display = visible ? '' : 'none';
  }

  // Only sections carrying images are editable. Scope adjustments by stable
  // section/image identities; never modify the bundle's saved presets.
  function renderImagePicker() {
    var ctl = $(imgId('pick-ctl')), select = $(bgId('image-select'));
    var tabs = $(bgId('space-tabs'));
    if (!ctl || !select) return;
    var allSpaces = backgroundSpaces().filter(function (sp) { return spatialImages(sp).length > 0; });
    var active = activeSpatial();
    if (!active || allSpaces.indexOf(active) < 0) active = allSpaces[0] || null;
    if (active) activeSpatialId = active.id;
    var section = ctl.closest('.cerebro-settings-section');
    if (section) section.style.display = active ? '' : 'none';
    ctl.style.display = active ? '' : 'none';
    if (tabs) {
      var scope = $(bgId('space-select'));
      if (!scope) {
        tabs.innerHTML = '<label for="' + bgId('space-select') + '">Adjust background</label>' +
          '<select id="' + bgId('space-select') + '" class="form-control"></select>';
        scope = $(bgId('space-select'));
      }
      var scopeOptions = allSpaces.map(function (sp) {
        return { value: sp.id, text: (sp.label || sp._sampleName || sp.id).replace(/ \(spatial\)$/, '') };
      });
      if (!scope.selectize) {
        window.jQuery(scope).selectize({ persist: false, onChange: function (id) {
          if (id) { backgroundScopePulse = true; activateSpatial(id); }
        } });
      }
      scope.selectize.clear(true);
      scope.selectize.clearOptions(true);
      scope.selectize.addOption(scopeOptions);
      scope.selectize.setValue(active ? active.id : '', true);
      if (backgroundScopePulse) {
        var settings = ctl.querySelector('.cv-bg-settings');
        if (settings) {
          settings.classList.remove('is-scope-changing');
          void settings.offsetWidth;
          settings.classList.add('is-scope-changing');
        }
        backgroundScopePulse = false;
      }
    }
    var note = $(bgId('session-note'));
    if (note) note.textContent = !singleActive && !linkedBackgroundsOn
      ? 'Background images are hidden. Enable Background images to preview changes.'
      : 'Changes apply only to this session.';
    var images = active ? spatialImages(active) : [];
    var options = images.map(function (im) {
      return { value: im.id, text: im.label || im.id };
    }).concat([{ value: IMG_NONE, text: 'None' }]);
    var value = active && active._customImageId
      ? active._customImageId
      : (images[0] ? images[0].id : IMG_NONE);
    if (!select.selectize) {
      window.jQuery(select).selectize({
        persist: false,
        onChange: function (id) { if (id) setSpatialImage(id, activeSpatial()); }
      });
    }
    // Selectize retains the selected option in clearOptions(). Clear the
    // value first so an image from the previous ROI cannot remain selectable.
    select.selectize.clear(true);
    select.selectize.clearOptions(true);
    select.selectize.addOption(options);
    select.selectize.setValue(value, true);
    if (images.length) select.selectize.enable(); else select.selectize.disable();
    seedImgControls();
  }

  // Switch background. The cells have not moved -- only what is behind them --
  // so the viewport is left exactly as it is; re-fitting it here would throw
  // away the zoom the user was comparing at.
  function setSpatialImage(id, sp) {
    sp = sp || activeSpatial();
    if (!sp || !id) return;
    if (id !== IMG_NONE && !spatialImages(sp).some(function (image) { return image.id === id; })) return;
    stashImgState(sp);
    sp._customImageId = id;
    imgChoice[backgroundStateKey(sp)] = id;
    loadSpaceImage(sp);
    if (sp.id === activeSpatialId) {
      seedImgControls();
    }
    renderImagePicker();
    fillBackgroundPicker();
    updateSpaceScopedControls();
    drawAll();
  }

  function activateSpatial(id) {
    if (!id || !isSpatialSpace(spaceById[id])) {
      var scopes = backgroundSpaces();
      id = scopes.length ? scopes[0].id : null;
    }
    activeSpatialId = id;
    panels.forEach(function (p) {
      if (p.pane) p.pane.classList.toggle(
        'cv-active-spatial', !!id && p.spaceId === id
      );
    });
    renderImagePicker();
    seedImgControls();
    updateSpaceScopedControls();
  }

  // Back to the alignment the data set shipped with. Alignment is fiddly and
  // easy to lose, and the preset is the only reference point in the bar; without
  // this the way back was reloading the page.
  // The extent of a section's coordinates, for the Move ranges, when its image
  // does not carry it (Spatial's do not). Computed once per space.
  function coordinateSpan(sp) {
    if (!sp) return null;
    if (sp._coordSpan) return sp._coordSpan;
    var range = function (values, bounds) {
      if (Array.isArray(bounds) && bounds.length >= 2 && isFinite(bounds[1] - bounds[0])) {
        return Math.abs(bounds[1] - bounds[0]);
      }
      var lo = Infinity, hi = -Infinity;
      for (var i = 0; values && i < values.length; i++) {
        var v = values[i];
        if (v < lo) lo = v;
        if (v > hi) hi = v;
      }
      return hi > lo ? hi - lo : 0;
    };
    var x = range(sp.x, sp.xRange), y = range(sp.y, sp.yRange);
    if (!(x > 0) || !(y > 0)) return null;
    sp._coordSpan = [x, y];
    return sp._coordSpan;
  }

  // Write a state object into the bar's controls, including the ranges: the Move
  // sliders are in DATA units, ranged to the section's coordinate span, so
  // carrying the previous section's range over can put the target's own offset
  // outside it. The slider then clamps and the alignment quietly is not the one
  // that was asked for.
  function seedImgControls(st) {
    var sp = activeSpatial();
    if (!sp) return;
    var cur = currentImage(sp);
    var v = st || sp._imgState || presetState(cur);
    var set = function (id, x) { syncImgRangeValue($(id), x); };
    var tick = function (id, on) { var el = $(id); if (el) el.checked = !!on; };
    var span = (cur && cur.coord_span) || coordinateSpan(sp);
    if (span && span.length >= 2) {
      // Ranged on the section's coordinate span, but never tighter than the
      // value being written: a range that excludes its own value clamps it, and
      // the clamped number is what the next read of the bar puts into the state.
      var rerange = function (id, ext, want) {
        var el = $(id); if (!el) return;
        var lim = Math.max(Math.abs(ext) * 1.2, Math.abs(want || 0) * 1.1);
        el.min = String(-lim); el.max = String(lim);
        el.step = 'any';
      };
      rerange(imgId('offx'), span[0], v.offsetX);
      rerange(imgId('offy'), span[1], v.offsetY);
    }
    var sLo = Math.min(0.3, v.scaleX * 0.9, v.scaleY * 0.9);
    var sHi = Math.max(3, v.scaleX * 1.1, v.scaleY * 1.1);
    [imgId('scalex'), imgId('scaley')].forEach(function (id) {
      var el = $(id); if (!el) return;
      el.min = String(sLo); el.max = String(sHi);
      el.step = 'any';
    });
    var opacity = $(imgId('opacity')); if (opacity) opacity.step = 'any';
    var rotation = $(imgId('rotate')); if (rotation) rotation.step = 'any';
    set(imgId('opacity'), v.opacity);
    set(imgId('offx'), v.offsetX);
    set(imgId('offy'), v.offsetY);
    set(imgId('scalex'), v.scaleX);
    set(imgId('scaley'), v.scaleY);
    tick(imgId('lock'), v.lock != null ? v.lock : (v.scaleX === v.scaleY));
    set(imgId('rotate'), v.rotate || 0);
    tick(imgId('flipx'), v.flipX);
    tick(imgId('flipy'), v.flipY);
    tick(imgId('show'), v.show !== false);
  }

  // Back to the alignment THIS (section, image) shipped with -- and only this
  // one. Alignment is fiddly and easy to lose, and the preset is the sole
  // reference point in the bar; without this the way back was reloading.
  function resetImgToPreset() {
    var sp = activeSpatial();
    if (!sp) return;
    var cur = currentImage(sp);
    sp._imgState = presetState(cur);
    var k = imgKey(sp, cur);
    if (k) delete imgStates[k];   // forget the adjustments, for this pair only
    seedImgControls(sp._imgState);
    drawAll();
  }

  // Spatial's "Copy alignment as preset": R writes the code for the image on
  // screen, from the alignment the bar holds and the image's identity.
  function requestPresetCode() {
    var sp = activeSpatial(), img = sp && currentImage(sp);
    if (!img || !sp._imgState || typeof Shiny === 'undefined' || !Shiny.setInputValue) return;
    var identity = null;
    try { identity = JSON.parse(img.id); } catch (ignore) { /* not an identity */ }
    if (!identity || typeof identity !== 'object') return;
    syncImgControls();
    Shiny.setInputValue('spatial_projection_background_copy', {
      identity: identity,
      state: Object.assign({}, sp._imgState),
      nonce: Date.now()
    }, { priority: 'event' });
  }
  function showPresetCode(message) {
    if (!message || !message.text) return;
    var box = $(message.prefix + '-img-code'), button = $(message.prefix + '-img-copy');
    if (box) { box.textContent = message.text; box.hidden = false; }
    var done = function (label) {
      if (!button) return;
      var previous = button.getAttribute('data-label') || button.textContent;
      button.setAttribute('data-label', previous);
      button.textContent = label;
      window.setTimeout(function () { button.textContent = previous; }, 1200);
    };
    var area;
    if (navigator.clipboard && window.isSecureContext) {
      navigator.clipboard.writeText(message.text)
        .then(function () { done('Copied'); }, function () { done('Copy failed'); });
      return;
    }
    // Local HTTP sessions have no secure Clipboard API.
    area = document.createElement('textarea');
    area.value = message.text;
    area.style.cssText = 'position:fixed;opacity:0';
    document.body.appendChild(area);
    area.select();
    var copied = false;
    try { copied = document.execCommand('copy'); } catch (ignore) { /* refused */ }
    area.remove();
    done(copied ? 'Copied' : 'Copy failed');
  }

  function spatialId(name) { return 'spatial::' + name; }
  function spatialSamples() {
    if (!spatialTemplate) return [];
    if (spatialTemplate.samples && spatialTemplate.samples.length) {
      return spatialTemplate.samples;
    }
    return [{
      name: spatialTemplate.name || spatialTemplate.label.replace(/ \(spatial\)$/, ''),
      label: spatialTemplate.label,
      is_roi_overview: spatialTemplate.is_roi_overview,
      x: spatialTemplate.x,
      y: spatialTemplate.y,
      _cells: spatialTemplate._cells,
      x_range: spatialTemplate.x_range,
      y_range: spatialTemplate.y_range,
      builder_point_opacity: spatialTemplate.builder_point_opacity,
      builder_point_size: spatialTemplate.builder_point_size,
      point_size_hint: spatialTemplate.point_size_hint,
      builder_percentage_cells: spatialTemplate.builder_percentage_cells,
      images: spatialTemplate.images || []
    }];
  }
  function rebuildSpatialInstances() {
    var keep = {};
    selectedSpatial.forEach(function (name) { keep[spatialId(name)] = true; });
    Object.keys(spaceById).forEach(function (id) {
      if (id.indexOf('spatial::') === 0 && !keep[id]) delete spaceById[id];
    });
    spatialSamples().forEach(function (sample) {
      if (selectedSpatial.indexOf(sample.name) < 0) return;
      var id = spatialId(sample.name), old = spaceById[id];
      if (old) return;
      var images = sample.images || [];
      var sampleStateKey = 'fov:' + id;
      var custom = Object.prototype.hasOwnProperty.call(imgChoice, sampleStateKey)
        ? imgChoice[sampleStateKey]
        : ((images[0] && images[0].id) || IMG_NONE);
      var sp = spaceById[id] = {
        id: id,
        label: sample.label || (sample.name + ' (spatial)'),
        x: sample.x,
        y: sample.y,
        xRange: sample.x_range || null,
        yRange: sample.y_range || null,
        builder_point_opacity: sample.builder_point_opacity,
        builder_point_size: sample.builder_point_size,
        _pointSizeHint: sample.point_size_hint,
        builder_percentage_cells: sample.builder_percentage_cells,
        images: images,
        _sampleName: sample.name,
        _cells: sample._cells || null,
        // Read after x and y, which place the scene in its pool.
        _unitArrays: sample._cells ? sample._unitArrays || null : null,
        _spatialSample: true,
        _fitToData: true,
        _customImageId: custom,
        _unit: null
      };
      loadSpaceImage(sp);
    });
    if (!activeSpatialId || !spaceById[activeSpatialId]) {
      activeSpatialId = selectedSpatial.length ? spatialId(selectedSpatial[0]) : null;
    }
  }

  // Spatial multi-picker. All samples travel in the bundle; selecting one only
  // creates a lightweight client-side space that references its arrays/images.
  function fillSpatialPicker() {
    var selEl = $('cv-pick-spatial'), ctl = $('cv-spatial-ctl');
    if (!selEl || !ctl) return;
    destroyPicker(selEl);
    var samples = spatialSamples();
    if (!samples.length) {
      ctl.style.display = 'none'; selEl.innerHTML = ''; return;
    }
    ctl.style.display = samples.length > 1 ? '' : 'none';
    selEl.innerHTML = samples.map(function (s) {
      var label = (s.label || s.name).replace(/ \(spatial\)$/, '');
      return '<option value="' + esc(s.name) + '">' + esc(label) + '</option>';
    }).join('');
    window.jQuery(selEl).selectize({
      plugins: ['remove_button'],
      persist: false,
      closeAfterSelect: false,
      onChange: function (values) {
        values = values == null ? [] : [].concat(values);
        var kept = values.slice(0, capRoom('spatial'));
        if (kept.length < values.length) this.setValue(kept, true);
        setSelectedSpatial(kept);
      }
    });
    selEl.selectize.setValue(selectedSpatial, true);
  }
  // The pictures behind the shown sections, one item per section ("Section:
  // picture"), as on Spatial's grid; shown when a section has pictures. An item
  // is a section's choice (None when it has no item); All and None are
  // multiselect.js's.
  function backgroundItemOf(sp, index) {
    var images = spatialImages(sp);
    var id = sp._customImageId;
    if (id === IMG_NONE || !images.length) return null;
    var image = id ? images.filter(function (im) { return im.id === id; })[0] : images[0];
    return image ? index + '|' + image.id : null;
  }
  function pictureSections() {
    return selectedSpatial.map(function (name) { return spaceById[spatialId(name)]; })
      .filter(function (sp) { return sp && spatialImages(sp).length; });
  }
  function fillBackgroundPicker() {
    var selEl = $('cv-pick-bg'), ctl = $('cv-bg-pick-ctl');
    if (!selEl || !ctl) return;
    destroyPicker(selEl);
    var spaces = pictureSections();
    if (!spaces.length) { ctl.style.display = 'none'; selEl.innerHTML = ''; return; }
    ctl.style.display = '';
    selEl.innerHTML = spaces.map(function (sp, i) {
      var label = (sp.label || sp._sampleName || sp.id).replace(/ \(spatial\)$/, '');
      return '<optgroup label="' + esc(label) + '">' + spatialImages(sp).map(function (im) {
        return '<option value="' + esc(i + '|' + im.id) + '">' + esc(im.label || im.id) + '</option>';
      }).join('') + '</optgroup>';
    }).join('');
    window.jQuery(selEl).selectize({
      plugins: ['remove_button'],
      persist: false,
      closeAfterSelect: false,
      onItemAdd: function (value) {
        // One picture a section: choosing another replaces it.
        var group = value.slice(0, value.indexOf('|'));
        this.items.slice().forEach(function (item) {
          if (item !== value && item.slice(0, item.indexOf('|')) === group) this.removeItem(item, true);
        }, this);
        this.refreshItems();
      },
      render: {
        item: function (item, escape) {
          return '<div class="item">' + escape(item.optgroup || '') + ': ' + escape(item.text) + '</div>';
        }
      },
      onChange: function (values) { setSectionBackgrounds(pictureSections(), values == null ? [] : [].concat(values)); }
    });
    selEl.selectize.setValue(spaces.map(backgroundItemOf).filter(Boolean), true);
  }
  // Each section shows the picture its item names, or none.
  function setSectionBackgrounds(spaces, values) {
    var chosen = {};
    values.forEach(function (value) {
      var cut = value.indexOf('|');
      chosen[value.slice(0, cut)] = value.slice(cut + 1);
    });
    var changed = false;
    spaces.forEach(function (sp, i) {
      var id = chosen[i] != null ? chosen[i] : IMG_NONE;
      var images = spatialImages(sp);
      if (id !== IMG_NONE && !images.some(function (im) { return im.id === id; })) return;
      var current = sp._customImageId || (images[0] && images[0].id);
      if (current === id) return;
      stashImgState(sp);
      sp._customImageId = id;
      imgChoice[backgroundStateKey(sp)] = id;
      loadSpaceImage(sp);
      changed = true;
    });
    if (!changed) return;
    renderImagePicker();
    seedImgControls();
    updateSpaceScopedControls();
    drawAll();
  }
  function setSelectedSpatial(names) {
    var available = spatialSamples().map(function (s) { return s.name; });
    names = names.filter(function (name, index) {
      return available.indexOf(name) >= 0 && names.indexOf(name) === index;
    });
    selectedSpatial.forEach(function (name) {
      var sp = spaceById[spatialId(name)]; if (sp) stashImgState(sp);
    });
    selectedSpatial = names;
    rebuildSpatialInstances();
    fillBackgroundPicker();
    ensurePanelSlots(orderedSpaces().length);
    buildPanels();
    layoutPanels();
    renderImagePicker();
    activateSpatial(activeSpatialId);
    renderMeta();
    resizeAll();
  }

  // ---- group filters (client-side cell subsetting) ------------------------
  // One collapsible chip per categorical group; unchecking a level drops those
  // cells from every panel and the selection. Reuses the bundle's group values
  // (no server round-trip), the same set the Overview page filters on.
  function renderGroupFilters() {
    var host = $('cv-filters-row'); if (!host) return;
    host.innerHTML = '';
    Object.keys(D.groups).forEach(function (gname) {
      if (gname.indexOf('__single_') === 0) return;
      var g = D.groups[gname];
      if (!g || !g.levels || !g.levels.length) return;
      var allowed = groupFilter[gname];
      var nsel = allowed ? allowed.size : g.levels.length;
      var items = g.levels.map(function (nm, li) {
        var on = !allowed || allowed.has(li);
        var col = (g.colors && g.colors[li]) || PAL[li % PAL.length];
        return '<label class="cv-filt-item"><input type="checkbox" data-lv="' + li +
          '"' + (on ? ' checked' : '') + '><span class="cv-dot" style="background:' +
          cssColor(col) + '"></span>' + esc(nm) + '</label>';
      }).join('');
      var wrap = document.createElement('div');
      wrap.className = 'cv-filt';
      wrap.setAttribute('data-group', gname);
      wrap.innerHTML = '<button type="button" class="cv-filt-btn" aria-expanded="false">' +
        esc(groupLabel(gname)) +
        ' <span class="cv-filt-ct">' + nsel + '/' + g.levels.length +
        '</span></button><div class="cv-filt-menu" style="display:none">' +
        '<div class="cv-filt-acts"><button type="button" data-act="all">All</button>' +
        '<button type="button" data-act="none">None</button></div>' + items + '</div>';
      host.appendChild(wrap);
    });
  }
  function readFilter(wrap) {
    var gname = wrap.getAttribute('data-group');
    var boxes = wrap.querySelectorAll('.cv-filt-menu input[type=checkbox]');
    var chosen = new Set(), total = boxes.length, k = 0;
    Array.prototype.forEach.call(boxes, function (b) {
      if (b.checked) { chosen.add(parseInt(b.getAttribute('data-lv'), 10)); k++; }
    });
    if (k >= total) delete groupFilter[gname];   // all levels on = no filter
    else groupFilter[gname] = chosen;
    if (groupFilter[gname]) requestDeferredGroup(gname);
    // A group whose values are still on their way cannot filter yet: drawing
    // now would only be drawn over when they arrive (onBinaryAttribute).
    var group = D.groups && D.groups[gname];
    if (groupFilter[gname] && group && group.deferred) return;
    applyActiveChange();
  }

  // ---- single-view group filters applied in the browser --------------------
  // A single view whose frame carries every cell (a Viewer Pack) is filtered
  // here: the server sends each filtered group's canonical codes resource and
  // its allowed levels instead of a new frame. The groups are kept under the
  // '__single_' prefix, which the Linked views filter chips skip.
  var SINGLE_FILTER_PREFIX = '__single_filter_';
  function singleFilterCodes(view, values) {
    var data = view && view.data || {}, n = Number(data.n) || (data.x ? data.x.length : 0);
    if (data.canonical_subset) {
      return materializeCanonicalCodes(values, data.canonical_subset, n);
    }
    if (values.length === n) return values;
    // A frame of some cells (a Spatial section) maps by its canonical rows,
    // sent with the frame or with its auxiliary data.
    var rows = singlePayloadRows(data.selection_rows, data.canonical_group, n);
    if (!rows || rows === 'all') return null;
    var out = new values.constructor(n);
    for (var i = 0; i < n; i++) out[i] = values[rows[i]];
    return out;
  }
  function applySingleClientFilters(id) {
    var view = singleView(id);
    if (singleActive !== id || !view || !D || !D.groups) return;
    Object.keys(groupFilter).forEach(function (name) {
      if (name.indexOf(SINGLE_FILTER_PREFIX) === 0) delete groupFilter[name];
    });
    Object.keys(D.groups).forEach(function (name) {
      if (name.indexOf(SINGLE_FILTER_PREFIX) === 0) delete D.groups[name];
    });
    // The codes are canonical; map them to the cells of the frame now drawn
    // (filters can arrive before the frame they were sent for).
    var filters = view.clientFilters || {};
    Object.keys(filters).forEach(function (name) {
      var filter = filters[name];
      if (filter.data !== view.data || filter.rows !== view.data.selection_rows) {
        filter.data = view.data; filter.rows = view.data.selection_rows;
        filter.values = null;
        try { filter.values = singleFilterCodes(view, filter.canonical); } catch (error) {}
      }
      if (!filter.values || filter.values.length !== D.n) return;
      D.groups[SINGLE_FILTER_PREFIX + name] = { levels: filter.levels, values: filter.values };
      groupFilter[SINGLE_FILTER_PREFIX + name] = new Set(filter.allowed);
    });
  }
  function updateSingleClientFilters(message) {
    if (!message || !message.id || !datasetMessageFresh(message)) return;
    var view = singleView(message.id, message.dataset_context);
    if (!view) return;
    var wanted = message.filters || [];
    // The server resends unchanged filters (none, on opening a page): that
    // changes nothing on screen.
    var key = JSON.stringify(wanted.map(function (filter) {
      return [filter.name, filter.allowed, filter.resource && filter.resource.url];
    }));
    if (key === (view.filterKey || '[]')) return;
    view.filterKey = key;
    var token = (view.filterToken || 0) + 1;
    view.filterToken = token;
    view.filterCodes = view.filterCodes || {};
    Promise.all(wanted.map(function (filter) {
      var cached = view.filterCodes[filter.name];
      if (cached && cached.url === filter.resource.url) return Promise.resolve(cached);
      return fetchValidatedMetadataCodesResource(
        filter.resource, Number(filter.resource.cells), view.datasetIdentity
      ).then(function (result) {
        return { url: filter.resource.url, values: result.values };
      });
    })).then(function (codes) {
      if (view.filterToken !== token) return;
      var filters = {};
      wanted.forEach(function (filter, index) {
        view.filterCodes[filter.name] = codes[index];
        filters[filter.name] = { levels: filter.levels, allowed: filter.allowed,
          canonical: codes[index].values };
      });
      view.clientFilters = filters;
      if (singleActive !== message.id) return;
      applySingleClientFilters(message.id);
      applyActiveChange();
    }).catch(function () {
      if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
        Shiny.setInputValue(message.id + '_client_filters_failed', true,
          { priority: 'event' });
      }
    });
  }

  // Read the client-owned histology-image controls into the active section's
  // image state. Missing
  // controls (before render / no image) leave the current value unchanged.
  function syncImgControls(changed) {
    var sp = activeSpatial();
    if (!sp || !currentImage(sp)) return;
    if (!sp._imgState) sp._imgState = presetState(currentImage(sp));
    var imgState = sp._imgState;
    var num = function (id, cur) { var el = $(id); return el ? parseFloat(el.value) : cur; };
    var chk = function (id, cur) { var el = $(id); return el ? el.checked : cur; };
    imgState.show = chk(imgId('show'), imgState.show);
    imgState.opacity = num(imgId('opacity'), imgState.opacity);
    imgState.offsetX = num(imgId('offx'), imgState.offsetX);   // data units
    imgState.offsetY = num(imgId('offy'), imgState.offsetY);   // data units
    // Two axes, read separately. One slider driving both meant that touching
    // ANY control in this bar rewrote the other axis from it, so a preset whose
    // calibration was genuinely non-uniform was squared up by a nudge to the
    // opacity. `changed` is the control the user just moved; with the aspect
    // locked the other follows it, and nothing else in the bar disturbs either.
    var lock = chk(imgId('lock'), true);
    imgState.lock = lock;
    var sxEl = $(imgId('scalex')), syEl = $(imgId('scaley'));
    var sxv = num(imgId('scalex'), imgState.scaleX);
    var syv = num(imgId('scaley'), imgState.scaleY);
    if (lock && changed === imgId('scalex')) {
      syv = sxv; syncImgRangeValue(syEl, sxv);
    } else if (lock && changed === imgId('scaley')) {
      sxv = syv; syncImgRangeValue(sxEl, syv);
    } else if (lock && changed === imgId('lock')) {
      syv = sxv; syncImgRangeValue(syEl, sxv);
    }
    imgState.scaleX = sxv; imgState.scaleY = syv;
    imgState.rotate = num(imgId('rotate'), imgState.rotate);
    imgState.flipX = chk(imgId('flipx'), imgState.flipX);
    imgState.flipY = chk(imgId('flipy'), imgState.flipY);
    // Write through to the per-image store on every adjustment, so it is always
    // the authority. Recording only on a switch left the work in flight: a
    // bundle re-sent while the user was still adjusting reloaded from the preset
    // and undid it.
    stashImgState(sp);
  }

  // Spaces in panel order: expression, trajectory, physical, immune, then any
  // future modality spaces.
  function baseOrderedSpaces(projections, spatialSections) {
    var configured = arguments.length > 0;
    projections = projections || selectedProjections;
    spatialSections = spatialSections || selectedSpatial;
    var out = [];
    projections.forEach(function (name) {
      var id = projectionId(name);
      if ((configured && D.projections && D.projections[name]) || spaceById[id]) {
        out.push(id);
      }
    });
    D.spaces.forEach(function (space) {
      if (space.trajectory && spaceById[space.id]) out.push(space.id);
    });
    spatialSections.forEach(function (name) {
      var id = spatialId(name); if (configured || spaceById[id]) out.push(id);
    });
    ['trekker', 'clone'].forEach(function (id) {
      if (spaceById[id]) out.push(id);
    });
    D.spaces.forEach(function (s) {
      if (s.id !== 'expression' && s.id !== 'spatial' && out.indexOf(s.id) < 0) {
        out.push(s.id);
      }
    });
    return out;
  }
  function orderedSpaces() {
    var spaces = orderedSpacesUnsplit();
    return singleActive ? spaces : splitLinkedSpaces(spaces);
  }
  // "Split by" on Linked views: the group chosen in cv-pick-split cuts every
  // 2-D embedding into one panel per level, as the specialist pages do.
  // The panels share the embedding's positions and each lists only its own
  // cells; the group's codes are already in the bundle.
  var linkedSplitBy = '';
  var splitRangeCache = new WeakMap();
  function linkedSplitLevels(group) {
    var values = group.values;
    if (group._splitFor === values) return group._splitCells;
    var levels = group.levels || [], sizes = new Int32Array(levels.length + 1);
    var slot = function (i) {
      var code = values[i];
      return code != null && code >= 0 && code < levels.length ? code : levels.length;
    };
    var n = D.n, i;
    for (i = 0; i < n; i++) sizes[slot(i)]++;
    var cells = [], filled = new Int32Array(levels.length + 1);
    for (i = 0; i <= levels.length; i++) cells.push(new Int32Array(sizes[i]));
    for (i = 0; i < n; i++) { var s = slot(i); cells[s][filled[s]++] = i; }
    group._splitFor = values; group._splitCells = cells;
    return cells;
  }
  function splitLinkedSpaces(order) {
    splitGroupsSpec = null;
    var out = splitLinkedSpacesCore(order);
    if (!splitGroupsSpec) resetSplitPick();
    syncSplitGroups(splitGroupsSpec);
    return out;
  }
  function splitLinkedSpacesCore(order) {
    var group = linkedSplitBy && catOf(linkedSplitBy);
    if (!group || !D || !D.n) return order;
    var cells = linkedSplitLevels(group), levels = group.levels || [];
    var names = levels.map(String).concat(['N/A']);
    var present = [];
    for (var k = 0; k < cells.length; k++) if (cells[k].length) present.push(k);
    var cap = panelCap(), maxPanels = splitLimits().panels;
    var limit = Math.min(maxPanels, cap || Infinity);
    // The global view comes first: one panel of every cell coloured by the
    // Split by column, then each embedding unsplit, then its groups. They
    // count against a browser's panel cap but not the group limit. With Colour
    // by the same column the unsplit embedding is that panel: no second copy.
    var wantRef = colorBy !== linkedSplitBy;
    var capped = !!cap && cap <= maxPanels;
    var perSpace = Math.floor((limit - (capped && wantRef ? 1 : 0)) / Math.max(1, order.length));
    if (capped) perSpace -= 1;
    perSpace = Math.max(1, perSpace);
    var shown = splitSlots(linkedSplitBy, names, present, perSpace);
    splitGroupsSpec = {
      column: linkedSplitBy, total: present.length, names: names,
      present: present, sizes: cells.map(function (list) { return list.length; }),
      shown: shown, apply: relayoutLinkedSplit
    };
    var out = [], referenced = false;
    order.forEach(function (spaceId) {
      var source = spaceById[spaceId];
      if (!source || source.z || !source._projectionName || isSpatialSpace(source) ||
          source._cells || !source.x || source.x.length !== D.n) {
        out.push(spaceId);
        return;
      }
      var range = splitRangeCache.get(source.x);
      if (!range) {
        range = {
          x: Array.isArray(source.xRange) && source.xRange.length === 2
            ? source.xRange : finiteRange(source.x),
          y: Array.isArray(source.yRange) && source.yRange.length === 2
            ? source.yRange : finiteRange(source.y),
          unit: { nx: new Float32Array(D.n), ny: new Float32Array(D.n) }
        };
        splitRangeCache.set(source.x, range);
      }
      if (wantRef && !referenced) {
        referenced = true;
        var refId = spaceId + '::split:ref';
        spaceById[refId] = Object.assign({}, source, {
          id: refId,
          label: groupLabel(linkedSplitBy) + ' \u00b7 ' + D.n.toLocaleString() + ' cells',
          _panelColorMode: linkedSplitBy,
          _splitRef: true,
          _unit: null
        });
        out.push(refId);
      }
      out.push(spaceId);
      shown.forEach(function (slot) {
        var virtualId = spaceId + '::split:' + slot;
        var name = slot === levels.length ? 'N/A' : String(levels[slot]);
        spaceById[virtualId] = Object.assign({}, source, {
          id: virtualId,
          label: source.label + ' \u00b7 ' + name + ' \u00b7 ' +
            cells[slot].length.toLocaleString() + ' cells',
          _cells: cells[slot],
          _unitArrays: range.unit,
          _unit: null,
          xRange: range.x || source.xRange,
          yRange: range.y || source.yRange
        });
        out.push(virtualId);
      });
    });
    return out;
  }
  function setLinkedSplit(name) {
    linkedSplitBy = name || '';
    if (linkedSplitBy && !catOf(linkedSplitBy)) {
      requestDeferredGroup(linkedSplitBy);
      return;
    }
    relayoutLinkedSplit();
  }
  function relayoutLinkedSplit() {
    if (!D || singleActive) return;
    ensurePanelSlots(orderedSpaces().length);
    buildPanels();
    layoutPanels();
    renderLegend();
    updateSpaceScopedControls();
    renderMeta();
    resizeAll();
  }
  var LINKED_SPLIT_NONE = '__none__';
  function fillSplitPicker() {
    var sel = $('cv-pick-split'); if (!sel) return;
    var usable = function (group) {
      var count = group && group.levels ? group.levels.length : 0;
      return count >= 2 && count <= splitLimits().levels;
    };
    var names = Object.keys(D.groups || {}).filter(function (name) {
      return usable(D.groups[name]);
    }).concat(Object.keys(D.cat_extra || {}).filter(function (name) {
      return name.indexOf('__') !== 0 && usable(D.cat_extra[name]);
    }));
    var ctl = $('cv-split-ctl');
    if (ctl) ctl.style.display = names.length ? '' : 'none';
    destroyPicker(sel);
    // Not value="": selectize takes an empty-valued option for its placeholder,
    // which shows clipped ("N") in the narrow field.
    sel.innerHTML = '<option value="' + LINKED_SPLIT_NONE + '">None</option>' + names.map(function (name) {
      return '<option value="' + esc(name) + '">' + esc(groupLabel(name)) + '</option>';
    }).join('');
    window.jQuery(sel).selectize({
      persist: false,
      onChange: function (value) {
        setLinkedSplit(value === LINKED_SPLIT_NONE ? '' : value);
      }
    });
    if (names.indexOf(linkedSplitBy) < 0) linkedSplitBy = '';
    sel.selectize.setValue(linkedSplitBy || LINKED_SPLIT_NONE, true);
  }
  function orderedSpacesUnsplit() {
    if (singleActive && singleSpaceIds.length) return singleSpaceIds.slice();
    var out = baseOrderedSpaces();
    if (colorBy !== GENE_PANELS_MODE || !D.genePanels || !D.genePanels.length) {
      return out;
    }
    genePanelBaseCount = Math.max(1, out.length);
    var maxGenes = Math.max(1, Math.floor((panelCap() || 12) / Math.max(1, out.length)));
    var genes = D.genePanels.slice(0, maxGenes), expanded = [];
    var distinct = $('cv-gene-panel-color') &&
      $('cv-gene-panel-color').value === 'distinct';
    var scales = ['Reds', 'Blues', 'Greens', 'YlOrRd'];
    genes.forEach(function (gene, geneIndex) {
      var fieldName = '__linked_gene_' + geneIndex;
      D.fields[fieldName] = {
        label: gene.gene, v: gene.v, min: 0, max: D.genePanelMax || 1,
        scale: 255, unclipped: true,
        palette: singlePalette(distinct ? scales[geneIndex % scales.length] : 'YlOrRd')
      };
      out.forEach(function (spaceId) {
        var source = spaceById[spaceId];
        var virtualId = window.CBViewState.genePanelSpaceId(geneIndex, spaceId);
        if (!source) return;
        spaceById[virtualId] = Object.assign({}, source, {
          id: virtualId,
          _baseSpaceId: spaceId,
          label: gene.gene + ' · ' + source.label,
          _panelColorMode: FIELD_PREFIX + fieldName
        });
        expanded.push(virtualId);
      });
    });
    return expanded;
  }
  // Assign each present space to a panel; hide the unused slots; surface the
  // Trekker info button on whichever panel holds the Trekker space.
  // Fade a pane in from transparent (the .cv-pane opacity transition does the
  // rest) when it appears on a data-set switch, so new panels don't just pop.
  function fadeInPane(el) {
    el.style.opacity = '0';
    requestAnimationFrame(function () {
      requestAnimationFrame(function () { el.style.opacity = ''; });
    });
  }
  // A new arrangement of panels (Split by on or off, another split column,
  // more or fewer projections) settles in as one: every shown pane rises in,
  // one after the other, so the pane that stays does not jump to its new size
  // while the others pop up around it. Redraws of the same arrangement do not
  // animate, nor does the first layout of a page.
  // A page change brings other panels too, but the page itself fades in
  // (custom.css): only a change on the page being looked at settles here.
  var shownLayoutKey = null, shownLayoutPage = null;
  function settleLayout(order) {
    var key = order.map(function (id) {
      var space = spaceById[id];
      return id + '\u0001' + (space && space.label || '');
    }).join('\u0002');
    var activePage = document.querySelector('.tab-pane.active[id^="shiny-tab-"]');
    var page = activePage ? activePage.id : '';
    var previous = shownLayoutKey, previousPage = shownLayoutPage;
    shownLayoutKey = key;
    shownLayoutPage = page;
    if (previous == null || previous === key || previousPage !== page || !order.length) return;
    // Panels that arrive while the page is still loading are not a change the
    // user made: the page's loading card owns that moment.
    var lifecycle = typeof window !== 'undefined' ? window.CerebroPageLifecycle : null;
    if (activePage && lifecycle && !lifecycle.isSettled(activePage)) return;
    if (document.documentElement.classList.contains('cerebro-starting') ||
        document.body.classList.contains('cerebro-dataset-is-loading')) return;
    if (morphReduced()) return;
    var shown = panels.filter(function (p) {
      return p.pane && p.spaceId && !p.pane.classList.contains('cv-hidden') &&
        typeof p.pane.animate === 'function';
    });
    // The whole cascade takes at most ~320 ms however many panes there are.
    var step = shown.length > 1 ? Math.min(40, 320 / (shown.length - 1)) : 0;
    shown.forEach(function (p, i) {
      if (p._settleAnimation) p._settleAnimation.cancel();
      p._settleAnimation = p.pane.animate([
        { opacity: 0, transform: 'translateY(10px) scale(.97)' },
        { opacity: 1, transform: 'none' }
      ], {
        duration: LAYOUT_MS,
        delay: Math.round(i * step),
        easing: 'cubic-bezier(.34, 1.28, .64, 1)',
        fill: 'backwards'
      });
    });
  }
  function layoutPanels() {
    var order = orderedSpaces();
    // A new data set is a new set of spaces; the previous focus may no longer
    // exist in the new layout.
    focusPanel = null;
    paintEnlarged();
    panels.forEach(function (p, i) {
      if (i < order.length) {
        var reappearing = p.pane && p.pane.classList.contains('cv-hidden');
        p.spaceId = order[i];
        var shownSpace = spaceById[p.spaceId];
        p.colorBy = singleActive ? singleSpaceModes[p.spaceId] || null
          : (shownSpace && shownSpace._panelColorMode) || null;
        clearPanelView(p);
        if (p.pane) {
          p.pane.classList.remove('cv-hidden');
          if (reappearing && (!singleActive || singleGridSpaces.length)) fadeInPane(p.pane);
        }
        var title = $('cv-title-' + p.key.toLowerCase());
        shownSpace = spaceById[p.spaceId];
        setPaneTitle(title, shownSpace, p.spaceId);
      } else {
        p.spaceId = null;
        p.colorBy = null;
        if (p.pane) p.pane.classList.add('cv-hidden');
      }
      updateCanvasDescription(p);
    });
    updateMoranBadges();
    // Trekker info button lives on the Trekker panel only.
    var showTk = !!(D.trekker && D.trekker.qc);
    panels.forEach(function (p) {
      var btn = $('cv-tk-info-' + p.key.toLowerCase());
      if (btn) btn.style.display = (showTk && panelIsTrekker(p)) ? '' : 'none';
    });
    updateFocusButtons();
    // layoutPanels() is also reached when a projection, spatial section or
    // clone layout replaces the view under the panels; that clears focusFrom,
    // so the Focus toggle must follow in the same pass.
    syncFocusButtons();
    syncOrbitButtons();
    // A panel may now point at a different section while its box dimensions are
    // unchanged. Force the next resize pass to project the new coordinates.
    _layoutKey = null;
    settleLayout(order);
  }
  // The smallest plot side of a panel on every page (Linked views, the Spatial
  // grid, Gene expression's panels, an enlarged view's context): below it the
  // page scrolls rather than shrinking the panels further. Thumbnails of an
  // enlarged view are not panels (FOCUS_THUMB_MIN).
  var PANEL_MIN_SIDE = 250;
  // On a phone (a workspace narrower than PHONE_GRID_WIDTH) panels may be as
  // small as PHONE_MIN_SIDE, and Auto puts two in a row: an overview of every
  // panel at a glance, each one made big by Enlarge. At 250 only one fits in a
  // row, and Enlarge would change nothing but the height.
  var PHONE_GRID_WIDTH = 560, PHONE_MIN_SIDE = 130;
  // Width a classic scrollbar will take from `host` once it shows. Overlay
  // scrollbars (and one already showing, which clientWidth excludes) reserve 0.
  // The probe forces a layout, and the width only changes with the zoom level
  // (devicePixelRatio), so measure it once per zoom instead of once per pass.
  var _scrollbarProbe = { ratio: 0, width: 0 };
  function scrollbarReserve(host) {
    if (!host || !document.body) return 0;
    var ratio = window.devicePixelRatio || 1;
    if (_scrollbarProbe.ratio !== ratio) {
      var probe = document.createElement('div');
      probe.style.cssText = 'position:absolute;visibility:hidden;width:100px;' +
        'height:100px;overflow:scroll;';
      document.body.appendChild(probe);
      _scrollbarProbe = { ratio: ratio, width: probe.offsetWidth - probe.clientWidth };
      document.body.removeChild(probe);
    }
    return Math.max(0, _scrollbarProbe.width - (host.offsetWidth - host.clientWidth));
  }
  var VIEWPORT_GUTTER = 7;
  // Where the panes start inside the scrolling page, not on screen. The screen
  // position moves with the scroll, and sizing from it made every resize of a
  // scrolled page grow the panes by the scroll offset (13px per resize at the
  // bottom of a page that overflows by 13px), which let the page scroll further.
  function contentTop(panes, scrollHost) {
    var top = panes.getBoundingClientRect().top;
    return scrollHost
      ? top - scrollHost.getBoundingClientRect().top + scrollHost.scrollTop
      : top;
  }
  function visibleHeight(scrollHost) {
    return scrollHost ? scrollHost.getBoundingClientRect().height : window.innerHeight;
  }
  // Prefer a balanced packing whenever it keeps at least this much of the
  // largest available panel size. This prevents sparse final rows without
  // forcing plots into a materially smaller layout.
  var BALANCED_SIZE_TOLERANCE = 0.85;
  // The fitted size is computed from the pane header's height, and the header
  // grows when the pane is narrow enough for its toolbar to wrap. That is a
  // positive feedback loop: a smaller plot makes a taller header makes a
  // smaller plot. Reproduced when the histology bar appeared -- 26 shrinking
  // steps over three seconds, from 240px down to
  // the floor, while every INPUT (available width, the panels' top, the legend's
  // height, the window) stayed exactly the same. It reads as the panels
  // shivering.
  //
  // So: one corrective pass per genuine change of those inputs, and no more.
  // The first pass sizes from the header as it was; the second takes account of
  // a wrap that pass caused; anything after that is the loop feeding itself.
  var _layoutKey = null, _layoutPass = 0, _layoutHeader = -1;
  // Height of everything in the first pane that is not its canvas.
  function gridOverhead(vis) {
    var pane = vis[0] && vis[0].pane, canvas = vis[0] && vis[0].canvas;
    return pane && canvas
      ? Math.max(0, pane.offsetHeight - canvas.clientHeight) : 58;
  }
  //
  // The width and height are QUANTISED to 24px. A classic (space-taking)
  // scrollbar is the other way this feeds back on itself: sizing the grid to
  // just fill the viewport makes the page overflow by a hair, the scrollbar
  // appears and takes ~15px of width, the grid is re-fitted smaller, the
  // overflow goes away, the scrollbar leaves, and it starts again -- a loop with
  // no end, and the one that looks like shaking rather than settling. It cannot
  // be reproduced in a headless browser, whose scrollbars are overlays and take
  // no width at all. Ignoring sub-24px changes costs nothing on a grid of
  // hundreds of pixels and leaves no way for that cycle to continue.
  //
  // The width is the exception: the grid reserves the scrollbar's width up
  // front (scrollbarReserve), so a scrollbar appearing no longer changes the
  // width it is fitted to and cannot restart the cycle. Quantising the width
  // anyway left the panes at their old pixel size while the container shrank
  // by up to 24px, so the last pane wrapped onto a second row for part of every
  // drag. Fit it to the pixel instead.
  //
  // The same goes for the heights. Quantised to 24px they made a vertical drag
  // move in steps (the panes lagged the window by up to 24px, then jumped), and
  // the one-corrective-pass rule below already stops the header-wrap cycle.
  function layoutInputs(host) {
    return [
      Math.round(host ? host.getBoundingClientRect().width : 0),
      Math.round(host ? contentTop(host, host.closest('.content-wrapper')) : 0),
      ($('cv-legend') || {}).offsetHeight || 0,
      ($('cv-cbar') && $('cv-cbar').style.display !== 'none')
        ? $('cv-cbar').offsetHeight : 0,
      Math.round(window.innerHeight),
      panels.filter(function (p) { return p.spaceId; }).length,
      focusPanel || '',
      keepPlotsSquare ? 'square' : 'fluid',
      gridColumnsChoice() || ''
    ].join('|');
  }

  // Find a readable, balanced overview for any panel count. First keep layouts
  // close to the largest feasible panel size, then prefer complete rows, fewer
  // rows, and no one-panel orphan row. This remains independent of panel order:
  // adding a linked space changes only the packing, never visual geometry.
  function bestOverviewGrid(panelCount, availW, availH, chromeX, chromeY, gap,
                            minSide, fixedCols) {
    minSide = minSide || PANEL_MIN_SIDE;
    var candidates = [];
    for (var cols = fixedCols || 1; cols <= (fixedCols || panelCount); cols++) {
      var rows = Math.ceil(panelCount / cols);
      var widthSide = Math.floor(
        (availW - (cols - 1) * gap) / cols - chromeX
      );
      var heightSide = Math.floor(
        (availH - (rows - 1) * gap) / rows - chromeY
      );
      var side = Math.min(widthSide, heightSide);
      var lastRow = panelCount - (rows - 1) * cols;
      candidates.push({
        cols: cols,
        rows: rows,
        side: side,
        orphan: rows > 1 && cols > 1 && lastRow === 1,
        fill: panelCount / (rows * cols)
      });
    }
    var feasible = candidates.filter(function (candidate) {
      return candidate.side >= minSide;
    });
    var pool = feasible.length ? feasible : candidates;
    var maxSide = pool.reduce(function (largest, candidate) {
      return Math.max(largest, candidate.side);
    }, 0);
    var balanced = feasible.length
      ? pool.filter(function (candidate) {
        return candidate.side >= maxSide * BALANCED_SIZE_TOLERANCE;
      })
      : pool.filter(function (candidate) {
        return candidate.side === maxSide;
      });
    balanced.sort(function (a, b) {
      if (a.orphan !== b.orphan) return a.orphan ? 1 : -1;
      if (a.fill !== b.fill) return b.fill - a.fill;
      if (a.rows !== b.rows) return a.rows - b.rows;
      return b.side - a.side;
    });
    return balanced[0];
  }

  // The shape (width / height) of the shown sections of a Spatial grid: the
  // median of their extents, which the server sends with each panel.
  function sectionGridAspect() {
    var ratios = singleSpaceIds.map(function (spaceId) {
      var space = spaceById[spaceId], xr = space && space.xRange, yr = space && space.yRange;
      if (!space || space._gridSection == null || !xr || !yr) return null;
      var w = Math.abs(Number(xr[1]) - Number(xr[0])), h = Math.abs(Number(yr[1]) - Number(yr[0]));
      return w > 0 && h > 0 ? w / h : null;
    }).filter(Boolean).sort(function (a, b) { return a - b; });
    return ratios.length ? Math.max(0.25, Math.min(4, ratios[Math.floor(ratios.length / 2)])) : 1;
  }
  // The shape of each shown panel of Linked views: a section's extent, and
  // 1 for an embedding, which fills any shape but reads best near square.
  function panelsAspect(vis) {
    return vis.map(function (p) {
      var space = spaceById[p.spaceId];
      var ratio = null;
      if (isSpatialSpace(space)) {
        var xr = space.xRange, yr = space.yRange;
        if (xr && yr) {
          var w = Math.abs(Number(xr[1]) - Number(xr[0])), h = Math.abs(Number(yr[1]) - Number(yr[0]));
          if (w > 0 && h > 0) ratio = w / h;
        }
        var unit = space._unit;
        if (!ratio && unit && unit.aspect > 0 && isFinite(unit.aspect)) ratio = unit.aspect;
      }
      return ratio ? Math.max(0.25, Math.min(4, ratio)) : 1;
    });
  }
  // Every panel of a grid has the same size, so sections side by side are
  // drawn at one scale (5 sections are 3 + 2 with an empty slot, not a last
  // row of wider panels). Panels are as tall as their sections are wide for
  // their width, and the rows share the window's height. Every column count
  // is tried and the one that draws the most kept; a window too small for
  // readable panels lets the page scroll instead. `fixedCols` (the user's
  // Columns) fixes the columns. `aspect` is one width/height for every panel
  // or one per panel (Linked views); a row is as tall as its tallest drawing
  // needs. `fill` (Linked views) gives every row the same share of the
  // window's height, so the panels end at its bottom edge. `square` (Panel
  // shape: Square) makes every panel a square; `aspect` is then still the
  // shape of what is drawn in it, so the columns that draw the most win.
  function sectionGridPacking(k, availW, availH, chromeX, chromeY, gap, aspect, fixedCols, fill, minSide, square) {
    // The smallest drawn side that still reads.
    var floor = minSide || PANEL_MIN_SIDE;
    var aspectAt = function (i) {
      return typeof aspect === 'number' ? aspect : (aspect && aspect[i]) || 1;
    };
    var widthOf = function (cols) {
      return Math.floor((availW - (cols - 1) * gap) / cols - chromeX);
    };
    // Rows of `counts` panels and their sizes. The rows share the window's
    // height evenly; a row that needs less keeps what it needs and the rest
    // is shared again among the others.
    var layout = function (counts, uniformWidth) {
      var start = 0;
      var rows = counts.map(function (count) {
        var width = uniformWidth || widthOf(count), cap = square ? width : 0;
        if (!square) {
          for (var i = start; i < start + count; i++) cap = Math.max(cap, width / aspectAt(i));
        }
        var row = { count: count, width: width, cap: cap, start: start, height: 0 };
        start += count;
        return row;
      });
      // One height for every row: its share of the window, and no more than
      // the tallest drawing needs unless the panels fill the window.
      var room = availH - rows.length * chromeY - (rows.length - 1) * gap;
      var height = room / rows.length;
      if (!fill) height = Math.min(height, Math.max.apply(null, rows.map(function (row) { return row.cap; })));
      var area = 0, smallest = Infinity;
      rows.forEach(function (row) {
        row.height = Math.floor(height);
        if (square) row.width = row.height = Math.min(row.width, row.height);
        for (var i = row.start; i < row.start + row.count; i++) {
          var a = aspectAt(i);
          var drawnW = Math.min(row.width, row.height * a), drawnH = Math.min(row.height, row.width / a);
          smallest = Math.min(smallest, fill ? Math.min(row.width, row.height) : Math.min(drawnW, drawnH));
          area += drawnW * drawnH;
        }
        delete row.cap; delete row.start;
      });
      return { rows: rows, area: area, fits: smallest >= floor };
    };
    var finish = function (choice) {
      var rows = choice.rows;
      return {
        cols: Math.max.apply(null, rows.map(function (row) { return row.count; })),
        rows: rows.length,
        width: rows[0].width,
        height: rows[0].height,
        rowSizes: rows
      };
    };
    // Natural heights and a scrolling page, when nothing fits the window.
    var scrolling = function (cols) {
      var counts = [];
      for (var left = k; left > 0; left -= cols) counts.push(Math.min(cols, left));
      var width = widthOf(cols);
      return finish({ rows: counts.map(function (count) {
        return { count: count, width: width,
          height: square ? width : Math.max(floor, Math.round(width / aspectAt(0))) };
      }) });
    };
    if (fixedCols) {
      var cols = Math.max(1, Math.min(fixedCols, k)), counts = [];
      for (var left = k; left > 0; left -= cols) counts.push(Math.min(cols, left));
      var fixed = layout(counts, widthOf(cols));
      return fixed.fits ? finish(fixed) : scrolling(cols);
    }
    var best = null;
    for (var colsCount = k; colsCount >= 1; colsCount--) {
      // Only the fewest columns for a row count: 5 panels in 2 rows are 3 + 2.
      if (colsCount > 1 && Math.ceil(k / colsCount) === Math.ceil(k / (colsCount - 1))) continue;
      if (widthOf(colsCount) < 60) continue;
      var split = [];
      for (var rest = k; rest > 0; rest -= colsCount) split.push(Math.min(colsCount, rest));
      var extra = k % colsCount;
      var candidate = layout(split, widthOf(colsCount));
      if (!candidate.fits) continue;
      // Within a few percent, full rows read better than an empty slot.
      if (!best || candidate.area > best.area * 1.04 ||
          (candidate.area > best.area * 0.96 && !extra && best.extra)) {
        best = candidate; best.extra = extra;
      }
    }
    if (best) return finish(best);
    // Scrolling: the widest panels that still put two sections side by side.
    var scrollCols = 1;
    for (var c = 1; c <= k; c++) if (widthOf(c) >= Math.max(260, floor)) scrollCols = c;
    return scrolling(scrollCols);
  }
  // An enlarged panel reads like a photo viewer: the n others are a strip of
  // equal square thumbnails (FOCUS_THUMB_MIN to FOCUS_THUMB_MAX, about a
  // quarter of the height), either one row below the enlarged panel or one
  // column to its left, whichever draws the enlarged panel's content larger
  // (`aspect`, its width / height): a wide window and a square plot put them
  // to the left, a very wide section below. The strip is as long as the
  // enlarged panel (its width below it, its height beside it). Thumbnails that
  // do not fit scroll along it, between two arrows at its ends, so many
  // sections never shrink the enlarged panel. Null without room for both.
  var FOCUS_THUMB_MIN = 96, FOCUS_THUMB_MAX = 200, FOCUS_STRIP_SHARE = 0.24;
  var FOCUS_ARROW = 36;
  function focusStripPacking(place, n, availW, availH, chromeX, chromeY, gap) {
    var side = Math.floor(Math.max(FOCUS_THUMB_MIN,
      Math.min(FOCUS_THUMB_MAX, availH * FOCUS_STRIP_SHARE - chromeY)));
    var left = place === 'left';
    var mainW = Math.floor(left ? availW - (side + chromeX) - gap - chromeX : availW - chromeX);
    var mainH = Math.floor(left ? availH - chromeY : availH - (side + chromeY) - gap - chromeY);
    if (mainH < side * 1.5 || mainW < side * 1.5) return null;
    // A thumbnail's length along the strip, and the strip's: the enlarged
    // panel's height beside it, the whole width below it.
    var thumb = left ? side + chromeY : side + chromeX;
    var length = left ? mainH + chromeY : availW;
    var content = n * (thumb + gap) - gap;
    var scroll = content > length;
    // The part of the strip that shows thumbnails: all of it, or what the
    // arrows at its ends leave.
    var view = scroll ? length - 2 * (FOCUS_ARROW + gap) : length;
    if (view < thumb) return null;
    return { place: place, side: side, ctxW: side, n: n, mainW: mainW, mainH: mainH,
      thumb: thumb, step: thumb + gap, length: length, view: view, content: content,
      scroll: scroll };
  }
  // The area the enlarged panel's content is drawn at in a pack.
  function focusContentArea(pack, aspect) {
    if (!pack) return -1;
    var a = aspect > 0 && isFinite(aspect) ? aspect : 1;
    var w = Math.min(pack.mainW, pack.mainH * a);
    return w * (w / a);
  }
  function focusGridPacking(n, availW, availH, chromeX, chromeY, gap, aspect) {
    var below = focusStripPacking('below', n, availW, availH, chromeX, chromeY, gap);
    var left = focusStripPacking('left', n, availW, availH, chromeX, chromeY, gap);
    // Below wins a tie: it was the layout before.
    return focusContentArea(left, aspect) > focusContentArea(below, aspect) ? left : below;
  }
  // The strip's arrows, and how far it is scrolled: `focusStripOffset` is
  // drawn, `focusStripTarget` is where it is heading.
  var focusStripKey = null, focusStripArrows = null;
  var focusStripOffset = 0, focusStripTarget = 0, focusStripFrame = 0;
  function focusStripArrowsOf(panes) {
    if (focusStripArrows && focusStripArrows.prev.parentElement === panes) return focusStripArrows;
    var make = function (direction) {
      var button = document.createElement('button');
      button.type = 'button';
      button.className = 'cv-strip-arrow cv-strip-' + direction;
      button.setAttribute('aria-label', direction === 'prev' ? 'Scroll to earlier views' : 'Scroll to later views');
      button.innerHTML = '<span class="cv-strip-glyph" aria-hidden="true">' +
        (direction === 'prev' ? '&#8249;' : '&#8250;') + '</span>';
      button.addEventListener('click', function () {
        var pack = lastFocusGrid && lastFocusGrid.pack;
        if (pack) scrollFocusStrip((direction === 'prev' ? -1 : 1) * pack.step);
      });
      panes.appendChild(button);
      return button;
    };
    focusStripArrows = { prev: make('prev'), next: make('next') };
    return focusStripArrows;
  }
  var lastFocusGrid = null;
  function focusStripMax(pack) {
    return pack && pack.scroll ? Math.max(0, pack.content - pack.view) : 0;
  }
  // Scrolls the strip by `delta` pixels, smoothly: each frame covers part of
  // the way left, so clicks in a row add up and the motion eases out.
  function scrollFocusStrip(delta) {
    var pack = lastFocusGrid && lastFocusGrid.pack;
    if (!pack || !pack.scroll) return;
    focusStripTarget = Math.max(0, Math.min(focusStripMax(pack), focusStripTarget + delta));
    var reduced = window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    if (reduced || typeof requestAnimationFrame !== 'function') {
      focusStripOffset = focusStripTarget;
      placeFocusStrip();
      return;
    }
    if (!focusStripFrame) focusStripFrame = requestAnimationFrame(stepFocusStrip);
  }
  function stepFocusStrip() {
    focusStripFrame = 0;
    var left = focusStripTarget - focusStripOffset;
    focusStripOffset = Math.abs(left) < 0.5 ? focusStripTarget : focusStripOffset + left * 0.22;
    placeFocusStrip();
    if (focusStripOffset !== focusStripTarget) {
      focusStripFrame = requestAnimationFrame(stepFocusStrip);
    } else {
      anchorComposition(singleActive);
    }
  }
  // Puts the thumbnails where the scroll has them. They share the strip's
  // grid cell; each is moved along it (the `translate` property, which leaves
  // `transform` to Enlarge's motion) and cut where it leaves the cell, so a
  // thumbnail at either end shows in part. Thumbnails a step or more outside
  // are not shown at all.
  function placeFocusStrip() {
    var last = lastFocusGrid, pack = last && last.pack;
    if (!pack) return;
    var left = pack.place === 'left';
    var lead = pack.scroll ? 0 : Math.floor((pack.view - pack.content) / 2);
    var index = 0;
    last.vis.forEach(function (p) {
      if (!p.pane || p.key === last.primaryKey) return;
      var at = lead + index++ * pack.step - focusStripOffset;
      var near = at + pack.thumb > -pack.step && at < pack.view + pack.step;
      var wasOff = p.pane.classList.contains('cv-strip-off');
      p.pane.classList.toggle('cv-strip-off', !near);
      if (!near) return;
      var pos = Math.round(at);
      p.pane.style.translate = left ? '0 ' + pos + 'px' : pos + 'px 0';
      var head = Math.max(0, -pos), tail = Math.max(0, pos + pack.thumb - pack.view);
      p.pane.style.clipPath = !head && !tail ? ''
        : left ? 'inset(' + head + 'px 0 ' + tail + 'px 0)'
          : 'inset(0 ' + tail + 'px 0 ' + head + 'px)';
      // A thumbnail hidden while its plot was last drawn shows it now.
      if (wasOff && (p._pendingSize || p._resizedUndrawn)) drawOnStage(p);
    });
    var arrows = focusStripArrows;
    if (arrows && arrows.prev.parentElement === last.panes && pack.scroll) {
      arrows.prev.disabled = focusStripTarget <= 0;
      arrows.next.disabled = focusStripTarget >= focusStripMax(pack);
    }
  }
  // The arrow keys scroll the strip of an enlarged view: left and right either
  // strip, up and down the one on the left.
  if (typeof document !== 'undefined' && document.addEventListener) {
    document.addEventListener('keydown', function (event) {
      if (!focusPanel || !lastFocusGrid || !lastFocusGrid.pack) return;
      var keys = lastFocusGrid.pack.place === 'left'
        ? { ArrowLeft: -1, ArrowUp: -1, ArrowRight: 1, ArrowDown: 1 }
        : { ArrowLeft: -1, ArrowRight: 1 };
      var step = keys[event.key];
      if (!step) return;
      var target = event.target;
      if (target && (target.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(target.tagName))) return;
      if (!lastFocusGrid.pack.scroll || !lastFocusGrid.panes.getClientRects().length) return;
      event.preventDefault();
      scrollFocusStrip(step * lastFocusGrid.pack.step);
    });
  }
  // The panes' grid for an enlarged panel, or the ordinary flow without one.
  function applyFocusGrid(panes, vis, primaryKey, pack, chromeX, chromeY, gap) {
    lastFocusGrid = { panes: panes, vis: vis, primaryKey: primaryKey, pack: pack,
      chromeX: chromeX, chromeY: chromeY, gap: gap };
    var arrows = pack && pack.scroll ? focusStripArrowsOf(panes)
      : (focusStripArrows && focusStripArrows.prev.parentElement === panes ? focusStripArrows : null);
    if (arrows) {
      arrows.prev.hidden = arrows.next.hidden = !(pack && pack.scroll);
    }
    if (!pack) {
      vis.forEach(function (p) {
        if (!p.pane) return;
        p.pane.style.gridColumn = p.pane.style.gridRow = '';
        p.pane.style.translate = p.pane.style.clipPath = '';
        p.pane.classList.remove('cv-strip-off');
      });
      panes.style.display = panes.style.gridTemplateColumns = panes.style.gridTemplateRows = '';
      panes.classList.remove('cv-focus-grid', 'cv-focus-left');
      if (focusStripFrame) cancelAnimationFrame(focusStripFrame);
      focusStripFrame = 0;
      focusStripKey = null;
      focusStripOffset = focusStripTarget = 0;
      return;
    }
    // A new enlarged view starts at the beginning of its strip; enlarging a
    // thumbnail of it keeps the strip where it is.
    if (focusStripKey === null) {
      focusStripOffset = focusStripTarget = 0;
    }
    focusStripKey = primaryKey;
    var max = focusStripMax(pack);
    focusStripTarget = Math.min(focusStripTarget, max);
    focusStripOffset = Math.min(focusStripOffset, max);
    var left = pack.place === 'left';
    // The strip: the thumbnails' cell, between the arrows when it scrolls.
    var strip = pack.scroll
      ? FOCUS_ARROW + 'px ' + pack.view + 'px ' + FOCUS_ARROW + 'px'
      : pack.view + 'px';
    var cell = pack.scroll ? '2' : '1';
    panes.classList.add('cv-focus-grid');
    panes.classList.toggle('cv-focus-left', left);
    panes.style.display = 'grid';
    panes.style.gridTemplateColumns = left
      ? (pack.ctxW + chromeX) + 'px ' + (pack.mainW + chromeX) + 'px'
      : strip;
    panes.style.gridTemplateRows = left
      ? strip
      : (pack.mainH + chromeY) + 'px ' + (pack.side + chromeY) + 'px';
    vis.forEach(function (p) {
      if (!p.pane) return;
      if (p.key === primaryKey) {
        p.pane.style.gridColumn = left ? '2' : '1 / -1';
        p.pane.style.gridRow = left ? '1 / -1' : '1';
        p.pane.style.translate = p.pane.style.clipPath = '';
        p.pane.classList.remove('cv-strip-off');
        return;
      }
      p.pane.style.gridColumn = left ? '1' : cell;
      p.pane.style.gridRow = left ? cell : '2';
    });
    if (arrows && pack.scroll) {
      var along = left ? 'gridRow' : 'gridColumn', across = left ? 'gridColumn' : 'gridRow';
      arrows.prev.style[along] = '1';
      arrows.next.style[along] = '3';
      arrows.prev.style[across] = arrows.next.style[across] = left ? '1' : '2';
    }
    placeFocusStrip();
  }
  function sectionGridRowOf(pack, index) {
    var rows = pack && pack.rowSizes;
    if (!rows) return null;
    for (var r = 0, seen = 0; r < rows.length; r++) {
      seen += rows[r].count;
      if (index < seen) return rows[r];
    }
    return rows[rows.length - 1];
  }

  // A layout the user changed (Wide / Square, the number of columns): the
  // panels are laid out and drawn once at their new size, then glide there
  // from where they were (FLIP: transform only, nothing drawn per frame).
  var LAYOUT_MS = 380, LAYOUT_EASE = 'cubic-bezier(.32, .72, 0, 1)';
  function flipLayout(change) {
    var before = morphReduced() ? [] : panels.filter(function (p) {
      return p.spaceId && p.pane && !p.pane.classList.contains('cv-hidden') &&
        typeof p.pane.animate === 'function';
    }).map(function (p) { return { pane: p.pane, rect: p.pane.getBoundingClientRect() }; });
    var result = change();
    before.forEach(function (item) {
      var pane = item.pane;
      if (!pane.isConnected || pane.classList.contains('cv-hidden')) return;
      var now = pane.getBoundingClientRect();
      if (!now.width || !now.height || !item.rect.width || !item.rect.height) return;
      var dx = item.rect.left - now.left, dy = item.rect.top - now.top;
      var sx = item.rect.width / now.width, sy = item.rect.height / now.height;
      if (Math.abs(dx) < 1 && Math.abs(dy) < 1 &&
          Math.abs(sx - 1) < 0.01 && Math.abs(sy - 1) < 0.01) return;
      pane.animate([
        { transformOrigin: '0 0',
          transform: 'translate(' + dx + 'px, ' + dy + 'px) scale(' + sx + ', ' + sy + ')' },
        { transformOrigin: '0 0', transform: 'none' }
      ], { duration: LAYOUT_MS, easing: LAYOUT_EASE });
    });
    return result;
  }

  // ---- the sidebar sliding ------------------------------------------------
  // While the sidebar opens or closes (motion.js, 'cerebro:sidebar-move') the
  // workspace widens or narrows on every frame. Resizing the canvases then
  // would clear and redraw every one of them, background picture included, on
  // every frame: flicker, and a slide that stutters. Instead each pane follows
  // the width it will have, and its canvases show what they last drew:
  // stretched across for a plot that fills its panel, kept at size (centred by
  // .cv-canvas-wrap) where the geometry must not distort -- a spatial section,
  // a square plot. One real resize, crisp, when the slide has landed.
  var sidebarGlide = null;
  function panelLayers(p) {
    return [p.canvas, p.underlayCanvas, p.interactionCanvas, p.gpuCanvas]
      .filter(Boolean);
  }
  function glideStart() {
    sidebarGlide = null;
    if (!D || !panels.length) return;
    var host = panels[0].pane && panels[0].pane.parentElement;
    if (!host || !host.offsetParent) return;
    var gap = parseFloat(getComputedStyle(host).columnGap) || 0;
    sidebarGlide = {
      host: host, hostW: host.getBoundingClientRect().width, gap: gap,
      items: panels.filter(function (p) {
        return p.spaceId && p.pane && !p.pane.classList.contains('cv-hidden');
      }).map(function (p) {
        var space = spaceById[p.spaceId];
        return {
          p: p, paneW: p.pane.getBoundingClientRect().width, W: p.W,
          stretch: !keepPlotsSquare && !(space && (space._preserveAspect ||
            isSpatialSpace(space)))
        };
      })
    };
  }
  function glideFrame() {
    var g = sidebarGlide;
    if (!g || !g.hostW) return;
    var ratio = g.host.getBoundingClientRect().width / g.hostW;
    if (!(ratio > 0)) return;
    g.items.forEach(function (item) {
      // Gaps keep their width; the 2 px spare keeps a row from wrapping.
      var paneW = Math.max(40, Math.floor((item.paneW + g.gap) * ratio - g.gap - 2));
      item.p.pane.style.width = paneW + 'px';
      item.p.pane.style.flexBasis = paneW + 'px';
      if (!item.stretch) return;
      var canvasW = Math.max(20, item.W + paneW - item.paneW) + 'px';
      panelLayers(item.p).forEach(function (canvas) { canvas.style.width = canvasW; });
    });
  }
  function glideEnd() {
    var g = sidebarGlide;
    sidebarGlide = null;
    if (!g || !D) return;
    _layoutKey = null;
    resizeAll();
  }
  if (typeof window !== 'undefined' && window.addEventListener) {
    window.addEventListener('cerebro:sidebar-move', function (event) {
      var phase = event.detail && event.detail.phase;
      if (phase === 'start') glideStart();
      else if (phase === 'end') glideEnd();
    });
  }

  // `ifChanged` (the ResizeObserver): leave canvases untouched, and do not
  // draw, when no panel's size changes. Assigning a canvas size clears it.
  function resizeAll(ifChanged) {
    if (!D || !panels.length) return false;
    var panes = panels[0].pane && panels[0].pane.parentElement;
    if (!panes) return false;
    var vis = panels.filter(function (p) { return p.spaceId; });
    var k = vis.length;
    if (!k) return false;
    var availW = panes.clientWidth;
    if (availW < 20) return false;           // tab still hidden; observer re-runs
    // Controls above the panes can render after the first pass (a selector row,
    // a wrapped legend) and push the panes down without resizing any element
    // the observer watches, which left them sized for a window taller than the
    // one they sit in. The page itself grows then, so watch it as well; the
    // layout key makes a pass that finds nothing new cost almost nothing.
    var page = panes.closest('.tab-pane');
    if (resizeObserver && page && !page._cvResizeObserved) {
      page._cvResizeObserved = true;
      resizeObserver.observe(page);
    }
    var key = layoutInputs(panes);
    var headerChrome = gridOverhead(vis);
    var passKey = _layoutKey, pass = _layoutPass, passHeader = _layoutHeader;
    if (key === _layoutKey) {
      // The corrective pass exists for a pane header that wrapped because the
      // last pass narrowed the plot. With the header unchanged there is
      // nothing to correct, and repeating the pass only redraws every canvas.
      if (_layoutPass >= 2 || headerChrome === _layoutHeader) return false;
      _layoutPass++;
    } else {
      _layoutKey = key;
      _layoutPass = 1;
    }
    _layoutHeader = headerChrome;
    // CSS owns the flex layout. Read its actual gap so the width calculation
    // cannot drift from the browser and push the last pane onto a new row.
    var gap = parseFloat(getComputedStyle(panes).columnGap) || 0;
    // Each pane is border-box with 8px padding + 1px border, so its content is
    // 18px narrower than its column track. The canvas takes that full width;
    // height is still fitted to the viewport by the existing overview logic.
    var chromeX = 18;
    var firstPane = vis[0] && vis[0].pane;
    var overhead = headerChrome;
    var scrollHost = panes.closest('.content-wrapper');
    var bottomPad = scrollHost
      ? (parseFloat(getComputedStyle(scrollHost).paddingBottom) || 0) : 0;
    var availH = Math.floor(
      visibleHeight(scrollHost) - contentTop(panes, scrollHost) - bottomPad -
      2 * VIEWPORT_GUTTER
    );
    // Panes are sized to fill the row exactly, so a classic scrollbar that
    // appears after this pass (the grid itself makes the page taller) would
    // push the last pane onto a new row. Keep its width free up front.
    var usableW = (panes.getBoundingClientRect().width || availW) -
      scrollbarReserve(scrollHost);

    // Overview is a genuine two-dimensional fit: try every possible column
    // count and choose the one that maximises a balanced cell. If there are so
    // many panels that the result would be unreadable, retain the 250px floor
    // and let the workspace scroll instead of reducing plots to thumbnails.
    var phoneGrid = usableW < PHONE_GRID_WIDTH;
    var minSide = phoneGrid ? PHONE_MIN_SIDE : PANEL_MIN_SIDE;
    var askedCols = gridColumnsChoice(k) ||
      (phoneGrid && !focusPanel && k > 1 ? 2 : null);
    var overview = !focusPanel
      ? bestOverviewGrid(k, usableW, Math.max(1, availH), chromeX, overhead, gap,
        minSide, askedCols)
      : null;
    var availableCols = Math.max(1,
      Math.floor((usableW + gap) / (minSide + chromeX + gap)));
    if (!sectionGridActive()) {
      limitColumnsChoices(
        document.getElementById(singleActive ? singleActive + '_split_columns' : 'coordviews_columns'),
        Math.min(k, availableCols));
    }
    var cols = focusPanel
      ? Math.max(1, Math.min(k + 1, availableCols))
      : Math.max(1, Math.min(overview ? overview.cols : 1, availableCols));
    // Several panels without a primary one (the Spatial grid, Linked views,
    // Gene expression's separate panels and channels) fill the window by rows
    // (sectionGridPacking()); in Square they are squares.
    var gridPack = !focusPanel && k > 1
      ? sectionGridPacking(k, usableW, Math.max(1, availH), chromeX, overhead, gap,
        sectionGridActive() ? sectionGridAspect() : panelsAspect(vis),
        askedCols, !sectionGridActive(), minSide, keepPlotsSquare)
      : null;
    if (gridPack) cols = gridPack.cols;
    var single = cols === 1;
    // Whole pixels that never add up to more than the container: a row filled
    // to the last fraction of a pixel wraps its final pane when the container
    // is a fraction narrower. The pixels left over go one each to the first
    // panes of a row, so the row still ends at the container's edge.
    var rowW = Math.floor(usableW - (cols - 1) * gap);
    var colW = Math.floor(rowW / cols);
    var colExtra = rowW - colW * cols;
    var side = focusPanel
      ? Math.max(minSide, Math.floor(colW - chromeX))
      : Math.max(minSide, overview ? overview.side : 0);
    if (single && side + chromeX > usableW) {
      side = Math.max(150, usableW - chromeX);
    }
    // A lone/focused card should use the available HEIGHT as well as width.
    // Without this cap a wide monitor produced a 1200px square that continued
    // far below the viewport. Multi-card grids deliberately keep the 250px
    // width floor and may scroll vertically; a focused lens is still capped
    // unless that would make it smaller than its persistent context lenses.
    var focusSide = side;
    if (focusPanel && cols > 1) {
      focusSide = Math.floor((side + chromeX) * 2 + gap - chromeX);
    }
    if (single || focusPanel) {
      var focusObj = null;
      vis.forEach(function (p) { if (p.key === focusPanel) focusObj = p; });
      firstPane = (focusObj || vis[0]) && (focusObj || vis[0]).pane;
      var canvas = (focusObj || vis[0]) && (focusObj || vis[0]).canvas;
      overhead = firstPane && canvas
        ? Math.max(0, firstPane.offsetHeight - canvas.clientHeight) : 58;
      scrollHost = panes.closest('.content-wrapper');
      bottomPad = scrollHost
        ? (parseFloat(getComputedStyle(scrollHost).paddingBottom) || 0) : 0;
      availH = Math.floor(
        visibleHeight(scrollHost) - contentTop(panes, scrollHost) - bottomPad - 8
      );
      if (availH > 0) {
        if (focusPanel) {
          focusSide = Math.min(focusSide, Math.max(minSide, availH - overhead));
          // Focus hierarchy wins over one-viewport packing. When the controls
          // and cohort bar leave little height, squeezing the primary below its
          // context reverses the meaning of the layout; let the page scroll.
          focusSide = Math.max(
            focusSide,
            Math.min(Math.floor((side + chromeX) * 2 + gap - chromeX),
              Math.round(side * 1.4))
          );
        } else {
          side = Math.min(side, Math.max(minSide, availH - overhead));
        }
      }
    }
    var focusPack = null;
    if (focusPanel && k > 1 && availH > 0) {
      var focusAspect = 1;
      if (!keepPlotsSquare) {
        focusAspect = sectionGridActive() ? sectionGridAspect()
          : (panelsAspect(vis.filter(function (p) { return p.key === focusPanel; }))[0] || 1);
      }
      // A phone's panels sit far down a page that scrolls: fitting the enlarged
      // one to what is left of the window would flatten it, so it gets the
      // height of a near-square plot instead.
      var packH = phoneGrid ? Math.max(availH, Math.round(usableW * 1.6)) : availH;
      focusPack = focusGridPacking(k - 1, usableW, packH, chromeX, overhead, gap, focusAspect);
    }
    applyFocusGrid(panes, vis, focusPanel, focusPack, chromeX, overhead, gap);
    // Explicit tracks consume all available width. In the default fluid mode,
    // canvases also consume their row's share of available height. Square mode
    // constrains both dimensions to the shorter side.
    var rows = Math.ceil(k / cols);
    var panelHeight = gridPack ? gridPack.height : Math.max(
      minSide,
      Math.floor((availH - (rows - 1) * gap) / rows - overhead)
    );
    var panelWidth = Math.max(150, Math.floor(colW - chromeX));
    var primaryWidth = cols > 1
      ? Math.max(panelWidth, Math.floor(colW * 2 + gap - chromeX))
      : panelWidth;
    var resized = false;
    stagePanels = k;
    var stageOff = vis.map(function (p) { return offStage(p); });
    if (!observeStagePanels(vis) && scrollHost && !scrollHost._cvStageWired &&
        scrollHost.addEventListener) {
      scrollHost._cvStageWired = true;
      scrollHost.addEventListener('scroll', onStageScroll, { passive: true });
    }
    vis.forEach(function (p, index) {
      var primary = !!focusPanel && p.key === focusPanel;
      var extra = !focusPanel && cols > 1 && index % cols < colExtra ? 1 : 0;
      var width = primary ? primaryWidth : panelWidth + extra;
      var height = primary ? focusSide : (focusPanel ? side : panelHeight);
      var paneWidth = primary ? primaryWidth + chromeX : colW + extra;
      // A Spatial grid row sizes its own panels (sectionGridPacking()).
      var gridRow = !primary && sectionGridRowOf(gridPack, index);
      if (gridRow) {
        width = gridRow.width; height = gridRow.height;
        paneWidth = gridRow.width + chromeX;
      }
      // An enlarged view's grid sizes its panels (focusGridPacking()).
      if (focusPack) {
        width = primary ? focusPack.mainW : focusPack.ctxW;
        height = primary ? focusPack.mainH : focusPack.side;
        paneWidth = width + chromeX;
      }
      if (p.pane) {
        p.pane.style.flexBasis = paneWidth + 'px';
        p.pane.style.width = paneWidth + 'px';
        p.pane.style.height = '';
      }
      // The pane chrome is measured around the canvas drawn before, so the
      // check after a page is shown can differ by a pixel or two from the
      // fit just drawn. That is no reason to draw every point again.
      if (ifChanged && p.W === width && Math.abs(p.H - height) <= 2 &&
          p._dpr === (window.devicePixelRatio || 1)) return;
      resized = true;
      // Not on stage: sized and drawn when it comes near.
      if (stageOff[index]) {
        p._pendingSize = [width, height];
        p._resizedUndrawn = true;
        return;
      }
      resizePanel(p, width, height);
    });
    // A panel resized while drawing was deferred is blank: draw it now.
    if (ifChanged && !resized && !vis.some(function (p, index) {
      return p._resizedUndrawn && !stageOff[index];
    })) {
      // Nothing was redrawn, so this check does not use up a layout pass.
      _layoutKey = passKey; _layoutPass = pass; _layoutHeader = passHeader;
      return false;
    }
    if (!psSeeded) autoPointSize();
    // Visibility of focus affordances depends on how many linked lenses remain.
    updateFocusButtons();
    drawAll();
    // The panels were told apart before the layout settled: draw, next frame,
    // those that turn out to be near.
    onStageScroll();
    if ((sel && sel.size) || (pick != null && nicheSet)) renderSelbar();
    anchorComposition(singleActive);
    // Layout advice uses canvas CSS dimensions, never the spread of the cells.
    var hintView = singleActive && singleView(singleActive);
    var hintId = singleActive || 'linked';
    var hintPanels = vis.filter(function (p) {
      var space = spaceById[p.spaceId];
      var name = hintView ? hintView.meta && hintView.meta.space_label : space && space._projectionName;
      return space && !space.z && (hintId === 'trajectory_projection' ||
          (hintId === 'spatial_projection' && isSpatialSpace(space)) ||
          /umap/i.test(String(name || '')));
    });
    window.dispatchEvent(new CustomEvent('cerebro:plot-layout', { detail: {
      id: hintId, dataset_context: currentDatasetContext(), square: keepPlotsSquare,
      eligible: hintPanels.length > 0,
      wide: hintPanels.some(function (p) { return p.W > 0 && p.H > 0 && p.W / p.H > 1.6; })
    } }));
    return true;
  }

  // ---- receive the bundle --------------------------------------------------
  // Blank the workspace when the current data set has nothing to link. Every
  // element that could still be showing the PREVIOUS data set is cleared —
  // canvases, legend, readout, selection bar — including the server-side
  // selection that drives the selected-cell plot and table, which would
  // otherwise describe cells from a data set no longer on screen.
  function showUnavailable(msg) {
    closeCard(); cardMeta = null;
    unpinTip();
    D = null; spaceById = {}; sel = null; selectionSource = null;
    selectionSourceSpace = null;
    pick = null; nicheSet = null;
    hoverCell = null; focusPanel = null;
    hidden = new Set(); groupFilter = {}; deferredColorRequest = null;
    panels.forEach(function (p) {
      p.spaceId = null; p.sx = null; p.sy = null; p.ok = null;
      p.gpuTransformOnly = false;
      p.lasso = null; p.lassoData = null; p.view = null;
      p.miniBg = null; p.miniUnit = null;
      if (p.mini) p.mini.classList.remove('is-on');
      if (p.ctx) p.ctx.clearRect(0, 0, p.W, p.H);
      if (p.interactionCtx) p.interactionCtx.clearRect(0, 0, p.W, p.H);
      hideGpu(p);
      if (p.pane) p.pane.classList.add('cv-hidden');
    });
    var meta = $('cv-meta');
    if (meta) {
      meta.textContent = msg ||
        'This data set has no dimensional reduction to link its modalities on.';
    }
    var L = $('cv-legend'); if (L) L.innerHTML = '';
    var C = $('cv-cbar'); if (C) C.style.display = 'none';
    var R = $('cv-readout');
    if (R) {
      R.innerHTML = '';
      R.style.display = 'none';
    }
    ['cv-workspace-guide', 'cv-selbar', 'cv-selactions', 'cv-shown', 'cv-trekker-ctl',
      'cv-tk-insights', 'cv-clone-layout-ctl'].forEach(function (id) {
      var el = $(id); if (el) el.style.display = 'none';
    });
    setTrekkerSettingsVisible(false);
    setTrekkerInsightsOpen(false);
    closeMore();
    reportSelection();
  }

  function applyColorPatch(patch) {
    if (!D || !patch || !datasetMessageFresh(patch) ||
        !sameDatasetContext(patch.dataset_context, D.dataset_context)) return false;
    // The server sends the palette again after the supplement; an unchanged
    // palette must not draw every panel again.
    var changed = false;
    ['groups', 'cat_extra'].forEach(function (kind) {
      var update = patch[kind] || {};
      var target = D[kind] || {};
      Object.keys(update).forEach(function (name) {
        if (!target[name] || !Array.isArray(update[name])) return;
        var colors = update[name].map(cssColor), old = target[name].colors;
        if (old && old.length === colors.length &&
            colors.every(function (c, i) { return c === old[i]; })) return;
        target[name].colors = colors;
        changed = true;
      });
    });
    if (changed) { renderLegend(); drawAll(); }
    return true;
  }

  // ---- single-view adapter ------------------------------------------------
  // Dedicated pages keep their existing R data preparation and controls, but
  // mount this workspace's panel surface and renderer. Only one dashboard tab
  // is visible at a time, so one physical surface can serve every page without
  // duplicating canvases, listeners or viewport state machines.
  var rebuildingBase = false;
  function singleHost(id) {
    return document.getElementById(id + '_cell_view_host');
  }
  function visibleSingleId() {
    // Toolbar buttons share the data attribute, while an empty active host still
    // has a client rect before the shared canvas is mounted into it.
    var hosts = document.querySelectorAll('.cerebro-cell-view-host[data-cell-view-id]');
    for (var i = 0; i < hosts.length; i++) {
      if (hosts[i].getClientRects().length) return hosts[i].dataset.cellViewId;
    }
    return null;
  }
  function rememberSurfaceHome() {
    if (surfaceHome) return;
    var legend = $('cv-legend'), cbar = $('cv-cbar');
    var insights = $('cv-tk-insights');
    var panes = document.querySelector('#coordviews .cv-panes') ||
      document.querySelector('.coordviews-page .cv-panes');
    if (!panes) return;
    surfaceHome = {
      panes: panes, panesParent: panes.parentNode, panesNext: panes.nextSibling,
      legend: legend, legendParent: legend && legend.parentNode,
      legendNext: legend && legend.nextSibling,
      cbar: cbar, cbarParent: cbar && cbar.parentNode,
      cbarNext: cbar && cbar.nextSibling,
      insights: insights, insightsParent: insights && insights.parentNode,
      insightsNext: insights && insights.nextSibling
    };
  }
  function restoreNode(node, parent, next) {
    if (!node || !parent || node.parentNode === parent) return;
    parent.insertBefore(node, next && next.parentNode === parent ? next : null);
  }
  function restoreLinkedSurface() {
    if (!surfaceHome) return;
    // A specialist network may have disabled this shared canvas in static mode.
    // Linked views always restores its zoom and selection controls.
    panels.forEach(function (panel) {
      if (panel.canvas) panel.canvas.style.pointerEvents = '';
      if (panel.pane) panel.pane.classList.remove('cv-pane-static');
    });
    restoreNode(surfaceHome.panes, surfaceHome.panesParent, surfaceHome.panesNext);
    restoreNode(surfaceHome.cbar, surfaceHome.cbarParent, surfaceHome.cbarNext);
    restoreNode(surfaceHome.legend, surfaceHome.legendParent, surfaceHome.legendNext);
    restoreNode(
      surfaceHome.insights,
      surfaceHome.insightsParent,
      surfaceHome.insightsNext
    );
  }
  function singleInteractionConfig(view) {
    var config = view && view.extra && view.extra.interaction;
    var threshold = Number(config && config.static_above);
    return isFinite(threshold) && threshold >= 0
      ? { threshold: threshold } : null;
  }
  // The number of points of a payload or view, without naming them:
  // singlePayloadCells() makes a string of every key (a second for the 3.9
  // million cells of the Allen atlas).
  function singlePayloadCount(payload) {
    var count = Number(payload && payload.data && payload.data.n);
    if (isFinite(count)) return count;
    var keys = payload && payload.data && payload.data.selection_key;
    if (!Array.isArray(keys) || !keys.length) return 0;
    if (!Array.isArray(keys[0])) return keys.length;
    return keys.reduce(function (total, group) { return total + (group ? group.length : 0); }, 0);
  }
  function singleInteractionRecommendedStatic(view) {
    var config = singleInteractionConfig(view);
    return !!config && singlePayloadCount(view) > config.threshold;
  }
  function singleInteractionIsStatic() {
    var view = singleActive && singleView(singleActive);
    return singleInteractionRecommendedStatic(view) &&
      view.interactionEnabled !== true;
  }
  function updateSingleInteractionMode() {
    var view = singleActive && singleView(singleActive);
    var host = singleActive && singleHost(singleActive);
    if (!view || !host) return;
    var recommended = singleInteractionRecommendedStatic(view);
    var isStatic = recommended && view.interactionEnabled !== true;
    var count = recommended ? singlePayloadCount(view) : 0;
    host.classList.toggle('cv-static-performance', isStatic);
    var notice = host.querySelector('.cv-performance-mode');
    if (notice) {
      notice.hidden = !recommended;
      var message = notice.querySelector('.cv-performance-mode-text');
      if (message) {
        message.textContent = isStatic
          ? 'Performance mode: ' + count.toLocaleString() +
            ' nodes are shown as a static network.'
          : 'Interaction enabled for this ' + count.toLocaleString() +
            '-node network.';
      }
      var button = notice.querySelector('button');
      if (button) {
        button.textContent = isStatic ? 'Enable interaction' : 'Use static mode';
        button.setAttribute('aria-pressed', isStatic ? 'false' : 'true');
      }
    }
    panels.forEach(function (panel) {
      if (panel.canvas) panel.canvas.style.pointerEvents = isStatic ? 'none' : '';
      if (panel.pane) panel.pane.classList.toggle('cv-pane-static', isStatic);
    });
    if (isStatic) {
      panels.forEach(function (panel) {
        panel.drag = false; panel.panning = false; panel.orbiting = false;
        var tip = $(panel.tipId); if (tip) tip.style.opacity = 0;
      });
      setHoverCell(null);
    }
  }
  function toggleSingleInteraction() {
    var view = singleActive && singleView(singleActive);
    if (!view || !singleInteractionRecommendedStatic(view)) return;
    view.interactionEnabled = singleInteractionIsStatic();
    updateSingleInteractionMode();
  }
  function resetSingleViews() {
    restoreLinkedSurface();
    singleAuxCache = {};
    Object.keys(singleViews).forEach(function (cacheKey) {
      var view = singleViews[cacheKey];
      if (view && view._auxTimer) clearTimeout(view._auxTimer);
      if (view) { view._auxTimer = null; view._auxPending = null; }
    });
    singleViews = {}; singleActive = null;
    singleRequests.clear();
    singleSpaceIds = []; singleSpaceModes = {}; singleGridSpaces = []; singleGridExtras = [];
    singleIndexCells = null; singleIndexMap = null;
    linkedState = null;
    singleTiming = Object.create(null);
    singleResourceDescriptors.clear();
    singleDefaultResourceNames.clear();
    singleCategoryResourceDescriptors.clear();
  }
  function markSingleHosts(phase, context) {
    var hosts = document.querySelectorAll('[data-cell-view-id]');
    Array.prototype.forEach.call(hosts, function (host) {
      host.dataset.renderState = phase || 'idle';
      if (context) {
        host.dataset.datasetEpoch = String(context.epoch);
        host.dataset.datasetKey = String(context.dataset_key);
        host.dataset.renderGeneration = String(context.generation);
      } else {
        delete host.dataset.datasetEpoch;
        delete host.dataset.datasetKey;
        delete host.dataset.renderGeneration;
      }
      if (phase !== 'ready') {
        delete host.dataset.backgroundIdentity;
        delete host.dataset.pointCount;
      }
    });
  }
  function invalidateDatasetViewState(detail) {
    setLinkedPresentationReady(false);
    resetSingleViews();
    clearStaticResourceCaches();
    // Deferred image keys include the exact generation; retired entries cannot
    // be reused, even when the same dataset is selected again.
    assetCache = Object.create(null);
    pendingAssets.clear();
    _fldCacheD = null; _fldCacheVal = null;
    Object.keys(spaceById || {}).forEach(function (spaceId) {
      var space = spaceById[spaceId];
      if (!space) return;
      space._imgToken = ++imgToken;
      space._imgEl = null;
      space._imgReady = false;
    });
    imgToken++;
    imgStates = {};
    imgChoice = {};
    geneWanted = null;
    pendingColorPatch = null;
    progressiveRequestedKey = null;
    deferredLinkedSupplements = [];
    linkedBundle = null;
    sel = null;
    selectionSource = null;
    selectionSourceSpace = null;
    pick = null;
    hoverCell = null;
    D = null;
    dataShown = null;
    spaceById = {};
    selectedSpatial = [];
    activeSpatialId = null;
    spatialTemplate = null;
    markSingleHosts(
      detail && detail.phase === 'ready'
        ? 'waiting'
        : detail && detail.phase || 'pending',
      detail && detail.dataset_context || currentDatasetContext()
    );
    showUnavailable(
      detail && detail.phase === 'error'
        ? 'This data set could not be loaded.'
        : 'Loading data set…'
    );
  }
  function mountSingleSurface(id) {
    rememberSurfaceHome();
    var host = singleHost(id), surface = host && host.querySelector('.cerebro-cell-view-surface');
    if (!surface || !surfaceHome) return false;
    surface.innerHTML = '';
    var legend = document.createElement('div');
    legend.className = 'cerebro-cell-view-legend';
    var performanceMode = document.createElement('div');
    performanceMode.className = 'cv-performance-mode';
    performanceMode.hidden = true;
    var performanceText = document.createElement('span');
    performanceText.className = 'cv-performance-mode-text';
    var performanceButton = document.createElement('button');
    performanceButton.type = 'button';
    performanceButton.className = 'btn btn-xs btn-default';
    performanceButton.addEventListener('click', toggleSingleInteraction);
    performanceMode.appendChild(performanceText);
    performanceMode.appendChild(performanceButton);
    surface.appendChild(performanceMode);
    surface.appendChild(legend); surface.appendChild(surfaceHome.panes);
    if (surfaceHome.legend) legend.appendChild(surfaceHome.legend);
    if (surfaceHome.cbar) legend.appendChild(surfaceHome.cbar);
    var insightsHost = document.getElementById(id.replace(/_projection$/, '') +
      '_shared_insights');
    if (insightsHost && surfaceHome.insights) {
      insightsHost.appendChild(surfaceHome.insights);
    }
    return true;
  }
  function singleIndex() {
    var cells = D && D.cells;
    if (cells === singleIndexCells && singleIndexMap) return singleIndexMap;
    var out = new Map();
    if (Array.isArray(cells)) {
      cells.forEach(function (cell, i) { out.set(String(cell), i); });
    }
    singleIndexCells = cells; singleIndexMap = out;
    return singleIndexMap;
  }
  // True when `keys` name the view's cells one for one in order and the cells
  // are every canonical cell, so each key's position is its own index and the
  // barcode Map (a second of work for a million cells) is not needed. The
  // comparison is one pass of string identity checks.
  function keysAreViewCells(keys) {
    var cells = D && D.cells;
    if (D.rows !== 'all' || !Array.isArray(keys) || !Array.isArray(cells) ||
        keys.length !== cells.length) return false;
    for (var i = 0; i < keys.length; i++) {
      if (keys[i] !== cells[i]) return false;
    }
    return true;
  }
  function emptyVector(value) {
    return new Array(D && (D.n || (D.cells || []).length) || 0).fill(value);
  }
  function singlePayloadCells(payload) {
    var keys = payload && payload.data && payload.data.selection_key;
    if (!Array.isArray(keys)) return [];
    if (!keys.length || !Array.isArray(keys[0])) {
      // Names read from a cell-name resource are strings already: copying
      // the 3.9 million of the Allen atlas took 0.3 s. Nothing writes D.cells.
      for (var at = 0; at < keys.length; at++) {
        if (typeof keys[at] !== 'string') return keys.map(String);
      }
      return keys;
    }
    return keys.reduce(function (cells, group) {
      return cells.concat((group || []).map(String));
    }, []);
  }
  // The canonical (metadata) rows of the points, in the order of
  // singlePayloadCells(): 'all' when the points are every cell in order, null
  // when the payload names its cells only by key.
  function singlePayloadRows(rows, groups, n) {
    if (rows === 'all') return 'all';
    if (rows == null) return null;
    var flat = rows;
    if (ArrayBuffer.isView(groups) && groups.length === n) {
      flat = CBViewState.canonicalAuxValues(rows, groups, -1);
    } else if (rows.length && typeof rows[0] !== 'number') {
      flat = [];
      for (var g = 0; g < rows.length; g++) {
        var group = rows[g] || [];
        for (var i = 0; i < group.length; i++) flat.push(group[i]);
      }
    }
    return flat && flat.length === n ? flat : null;
  }
  function singlePayloadBundle(id, payload) {
    var cells = singlePayloadCells(payload);
    var n = Number(payload.data && payload.data.n) || cells.length;
    var identity = payload.datasetIdentity || {};
    return {
      dataset_id: payload.dataset_context.dataset_key,
      dataset_context: payload.dataset_context,
      dataset_generation: payload.dataset_context.generation,
      dataset_fingerprint: identity.cell_fingerprint || '',
      cells: cells,
      rows: cells.length === n
        ? singlePayloadRows(payload.data && payload.data.selection_rows, null, n)
        : null,
      n: n,
      groups: {},
      cat_extra: {},
      fields: {},
      projections: {},
      spaces: []
    };
  }
  function sharedBase() {
    var identity = window.cerebroSavedViewDataset || {};
    window.CerebroSharedDatasetState = window.CBViewState.sharedBase(
      window.CerebroSharedDatasetState,
      String(identity.cell_fingerprint || ''),
      Number(identity.cell_count) || 0,
      String(identity.cell_order_fingerprint || '')
    );
    return window.CerebroSharedDatasetState;
  }
  function cacheSharedProjection(name, space, n) {
    var base = sharedBase();
    if (!name || !space || !base.datasetFingerprint || !base.orderFingerprint ||
        base.cellCount !== n ||
        !space.x || space.x.length !== n || !space.y || space.y.length !== n) return;
    var previous = base.projections[name];
    var sameCoordinates = !!(previous && previous.x === space.x &&
      previous.y === space.y && (previous.z || null) === (space.z || null));
    if (previous && !sameCoordinates) {
      delete base.gpuPositions[name];
    }
    var cachedUnit = sameCoordinates ? previous.unit : null;
    if (cachedUnit && !space._unit) space._unit = cachedUnit;
    base.projections[name] = {
      x: space.x,
      y: space.y,
      z: space.z || null,
      unit: cachedUnit,
      gpuPositionCount: sameCoordinates ? previous.gpuPositionCount : null
    };
    if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      Shiny.setInputValue('coordviews_shared_base', {
        dataset_context: currentDatasetContext(),
        dataset_fingerprint: base.datasetFingerprint,
        cell_count: base.cellCount,
        canonical_order_id: base.orderFingerprint,
        projection: name
      }, { priority: 'event' });
    }
  }
  function reuseSharedProjection(bundle) {
    var name = bundle && bundle.shared_projection;
    var base = name && sharedBase();
    var cached = window.CBViewState.sharedProjection(
      base, name, bundle && bundle.n
    );
    var projection = bundle && bundle.projections && bundle.projections[name];
    if (!cached || !projection) return bundle;
    projection.x = cached.x; projection.y = cached.y;
    if (cached.z) projection.z = cached.z;
    return bundle;
  }
  function reuseSharedSingleProjection(message) {
    var name = message && message.shared_projection;
    if (!name) return message;
    var data = message.data || {};
    var cached = window.CBViewState.sharedProjection(
      sharedBase(), name, Number(data.n) || 0
    );
    if (!cached) return null;
    data.x = cached.x; data.y = cached.y;
    if (cached.z) data.z = cached.z;
    message.data = data;
    return message;
  }
  function resourceCacheKey(resource, suffix) {
    return String(resource.url) + ':' + String(resource.checksum || '') +
      (suffix ? ':' + suffix : '');
  }
  // `gunzip`: the file itself is gzip-compressed (not a Content-Encoding).
  function fetchCachedResource(resource, cache, label, suffix, decode, gunzip) {
    var key = resourceCacheKey(resource, suffix);
    var pending = cache.get(key);
    var cacheHit = !!pending;
    if (!pending) {
      var downloadStarted = performance.now();
      pending = window.fetch(String(resource.url), {
        credentials: 'same-origin', cache: 'force-cache'
      }).then(function (response) {
        if (!response.ok) throw new Error(label + ' request failed');
        return gunzip ? new Response(
          response.body.pipeThrough(new DecompressionStream('gzip'))
        ).arrayBuffer() : response.arrayBuffer();
      }).then(function (buffer) {
        var downloadedAt = performance.now();
        // `decode` may answer later (cell names are decoded a slice at a time).
        return Promise.resolve(decode(buffer)).then(function (decoded) {
          return Object.assign(decoded, {
            downloadMs: downloadedAt - downloadStarted,
            decodeMs: performance.now() - downloadedAt
          });
        });
      });
      cache.set(key, pending);
      pending.catch(function () {
        // A failed old request must not evict a new generation's same-URL fetch.
        if (cache.get(key) === pending) cache.delete(key);
      });
    }
    var started = performance.now();
    // The decoded entry is shared by every caller; timings are per call.
    return pending.then(function (entry) {
      return Object.assign({}, entry, {
        fetchMs: performance.now() - started, cacheHit: cacheHit
      });
    });
  }
  // Canonical cell names (canonical-cell-names-v1): NUL-terminated UTF-8
  // strings in canonical order, downloaded once and shared by every view of
  // the data set. A view's aux message then carries canonical indices.
  var cellNamesResourceCache = new Map();
  // The names of a NUL-terminated UTF-8 buffer, decoded a few milliseconds at a
  // time in slices cut after a NUL (a name never straddles two): the 3.9
  // million names of the Allen atlas took 0.6 to 0.77 s in one task, the longest
  // frame of opening the grid.
  function decodeCellNames(buffer) {
    var bytes = new Uint8Array(buffer), names = [], at = 0, SLICE = 1 << 20;
    var first = new TextDecoder('utf-8');
    // Only the start of the file may hold a byte-order mark.
    var later = new TextDecoder('utf-8', {ignoreBOM: true});
    return new Promise(function (resolve, reject) {
      function step() {
        var began = performance.now();
        try {
          while (at < bytes.length) {
            var end = Math.min(bytes.length, at + SLICE);
            if (end < bytes.length) {
              end = bytes.indexOf(0, end);
              end = end < 0 ? bytes.length : end + 1;
            }
            var part = (at === 0 ? first : later).decode(bytes.subarray(at, end)).split('\0');
            part.pop();
            for (var i = 0; i < part.length; i++) names.push(part[i]);
            at = end;
            if (at < bytes.length && performance.now() - began > 8) {
              setTimeout(step, 0);
              return;
            }
          }
          resolve(names);
        } catch (error) {
          reject(error);
        }
      }
      step();
    });
  }
  function fetchCellNames(resource, identity) {
    if (!resource || resource.protocol !== 'canonical-cell-names-v1' ||
        !resource.url || !canonicalResourceIdentityMatches(resource, identity)) {
      return Promise.reject(new Error('Cell names identity mismatch'));
    }
    var n = Number(resource.cells);
    return fetchCachedResource(
      resource, cellNamesResourceCache, 'Cell names', '',
      function (buffer) {
        if (Number(resource.bytes) && buffer.byteLength !== Number(resource.bytes)) {
          throw new Error('Cell names byte count mismatch');
        }
        return decodeCellNames(buffer).then(function (names) {
          if (names.length !== n) throw new Error('Cell names length mismatch');
          return {names: names};
        });
      },
      resource.encoding === 'gzip'
    );
  }
  // The cell names at canonical `rows`.
  function namesAt(names, rows) {
    var keys = new Array(rows.length);
    for (var i = 0; i < rows.length; i++) {
      var name = names[rows[i]];
      if (name === undefined) throw new Error('Cell index out of range');
      keys[i] = name;
    }
    return keys;
  }
  // Contiguous canonical rows travel as {kind: 'range', start, length}, a few
  // runs of them as {kind: 'ranges', start: [...], length: [...]}.
  function expandRowRange(rows) {
    if (rows && String(rows.kind) === 'ranges') {
      var starts = [].concat(rows.start), lengths = [].concat(rows.length), total = 0;
      for (var r = 0; r < lengths.length; r++) total += Number(lengths[r]);
      var runs = new Int32Array(total);
      for (var run = 0, at = 0; run < starts.length; run++) {
        for (var k = 0, first = Number(starts[run]); k < Number(lengths[run]); k++) {
          runs[at++] = first + k;
        }
      }
      return runs;
    }
    if (!rows || String(rows.kind) !== 'range') return rows;
    var start = Number(rows.start), out = new Int32Array(Number(rows.length));
    for (var i = 0; i < out.length; i++) out[i] = start + i;
    return out;
  }
  // The canonical rows of a frame drawn from a Viewer Pack subset
  // (`data.canonical_subset`), in frame order: what the server marks as
  // {kind: 'frame_subset'} instead of sending them.
  function frameSubsetRows(view, canonicalCells, length) {
    var subset = view && view.data && view.data.canonical_subset;
    if (!subset || subset.kind === 'identity' || !subset.indices) {
      throw new Error('Frame subset unavailable');
    }
    var rows = new Int32Array(length), next = 0;
    window.CBViewState.canonicalMapping.forEachIndex(
      {kind: subset.kind, canonicalCells: canonicalCells, cells: length},
      subset.indices,
      function (canonicalIndex) {
        if (next >= length) throw new Error('Frame subset overflow');
        rows[next++] = canonicalIndex;
      }
    );
    if (next !== length) throw new Error('Frame subset length mismatch');
    return rows;
  }
  // Turns canonical indices into selection keys before the message is applied.
  // `selection_index_all` stands for the indices 0..n-1 (every cell, in order).
  function resolveAuxCellNames(message) {
    var resource = message && message.cell_names_resource;
    var index = expandRowRange(message && message.selection_index);
    var all = message && message.selection_index_all === true;
    if (!resource || (index == null && !all) || message.selection_key != null) {
      return Promise.resolve(message);
    }
    var view = singleView(message.id, message.dataset_context);
    return fetchCellNames(resource, view && view.datasetIdentity).then(function (entry) {
      var names = entry.names;
      if (index && String(index.kind) === 'frame_subset') {
        index = frameSubsetRows(view, names.length, Number(index.length));
      }
      // `selection_rows` keeps the canonical rows: a selection is reported by
      // row, so it never has to send these names back to the server.
      if (all) {
        var every = Object.assign({}, message, {
          selection_key: names.slice(), selection_rows: 'all'
        });
        delete every.selection_index_all;
        delete every.cell_names_resource;
        return every;
      }
      var nested = Array.isArray(index) && index.length && typeof index[0] !== 'number';
      var resolved = Object.assign({}, message, {
        selection_key: nested
          ? index.map(function (rows) { return namesAt(names, rows); })
          : namesAt(names, index),
        selection_rows: index
      });
      delete resolved.selection_index;
      delete resolved.cell_names_resource;
      return resolved;
    });
  }
  // A frame may name its cells by canonical row (`data.selection_index`) with
  // the cell-name resource instead of carrying every name: resolve them before
  // the frame is used, so everything downstream sees `data.selection_key`.
  function frameNeedsCellNames(message) {
    var data = message && message.data;
    return !!(data && data.selection_key == null && data.selection_index != null &&
      data.cell_names_resource);
  }
  function resolveFrameCellNames(message) {
    var data = message && message.data;
    if (!frameNeedsCellNames(message)) return Promise.resolve(message);
    return fetchCellNames(data.cell_names_resource, message.dataset_identity).then(function (entry) {
      // Contiguous rows travel as a range, rows of the frame's Viewer Pack
      // subset as a mark (cerebroCellViewDeferredAux()).
      var rows = expandRowRange(data.selection_index);
      if (rows && String(rows.kind) === 'frame_subset') {
        rows = frameSubsetRows(message, entry.names.length, Number(rows.length));
      }
      var nested = Array.isArray(rows) && rows.length && typeof rows[0] !== 'number';
      var resolved = Object.assign({}, data, {
        selection_key: nested
          ? rows.map(function (group) { return namesAt(entry.names, group); })
          : namesAt(entry.names, rows),
        selection_rows: rows
      });
      // A streaming grid names the cells of its later batches from them.
      if (data.grid_stream) data.grid_stream.names = entry.names;
      delete resolved.selection_index;
      delete resolved.cell_names_resource;
      return Object.assign({}, message, {data: resolved});
    });
  }
  var projectionResourceCache = new Map();
  function fetchProjectionResource(resource, expectedCells) {
    var descriptor = window.CBViewState.resourceDescriptor.validate(resource, {
      cells: expectedCells, dimensionSet: [2, 3], requireUrl: true
    });
    if (!descriptor) {
      return Promise.reject(new Error('Projection resource shape mismatch'));
    }
    var n = descriptor.cells;
    var dimensions = descriptor.dimensions;
    return fetchCachedResource(
      resource, projectionResourceCache, 'Projection resource', '',
      function (buffer) {
        if (Number(resource.bytes) && buffer.byteLength !== Number(resource.bytes)) {
          throw new Error('Projection resource byte count mismatch');
        }
        var interleaved = new Float32Array(buffer);
        if (interleaved.length !== n * dimensions) {
          throw new Error('Projection resource length mismatch');
        }
        var x = new Float32Array(n), y = new Float32Array(n);
        var z = dimensions === 3 ? new Float32Array(n) : null;
        var x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
        for (var i = 0; i < n; i++) {
          var offset = i * dimensions;
          x[i] = interleaved[offset];
          y[i] = interleaved[offset + 1];
          if (isFinite(x[i]) && isFinite(y[i])) {
            if (x[i] < x0) x0 = x[i];
            if (x[i] > x1) x1 = x[i];
            if (y[i] < y0) y0 = y[i];
            if (y[i] > y1) y1 = y[i];
          }
          if (z) z[i] = interleaved[offset + 2];
        }
        return {coordinates: {
          x: x, y: y, z: z,
          xRange: !z && isFinite(x0) && x1 > x0 ? [x0, x1] : null,
          yRange: !z && isFinite(y0) && y1 > y0 ? [y0, y1] : null,
          bytes: buffer.byteLength
        }};
      }
    );
  }
  var projectionSubsetResourceCache = new Map();
  function canonicalResourceIdentityMatches(resource, identity) {
    return window.CBViewState.canonicalMapping.resourceIdentityMatches(
      resource, identity
    );
  }
  function canonicalDatasetIdentityMatches(resource, identity) {
    return window.CBViewState.canonicalMapping.datasetIdentityMatches(
      resource, identity
    );
  }
  function canonicalProjectionIdentityMatches(resource, message) {
    return window.CBViewState.canonicalMapping.projectionIdentityMatches(
      resource, message && message.dataset_identity
    );
  }
  function fetchValidatedProjectionResource(resource, message, expectedCells) {
    if (resource && resource.protocol === 'canonical-projection-v1' &&
        !canonicalProjectionIdentityMatches(resource, message)) {
      return Promise.reject(new Error('Canonical projection identity mismatch'));
    }
    return fetchProjectionResource(resource, expectedCells);
  }
  function fetchValidatedSingleGeometryResource(
    resource, message, expectedCells
  ) {
    if (resource && resource.protocol === 'spatial-geometry-v1') {
      if (!window.CBViewState.resourceDescriptor.validate(resource, {
        protocol: 'spatial-geometry-v1', dtype: 'float32', dimensions: 2,
        cells: expectedCells, requireUrl: true,
        identity: message && message.dataset_identity
      })) {
        return Promise.reject(new Error('Spatial geometry identity mismatch'));
      }
      return fetchProjectionResource(resource, expectedCells);
    }
    return fetchValidatedProjectionResource(resource, message, expectedCells);
  }
  function registerSingleGeometryResource(message) {
    var resource = message && message.resource;
    var identity = message && message.dataset_identity;
    if (!message || !resource) return;
    var isSpatial = message.id === 'spatial_projection' &&
      resource.spatial_name &&
      window.CBViewState.resourceDescriptor.validate(resource, {
        protocol: 'spatial-geometry-v1', dtype: 'float32', dimensions: 2,
        minCells: 1, identity: identity
      });
    var isOverview = message.id === 'overview_projection' &&
      resource.projection_name &&
      window.CBViewState.resourceDescriptor.validate(resource, {
        protocol: 'canonical-projection-v1', dtype: 'float32',
        minCells: 1, identity: identity
      });
    if (!isSpatial && !isOverview) return;
    singleResourceDescriptors.set(
      message.id + ':' + String(
        isSpatial ? resource.spatial_name : resource.projection_name
      ),
      message
    );
  }
  function cacheSingleColor(key, values) {
    if (!key || !ArrayBuffer.isView(values)) return values;
    singleColorCache.delete(key);
    singleColorCache.set(key, values);
    while (singleColorCache.size > SINGLE_COLOR_CACHE_LIMIT) {
      singleColorCache.delete(singleColorCache.keys().next().value);
    }
    return values;
  }
  function hydrateColorPacket(packet, key) {
    if (!packet) return null;
    var n = Number(packet.length);
    var cached = key && singleColorCache.get(key);
    if (cached && cached.length === n) {
      return cacheSingleColor(key, cached);
    }
    if (!Number.isInteger(n) || n < 0) return null;
    var source = packet.color;
    if (packet.protocol === 'dense-f64-v1') {
      if (!ArrayBuffer.isView(source) && !Array.isArray(source)) return null;
      if (source.length !== n) return null;
      var dense = source instanceof Float64Array
        ? source : Float64Array.from(source, function(value) {
          return value === null ? NaN : Number(value);
        });
      return cacheSingleColor(key, dense);
    }
    if (packet.protocol !== 'sparse-f64-v1') return null;
    var index = packet.index;
    if ((!ArrayBuffer.isView(index) && !Array.isArray(index)) ||
        (!ArrayBuffer.isView(source) && !Array.isArray(source)) ||
        index.length !== source.length) return null;
    var values = new Float64Array(n);
    for (var i = 0; i < index.length; i++) {
      var at = Number(index[i]);
      if (at >= 0 && at < n) {
        values[at] = source[i] === null ? NaN : Number(source[i]);
      }
    }
    return cacheSingleColor(key, values);
  }
  function hydrateSparseSingleColor(data) {
    var sparse = data && data.sparse_color;
    var key = String(data.color_cache_key || '');
    var values = hydrateColorPacket(sparse, key);
    if (values) data.color = values;
  }
  function hydrateColorPacketMap(data, packetField, keyField, targetField) {
    var packets = data && data[packetField];
    if (!packets || typeof packets !== 'object') return;
    var keys = data[keyField] || {}, target = {};
    Object.keys(packets).forEach(function (name) {
      var values = hydrateColorPacket(packets[name], String(keys[name] || ''));
      if (values) target[name] = values;
    });
    if (Object.keys(target).length) {
      data[targetField] = target;
    }
  }
  function registerSingleCategoryResource(message) {
    var resource = message && message.resource;
    var identity = message && message.dataset_identity;
    if (!message || !resource || !resource.metadata_name ||
        resource.protocol !== 'canonical-metadata-codes-v1' ||
        !window.CBViewState.resourceDescriptor.validate(resource, {
          dtypes: ['uint8', 'uint16'], minCells: 1, identity: identity
        })) return;
    singleCategoryResourceDescriptors.set(
      message.id + ':' + String(resource.metadata_name), message
    );
  }
  function singleGeometryRequestEligible(id) {
    var percentage = document.getElementById(
      id + '_percentage_cells_to_show'
    );
    // A specialist page's dynamic controls do not exist yet on its first
    // click. The server catalog supplies a default resource name only when the
    // configured initial frame is the full canonical cell set, so that case is
    // safe to prefetch before the controls bind.
    if (!percentage) {
      return singleDefaultResourceNames.has(id);
    }
    if (Number(percentage.value) !== 100) return false;
    var filters = document.querySelectorAll(
      '[id^="' + id + '_group_filter_"]'
    );
    for (var i = 0; i < filters.length; i++) {
      var boxes = filters[i].querySelectorAll('input[type="checkbox"]');
      for (var j = 0; j < boxes.length; j++) {
        if (!boxes[j].checked) return false;
      }
    }
    return true;
  }
  function prefetchRegisteredSingleResource(id) {
    if ((id !== 'spatial_projection' && id !== 'overview_projection') ||
        !singleGeometryRequestEligible(id)) {
      return;
    }
    var selector = document.getElementById(id + '_to_display');
    var name = selector && selector.value;
    if (!name) name = singleDefaultResourceNames.get(id);
    var message = name && singleResourceDescriptors.get(id + ':' + name);
    if (!message || !canonicalDatasetIdentityMatches(
      message.resource, window.cerebroSavedViewDataset
    )) return;
    fetchValidatedSingleGeometryResource(
      message.resource,
      {dataset_identity: window.cerebroSavedViewDataset},
      message.resource.cells
    ).catch(function () {
      Shiny.setInputValue(
        id + '_projection_resource_failed',
        String(message.resource.url || ''),
        {priority: 'event'}
      );
    });
  }
  function prefetchRegisteredSingleCategory(id) {
    if (id !== 'overview_projection') return;
    var selector = document.getElementById(id + '_point_color');
    var name = selector && selector.value;
    var message = name && singleCategoryResourceDescriptors.get(id + ':' + name);
    if (!message || !canonicalDatasetIdentityMatches(
      message.resource, window.cerebroSavedViewDataset
    )) return;
    fetchValidatedMetadataCodesResource(
      message.resource, Number(message.resource.cells), message.dataset_identity
    ).catch(function () {});
  }
  function fetchProjectionSubsetResource(
    resource, expectedCanonicalCells, expectedCells
  ) {
    var mapping = window.CBViewState.canonicalMapping.subsetContract(
      resource, expectedCanonicalCells, expectedCells
    );
    if (!mapping) {
      return Promise.reject(new Error('Projection subset contract mismatch'));
    }
    var kind = mapping.kind;
    var canonicalCells = mapping.canonicalCells;
    if (kind === 'identity') {
      return Promise.resolve({
        kind: kind, indices: null, bytes: 0
      });
    }
    var expectedCount = mapping.expectedCount;
    return fetchCachedResource(
      resource, projectionSubsetResourceCache, 'Projection subset', '',
      function (buffer) {
        if (buffer.byteLength !== expectedCount * 4) {
          throw new Error('Projection subset byte count mismatch');
        }
        var indices = new Uint32Array(buffer);
        if (!window.CBViewState.canonicalMapping.indicesMatch(
          mapping, indices
        )) {
          throw new Error('Projection subset index mismatch');
        }
        return {kind: kind, indices: indices, bytes: buffer.byteLength};
      }
    );
  }
  function materializeProjectionSubset(coordinates, subset, expectedCells) {
    var canonicalCells = coordinates.x.length;
    if (subset.kind === 'identity') {
      if (canonicalCells !== expectedCells) {
        throw new Error('Projection identity materialization mismatch');
      }
      return coordinates;
    }
    var x = new Float32Array(expectedCells);
    var y = new Float32Array(expectedCells);
    var z = coordinates.z ? new Float32Array(expectedCells) : null;
    var x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
    var out = 0;
    function copy(canonicalIndex) {
      if (out >= expectedCells) {
        throw new Error('Projection subset output overflow');
      }
      var xv = coordinates.x[canonicalIndex];
      var yv = coordinates.y[canonicalIndex];
      x[out] = xv; y[out] = yv;
      if (z) z[out] = coordinates.z[canonicalIndex];
      if (isFinite(xv) && isFinite(yv)) {
        if (xv < x0) x0 = xv;
        if (xv > x1) x1 = xv;
        if (yv < y0) y0 = yv;
        if (yv > y1) y1 = yv;
      }
      out++;
    }
    window.CBViewState.canonicalMapping.forEachIndex(
      {
        kind: subset.kind,
        canonicalCells: canonicalCells,
        cells: expectedCells
      },
      subset.indices,
      copy
    );
    if (out !== expectedCells) {
      throw new Error('Projection subset output length mismatch');
    }
    return {
      x: x, y: y, z: z,
      xRange: !z && isFinite(x0) && x1 > x0 ? [x0, x1] : null,
      yRange: !z && isFinite(y0) && y1 > y0 ? [y0, y1] : null,
      bytes: coordinates.bytes
    };
  }
  function canonicalProjectionCoordinates(resource, message) {
    if (!canonicalProjectionIdentityMatches(resource, message)) {
      return Promise.reject(new Error('Canonical projection identity mismatch'));
    }
    var cached = window.CBViewState.sharedProjection(
      sharedBase(), resource.projection_name, Number(resource.cells)
    );
    if (cached) {
      return Promise.resolve({
        coordinates: {
          x: cached.x, y: cached.y, z: cached.z,
          bytes: Number(resource.bytes) || 0
        },
        fetchMs: 0, downloadMs: 0, decodeMs: 0, cacheHit: true
      });
    }
    return fetchProjectionResource(resource, resource.cells).then(function (result) {
      cacheSharedProjection(
        resource.projection_name,
        result.coordinates,
        Number(resource.cells)
      );
      return result;
    });
  }
  function trajectoryFrameResources(resource, message, expectedCells) {
    var identity = message && message.dataset_identity || {};
    var geometryKind = String(resource && resource.geometry_kind || '');
    var projection = resource && resource.projection;
    var subset = resource && resource.subset;
    var state = resource && resource.state;
    // Optional colouring by a metadata group: canonical codes for every cell,
    // mapped to the trajectory rows through the canonical subset below.
    var group = resource && resource.group || null;
    if (group && (geometryKind !== 'canonical_projection' || !group.url ||
        group.protocol !== 'canonical-metadata-codes-v1' ||
        Number(group.cells) !== Number(resource.canonical_cells))) {
      throw new Error('Trajectory group resource mismatch');
    }
    if (!window.CBViewState.resourceDescriptor.validate(resource, {
          protocol: 'trajectory-frame-v1', cells: expectedCells,
          identity: identity
        }) ||
        Number(resource.canonical_cells) !== Number(identity.cell_count) ||
        !projection || !projection.url || !state || !state.url) {
      throw new Error('Trajectory frame resource mismatch');
    }
    if (geometryKind === 'canonical_projection') {
      if (!subset || !canonicalProjectionIdentityMatches(projection, message)) {
        throw new Error('Trajectory canonical frame mismatch');
      }
    } else if (geometryKind === 'trajectory_asset' ||
               geometryKind === 'trajectory') {
      if (subset || !window.CBViewState.resourceDescriptor.validate(
        projection, {
          cells: expectedCells, dtype: 'float32', requireUrl: true
        }
      )) {
        throw new Error('Trajectory geometry frame mismatch');
      }
    } else {
      throw new Error('Trajectory geometry kind mismatch');
    }
    return {projection: projection, subset: subset, state: state, group: group};
  }
  function materializeCanonicalCodes(values, subset, expectedCells) {
    if (subset.kind === 'identity') {
      if (values.length !== expectedCells) {
        throw new Error('Canonical code identity mismatch');
      }
      return values;
    }
    var out = new values.constructor(expectedCells), next = 0;
    window.CBViewState.canonicalMapping.forEachIndex(
      {kind: subset.kind, canonicalCells: values.length, cells: expectedCells},
      subset.indices,
      function (canonicalIndex) {
        if (next >= expectedCells) throw new Error('Canonical code overflow');
        out[next++] = values[canonicalIndex];
      }
    );
    if (next !== expectedCells) throw new Error('Canonical code count mismatch');
    return out;
  }
  function hydrateSingleProjectionResource(message) {
    var data = message && message.data || {};
    // A section frame names its canonical rows, so group filters apply to its
    // first draw instead of after the auxiliary data.
    data.selection_rows = expandRowRange(data.selection_rows);
    var frameResource = data.trajectory_frame_resource;
    var frame = null;
    try {
      frame = frameResource
        ? trajectoryFrameResources(frameResource, message, data.n) : null;
    } catch (error) {
      return Promise.reject(error);
    }
    var resource = frame ? frame.projection : data.projection_resource;
    var subsetResource = frame ? frame.subset : data.projection_subset_resource;
    var canonicalGroup = frame && frame.group;
    var groupResource = frame
      ? (canonicalGroup || frame.state) : data.categorical_resource;
    var splitResource = data.split && data.split.resource;
    if (data.split && splitResource &&
        (!splitResource.url || Number(splitResource.cells) !== Number(data.n))) {
      delete data.split;
      splitResource = null;
    }
    if ((!resource || !resource.url) &&
        (!groupResource || !groupResource.url) && !splitResource) {
      return Promise.resolve(message);
    }
    // A Spatial section drawn from its Viewer Pack geometry reads the codes of
    // every cell of the data set and keeps those of its canonical rows, which
    // the frame names (a range, expanded above).
    var sectionRows = null;
    if (!frame && groupResource && groupResource.url &&
        groupResource.protocol === 'canonical-metadata-codes-v1' &&
        Number(groupResource.cells) !== Number(data.n)) {
      sectionRows = data.selection_rows;
      var canonicalCells = Number(groupResource.cells);
      var rowsValid = sectionRows && typeof sectionRows.length === 'number' &&
        sectionRows.length === Number(data.n);
      for (var r = 0; rowsValid && r < sectionRows.length; r++) {
        var row = sectionRows[r];
        if (!(row >= 0 && row < canonicalCells && row === Math.floor(row))) {
          rowsValid = false;
        }
      }
      if (!rowsValid) {
        return Promise.reject(new Error('Section rows mismatch'));
      }
    }
    var coordinatesPromise = resource && resource.url
      ? (subsetResource
        ? canonicalProjectionCoordinates(resource, message)
        : fetchValidatedSingleGeometryResource(resource, message, data.n))
      : Promise.resolve(null);
    var subsetPromise = subsetResource
      ? fetchProjectionSubsetResource(
        subsetResource, resource && resource.cells, data.n
      ) : Promise.resolve(null);
    var groupsPromise = groupResource && groupResource.url
      ? (groupResource.protocol === 'canonical-metadata-codes-v1'
        ? fetchValidatedMetadataCodesResource(
          groupResource,
          canonicalGroup || sectionRows ? groupResource.cells : data.n,
          message && message.dataset_identity
        )
        : fetchCategoricalResource(groupResource, data.n))
      : Promise.resolve(null);
    var splitPromise = splitResource
      ? fetchValidatedMetadataCodesResource(
        splitResource, splitResource.cells, message && message.dataset_identity
      ) : Promise.resolve(null);
    return Promise.all([
      coordinatesPromise, subsetPromise, groupsPromise, splitPromise
    ]).then(function (results) {
      var result = results[0];
      var subsetResult = results[1];
      var groupResult = results[2];
      if (results[3]) {
        data.split.values = results[3].values;
        delete data.split.resource;
      }
      var coordinates = result && result.coordinates;
      if (coordinates && subsetResult) {
        coordinates = materializeProjectionSubset(
          coordinates, subsetResult, Number(data.n)
        );
      }
      // Group filters applied here map canonical codes to the frame's cells.
      if (subsetResult) data.canonical_subset = subsetResult;
      if (coordinates) {
        data.x = coordinates.x;
        data.y = coordinates.y;
        if (coordinates.z) data.z = coordinates.z;
        if (coordinates.xRange) data.x_range = coordinates.xRange;
        if (coordinates.yRange) data.y_range = coordinates.yRange;
      }
      if (groupResult) {
        data.canonical_group = canonicalGroup
          ? materializeCanonicalCodes(
            groupResult.values, subsetResult, Number(data.n)
          )
          : (sectionRows
            ? materializeCanonicalCodes(
              groupResult.values,
              {kind: 'include_uint32', indices: sectionRows},
              Number(data.n)
            )
            : groupResult.values);
      }
      delete data.projection_resource;
      delete data.projection_subset_resource;
      delete data.categorical_resource;
      delete data.trajectory_frame_resource;
      message.data = data;
      return message;
    });
  }
  function linkedBundleResourceIdentity(bundle) {
    return {
      cell_count: bundle && bundle.n,
      cell_fingerprint: bundle && bundle.dataset_fingerprint,
      cell_order_fingerprint: bundle && bundle.canonical_order_id,
      pack_dataset_fingerprint: bundle && bundle.pack_dataset_fingerprint
    };
  }
  // Decoded coordinates (and their 2-D ranges) onto a bundle projection.
  function setProjectionCoordinates(projection, coordinates) {
    projection.x = coordinates.x;
    projection.y = coordinates.y;
    if (coordinates.z) projection.z = coordinates.z;
    if (coordinates.xRange) projection.xRange = coordinates.xRange;
    if (coordinates.yRange) projection.yRange = coordinates.yRange;
  }
  function hydrateLinkedProjectionResource(bundle) {
    var name = bundle && bundle.default_projection;
    var projection = name && bundle.projections && bundle.projections[name];
    var resource = projection && projection.projection_resource;
    if (!resource || !resource.url) {
      return Promise.resolve({
        bundle: bundle,
        projectionFetchMs: 0,
        projectionBytes: 0,
        projectionDownloadMs: 0,
        projectionDecodeMs: 0
      });
    }
    return fetchValidatedProjectionResource(
      resource,
      { dataset_identity: linkedBundleResourceIdentity(bundle) },
      bundle.n
    ).then(function (result) {
      var coordinates = result.coordinates;
      setProjectionCoordinates(projection, coordinates);
      delete projection.projection_resource;
      return {
        bundle: bundle,
        projectionFetchMs: result.fetchMs,
        projectionBytes: coordinates.bytes,
        projectionDownloadMs: result.downloadMs,
        projectionDecodeMs: result.decodeMs
      };
    });
  }
  var metadataCodesResourceCache = new Map();
  var categoricalResourceCache = new Map();
  function clearStaticResourceCaches() {
    projectionResourceCache.clear();
    metadataValuesResourceCache.clear();
    projectionSubsetResourceCache.clear();
    metadataCodesResourceCache.clear();
    categoricalResourceCache.clear();
    cellNamesResourceCache.clear();
  }
  // One integer code per cell. `decode(codes, n)` checks and converts the
  // typed codes; the shape and byte checks are shared.
  function fetchCodeResource(resource, expectedCells, dtypes, cache, label, suffix, decode) {
    var descriptor = window.CBViewState.resourceDescriptor.validate(resource, {
      cells: expectedCells, dtypes: dtypes, requireUrl: true
    });
    var width = window.CBViewState.resourceDescriptor.codeWidth(descriptor);
    if (!width) return Promise.reject(new Error(label + ' mismatch'));
    var n = descriptor.cells, dtype = descriptor.dtype;
    return fetchCachedResource(resource, cache, label, suffix, function (buffer) {
      if (buffer.byteLength !== n * width ||
          (Number(resource.bytes) && buffer.byteLength !== Number(resource.bytes))) {
        throw new Error(label + ' byte count mismatch');
      }
      var codes = dtype === 'uint8' ? new Uint8Array(buffer) :
        (dtype === 'uint16' ? new Uint16Array(buffer) : new Uint32Array(buffer));
      return { values: decode(codes, n), bytes: buffer.byteLength };
    });
  }
  function fetchCategoricalResource(resource, expectedCells) {
    var levels = resource && resource.levels;
    if (!levels) return Promise.reject(new Error('Categorical resource mismatch'));
    return fetchCodeResource(
      resource, expectedCells, ['uint8', 'uint16', 'uint32'],
      categoricalResourceCache, 'Categorical resource', '',
      function (values, n) {
        for (var i = 0; i < n; i++) {
          if (values[i] >= levels.length) {
            throw new Error('Categorical code is outside its dictionary');
          }
        }
        return values;
      }
    );
  }
  function fetchMetadataCodesResource(resource, expectedCells) {
    var codeMap = resource && resource.code_map;
    if (!codeMap || !codeMap.length) {
      return Promise.reject(new Error('Metadata codes resource mismatch'));
    }
    return fetchCodeResource(
      resource, expectedCells, ['uint8', 'uint16'], metadataCodesResourceCache,
      'Metadata codes', Array.prototype.join.call(codeMap, ','),
      function (source, n) {
        var maxCode = codeMap.length - 2;
        var values = maxCode <= 127
          ? new Int8Array(n)
          : (maxCode <= 32767 ? new Int16Array(n) : new Int32Array(n));
        for (var i = 0; i < n; i++) {
          var code = source[i];
          if (code >= codeMap.length) {
            throw new Error('Metadata code is outside its dictionary');
          }
          values[i] = Number(codeMap[code]);
        }
        return values;
      }
    );
  }
  function fetchValidatedMetadataCodesResource(resource, expectedCells, identity) {
    if (resource && resource.protocol === 'canonical-metadata-codes-v1' &&
        !canonicalResourceIdentityMatches(resource, identity)) {
      return Promise.reject(new Error('Canonical metadata identity mismatch'));
    }
    return fetchMetadataCodesResource(resource, expectedCells);
  }
  function hydrateLinkedMetadataResource(bundle) {
    var name = bundle && bundle.default_group;
    var group = name && ((bundle.groups && bundle.groups[name]) ||
      (bundle.cat_extra && bundle.cat_extra[name]));
    var resource = group && group.values_resource;
    if (!resource || !resource.url) {
      return Promise.resolve({ bundle: bundle, metadataFetchMs: 0,
        metadataBytes: 0 });
    }
    return fetchValidatedMetadataCodesResource(
      resource, bundle.n, linkedBundleResourceIdentity(bundle)
    ).then(function (result) {
      group.values = result.values;
      delete group.values_resource;
      return { bundle: bundle, metadataFetchMs: result.fetchMs,
        metadataBytes: result.bytes };
    });
  }
  function hydrateLinkedPrimaryResources(bundle) {
    return Promise.all([
      hydrateLinkedProjectionResource(bundle),
      hydrateLinkedMetadataResource(bundle)
    ]).then(function (results) {
      return Object.assign({}, results[0], results[1]);
    });
  }
  function alignSingleCoordinates(data, nested) {
    var n = D && D.n || 0;
    var sourceHoverColumns = data.hover && Array.isArray(data.hover.columns)
      ? data.hover.columns : [];
    if (!nested) {
      var directX = data.data.x || [], directY = data.data.y || [];
      var directZ = data.data.z || [];
      var directHover = !(data.hover && data.hover.hoverinfo === 'skip');
      var direct = !data.data.selection_key && ArrayBuffer.isView(directX) &&
        ArrayBuffer.isView(directY) && directX.length === n && directY.length === n;
      if (direct && !directHover && !sourceHoverColumns.length) {
        return {
          x: directX,
          y: directY,
          z: ArrayBuffer.isView(directZ) && directZ.length === n ? directZ : null,
          groups: null,
          levels: [],
          colors: [],
          hover: [],
          hoverEnabled: new Uint8Array(0),
          hoverColumns: []
        };
      }
    }
    var traces = nested && Array.isArray(data.meta.traces) ? data.meta.traces : [];
    var levels = traces.map(String);
    var colors = traces.map(function (name, group) {
      var colour = data.data.color && data.data.color[group];
      return String(Array.isArray(colour) ? colour[0] : colour || '#7b8794');
    });
    if (nested) {
      var directGroups = data.data.canonical_group;
      var directCanonicalX = data.data.x, directCanonicalY = data.data.y;
      var directCanonicalZ = data.data.z;
      if (ArrayBuffer.isView(directGroups) && directGroups.length === n &&
        ArrayBuffer.isView(directCanonicalX) && directCanonicalX.length === n &&
        ArrayBuffer.isView(directCanonicalY) && directCanonicalY.length === n) {
        return {
          x: directCanonicalX,
          y: directCanonicalY,
          z: ArrayBuffer.isView(directCanonicalZ) &&
            directCanonicalZ.length === n ? directCanonicalZ : null,
          groups: directGroups,
          levels: levels,
          colors: colors,
          hover: [],
          hoverEnabled: new Uint8Array(0),
          hoverColumns: []
        };
      }
    }
    var x = new Float64Array(n), y = new Float64Array(n);
    var z = data.data.z ? new Float64Array(n) : null;
    // Missing spatial coordinates belong to cells outside this section.
    // Preserve them as missing: Number(null) would invent a point at zero.
    x.fill(NaN); y.fill(NaN);
    if (z) z.fill(NaN);
    var groups = nested ? new Int32Array(n) : null;
    if (groups) groups.fill(-1);
    var hover = new Array(n);
    var hoverEnabled = new Uint8Array(n);
    var hoverColumns = sourceHoverColumns.map(function (column) {
      return {
        label: String(column.label || ''),
        format: column.format || null,
        digits: column.digits,
        levels: Array.isArray(column.levels) ? column.levels.map(String) : null,
        values: emptyVector(null)
      };
    });
    if (nested) {
      var hoverModes = data.hover && data.hover.hoverinfo;
      var canonicalGroups = data.data.canonical_group;
      if (ArrayBuffer.isView(canonicalGroups) && canonicalGroups.length === n) {
        var canonicalX = CBViewState.canonicalGroupedValues(data.data.x, canonicalGroups, NaN);
        var canonicalY = CBViewState.canonicalGroupedValues(data.data.y, canonicalGroups, NaN);
        var canonicalZ = z
          ? CBViewState.canonicalGroupedValues(data.data.z, canonicalGroups, NaN) : null;
        for (var canonicalIndex = 0; canonicalIndex < n; canonicalIndex++) {
          x[canonicalIndex] = Number(canonicalX[canonicalIndex]);
          y[canonicalIndex] = Number(canonicalY[canonicalIndex]);
          if (z) z[canonicalIndex] = Number(canonicalZ[canonicalIndex]);
          groups[canonicalIndex] = Number(canonicalGroups[canonicalIndex]);
        }
        return {
          x: x, y: y, z: z, groups: groups, levels: levels, colors: colors,
          hover: [], hoverEnabled: hoverEnabled, hoverColumns: []
        };
      }
      var offset = 0;
      traces.forEach(function (name, group) {
        var gx = data.data.x[group] || [], gy = data.data.y[group] || [];
        var gz = data.data.z && data.data.z[group] || [];
        var gh = data.hover && data.hover.text && data.hover.text[group] || [];
        var hoverMode = Array.isArray(hoverModes) ? hoverModes[group] : hoverModes;
        var limit = Math.min(gx.length, n - offset);
        for (var j = 0; j < limit; j++) {
          var at = offset + j;
          x[at] = gx[j] == null ? NaN : Number(gx[j]);
          y[at] = gy[j] == null ? NaN : Number(gy[j]);
          if (z && gz[j] != null) z[at] = Number(gz[j]);
          groups[at] = group; hover[at] = gh[j] || '';
          hoverEnabled[at] = hoverMode !== 'skip';
          sourceHoverColumns.forEach(function (column, columnIndex) {
            var values = column.values && column.values[group];
            hoverColumns[columnIndex].values[at] = values ? values[j] : null;
          });
        }
        offset += limit;
      });
    } else {
      var hx = data.data.x || [], hy = data.data.y || [], hz = data.data.z || [];
      var hh = data.hover && Array.isArray(data.hover.text) ? data.hover.text : [];
      var enabled = !(data.hover && data.hover.hoverinfo === 'skip');
      for (var k = 0; k < Math.min(hx.length, n); k++) {
        x[k] = hx[k] == null ? NaN : Number(hx[k]);
        y[k] = hy[k] == null ? NaN : Number(hy[k]);
        if (z && hz[k] != null) z[k] = Number(hz[k]);
        hover[k] = hh[k] || '';
        hoverEnabled[k] = enabled;
        sourceHoverColumns.forEach(function (column, columnIndex) {
          hoverColumns[columnIndex].values[k] = column.values
            ? column.values[k] : null;
        });
      }
    }
    return { x: x, y: y, z: z, groups: groups,
      levels: levels, colors: colors, hover: hover, hoverEnabled: hoverEnabled,
      hoverColumns: hoverColumns };
  }
  function quantisedField(label, raw, keys, data, panelScale, aligned) {
    var direct = !keys || !keys.length;
    var positional = direct || aligned || keysAreViewCells(keys);
    var index = positional ? null : singleIndex(), min = Infinity, max = -Infinity;
    if (data && data.zero_color && (!raw || !raw.length)) {
      var zeroPalette = singlePalette(panelScale || data.colorscale,
        panelScale ? false : data.reversescale);
      return {
        label: label,
        v: new Uint8Array(0),
        raw: null,
        constantValue: 0,
        min: 0,
        max: 1,
        scale: 1000,
        paintOrder: false,
        constantColor: zeroPalette ? zeroPalette[0] : viridisCss(0),
        unclipped: true,
        palette: zeroPalette
      };
    }
    var values = positional && ArrayBuffer.isView(raw) ? raw : emptyVector(null);
    var complete = positional && values.length === (D && D.n || 0);
    for (var i = 0; i < raw.length; i++) {
      var at = positional ? i : index.get(String(keys[i]));
      var value = Number(raw[i]);
      if (at == null || !isFinite(value)) { complete = false; continue; }
      values[at] = value; if (value < min) min = value; if (value > max) max = value;
    }
    if (!isFinite(min)) { min = 0; max = 1; }
    var range = data && data.color_range;
    if (Array.isArray(range) && range.length === 2 &&
      isFinite(Number(range[0])) && isFinite(Number(range[1])) &&
      Number(range[0]) !== Number(range[1])) {
      min = Math.min(Number(range[0]), Number(range[1]));
      max = Math.max(Number(range[0]), Number(range[1]));
    }
    if (max <= min) max = min + 1;
    var q = complete ? new Uint16Array(values.length) : new Array(values.length);
    for (i = 0; i < values.length; i++) {
      value = values[i];
      q[i] = value == null || !isFinite(value) ? null : Math.round(
        Math.max(0, Math.min(1, (value - min) / (max - min))) * 1000
      );
    }
    return { label: label, v: q, raw: values, min: min, max: max, scale: 1000,
      paintOrder: !!data && data.paint_order === 'highest',
      followsPaintOrder: true,
      unclipped: true,
      palette: singlePalette(panelScale || (data && data.colorscale),
        panelScale ? false : data && data.reversescale) };
  }
  function directColorField(meta, raw, keys) {
    var index = singleIndex(), colors = emptyVector('#e6e7ea');
    var direct = !keys || !keys.length;
    for (var i = 0; i < raw.length; i++) {
      var at = direct ? i : index.get(String(keys[i]));
      if (at != null) colors[at] = cssColor(raw[i], '#e6e7ea');
    }
    return {
      label: meta.color_variable || 'Co-expression', colors: colors,
      channelLabels: Array.isArray(meta.traces) ? meta.traces : [],
      channelColors: Array.isArray(meta.coexpr_colors) ? meta.coexpr_colors : []
    };
  }
  function singleRgbData(data, aligned) {
    var index = aligned ? null : singleIndex(), keys = Array.isArray(data.selection_key)
      ? data.selection_key : [], raw = data.rgb || {}, out = {maxima: {}};
    var direct = !keys.length || aligned;
    ['r', 'g', 'b'].forEach(function (channel) {
      var source = raw[channel] || [], maximum = 0;
      var values = new Float32Array(D && D.n || 0);
      for (var i = 0; i < source.length; i++) {
        var at = direct ? i : index.get(String(keys[i])), value = Number(source[i]);
        if (at == null || !isFinite(value)) continue;
        values[at] = value; if (value > maximum) maximum = value;
      }
      var scaled = new Uint8Array(values.length);
      if (maximum > 0) {
        for (i = 0; i < values.length; i++) {
          scaled[i] = Math.round(values[i] / maximum * 255);
        }
      }
      out[channel] = scaled;
      out.maxima[channel] = maximum;
    });
    var genes = data.rgb_genes || {};
    out.genes = ['r', 'g', 'b'].map(function (channel) {
      return genes[channel] || '';
    });
    return out;
  }
  function singleEdges(extra) {
    var columns = extra && extra.edges;
    if (columns && columns.from && columns.to) {
      return { from: columns.from, to: columns.to };
    }
    if (columns && columns.x0 && columns.y0 && columns.x1 && columns.y1) {
      return columns;
    }
    var shapes = extra && Array.isArray(extra.shapes) ? extra.shapes : [];
    return shapes.filter(function (shape) {
      return shape && shape.x0 != null && shape.y0 != null &&
        shape.x1 != null && shape.y1 != null;
    }).map(function (shape) {
      return [Number(shape.x0), Number(shape.y0), Number(shape.x1), Number(shape.y1)];
    });
  }
  function singleCellBoundaries(extra) {
    var raw = extra && extra.cell_boundaries;
    if (!raw || !Array.isArray(raw.cell_barcode) ||
      !Array.isArray(raw.part) || !Array.isArray(raw.x) ||
      !Array.isArray(raw.y)) return [];
    var n = Math.min(raw.cell_barcode.length, raw.part.length,
      raw.x.length, raw.y.length);
    var boundaries = [], current = null, currentKey = null;
    for (var i = 0; i < n; i++) {
      var x = Number(raw.x[i]), y = Number(raw.y[i]);
      if (!isFinite(x) || !isFinite(y)) continue;
      var cell = String(raw.cell_barcode[i]);
      var key = cell + '\u0000' + String(raw.part[i]);
      if (key !== currentKey) {
        current = { cell: cell, points: [] };
        boundaries.push(current);
        currentKey = key;
      }
      current.points.push([x, y]);
    }
    return boundaries.filter(function (boundary) {
      return boundary.points.length >= 3;
    });
  }
  function singleMolecules(extra) {
    var raw = extra && extra.molecule_points;
    if (!raw || !Array.isArray(raw.x) || !Array.isArray(raw.y)) return [];
    var n = Math.min(raw.x.length, raw.y.length), points = [];
    for (var i = 0; i < n; i++) {
      var x = Number(raw.x[i]), y = Number(raw.y[i]);
      if (isFinite(x) && isFinite(y)) points.push([x, y]);
    }
    return points;
  }
  function singleHulls(extra) {
    var raw = extra && extra.group_hulls;
    if (!raw || !Array.isArray(raw.x) || !Array.isArray(raw.y)) return [];
    return raw.x.map(function (x, index) {
      return {
        x: x || [], y: raw.y[index] || [],
        color: raw.color && raw.color[index] || '#7b8794'
      };
    });
  }
  function alignFlatValues(keys, values, fallback) {
    var index = singleIndex(), out = emptyVector(fallback);
    (keys || []).forEach(function (key, i) {
      var at = index.get(String(key));
      if (at != null) out[at] = values && values[i] != null ? values[i] : fallback;
    });
    return out;
  }
  // Position of each of `keys` in the current view's cells (null if absent).
  function alignedRows(keys) {
    var index = singleIndex();
    return (keys || []).map(function (key) {
      var at = index.get(String(key));
      return at == null ? null : at;
    });
  }
  // True when `keys` are the frame's own keys, which name the view's cells in
  // order (singlePayloadCells() builds the cells from them): a key's position
  // is then its cell, and the barcode Map (a second of work for a million
  // cells) is not needed. Ends are compared, not every key.
  function keysArePositional(keys) {
    var cells = D && D.cells, n = keys ? keys.length : 0;
    return !!(n && Array.isArray(cells) && cells.length === n && D.n === n &&
      String(keys[0]) === cells[0] && String(keys[n - 1]) === cells[n - 1]);
  }
  // Slice panels whose slices name different cells (the sections of the
  // Spatial grid) share ONE pair of position arrays over the view's cells:
  // each panel draws only its own `_cells`, so the positions of the others
  // are never read through it. A panel with positions of its own (the grid's
  // embedding) keeps them; `cells` is null for it. Null when fewer than two
  // panels are slices, or when two slices name the same cell; each panel then
  // keeps arrays of its own.
  function sharedSliceGeometry(data, keys) {
    var panels = data.panels || [], n = D && D.n || 0;
    var isSlice = function (panel) { return panel.start != null && panel.count != null; };
    if (panels.filter(isSlice).length < 2 || !data.x || !data.y || !n) return null;
    var rows = keysArePositional(keys) ? null : alignedRows(keys);
    var Vector = data.x instanceof Float32Array ? Float32Array : Float64Array;
    var x = new Vector(n).fill(NaN), y = new Vector(n).fill(NaN);
    var seen = new Uint8Array(n), cells = [];
    for (var p = 0; p < panels.length; p++) {
      if (!isSlice(panels[p])) { cells.push(null); continue; }
      // The whole projection overlaps every other panel: it draws all the
      // cells the others do, taken once they are known.
      if (panels[p].whole) { cells.push(null); continue; }
      var start = Number(panels[p].start), count = Number(panels[p].count);
      var own = new Int32Array(count), found = 0;
      for (var j = start; j < start + count; j++) {
        var at = rows ? rows[j] : j;
        if (at == null || at < 0 || at >= n) continue;
        if (seen[at]) return null;
        seen[at] = 1; own[found++] = at;
        x[at] = data.x[j]; y[at] = data.y[j];
      }
      // Canonical order, as unitOf() and buildGpuData() visit them.
      cells.push(own.subarray(0, found).sort());
    }
    panels.forEach(function (panel, p) {
      if (!panel.whole || !isSlice(panel)) return;
      var all = new Int32Array(n), count = 0;
      for (var at = 0; at < n; at++) if (seen[at]) all[count++] = at;
      cells[p] = all.subarray(0, count);
    });
    return { x: x, y: y, cells: cells };
  }
  // ---- Spatial section grid ------------------------------------------------
  // The server sends every section of the sample as one frame with a panel per
  // section (spatial_grid_panels() in R). Which sections are shown, in what
  // order and in how many columns is the browser's: changing them arranges
  // the panels already drawn and asks the server for nothing.
  function sectionGridActive() {
    return singleActive === 'spatial_projection' && singleGridSpaces.length > 0;
  }
  function gridSectionChoice() {
    var el = document.getElementById('spatial_projection_sections');
    if (!el) return null;
    if (el.selectize) return el.selectize.items.slice();
    return Array.prototype.map.call(el.selectedOptions || [], function (option) {
      return option.value;
    });
  }
  // The panels to show: the frame's embedding, if it has one, then the
  // sections in the order chosen. No choice (the control is not bound yet, or
  // every section was removed) shows them all, in frame order: a grid without
  // sections would leave the page blank.
  function gridShownSpaces() {
    // A section is one panel, or one per RGB channel.
    var bySection = {};
    singleGridSpaces.forEach(function (spaceId) {
      var name = spaceById[spaceId]._gridSection;
      (bySection[name] = bySection[name] || []).push(spaceId);
    });
    var out = [], cap = panelCap();
    var chosen = gridSectionChoice() || [];
    // A browser without a GPU shows the first sections it may, however many
    // are chosen (or none: the first sections of the frame).
    if (cap) chosen = (chosen.length ? chosen : Object.keys(bySection)).slice(0, cap);
    chosen.forEach(function (name) {
      (bySection[name] || []).forEach(function (spaceId) {
        if (out.indexOf(spaceId) < 0) out.push(spaceId);
      });
    });
    return singleGridExtras.concat(out.length ? out : singleGridSpaces);
  }
  // Whether the grid's frame holds every section of `names`. A data set of
  // many cells sends a frame of only some sections (the server's cell budget,
  // spatial_grid_frame_sections()): a section beyond them waits for a frame.
  function gridFrameHolds(names) {
    var held = {};
    singleGridSpaces.forEach(function (spaceId) {
      var space = spaceById[spaceId];
      if (space && space._gridSection != null) held[space._gridSection] = true;
    });
    return (Array.isArray(names) ? names : [names]).every(function (name) {
      return held[String(name)];
    });
  }
  // ---- A streaming grid ----------------------------------------------------
  // A grid of many cells comes in parts (spatial_grid_stream_split() in R): a
  // first frame with every panel and the cells' names, but the positions and
  // colours of the first sections shown only, then a cell_view_grid_rows
  // message per batch of sections. The first frame is padded here to the
  // frame's length (no position, no colour); a batch writes its rows into the
  // stored frame and, when its frame is the one on screen, into the drawn
  // panels, which then draw again. A batch that comes before its frame is
  // drawn waits for it.
  var GRID_ROW_FIELDS = { x: NaN, y: NaN, color: NaN, group_code: -1 };
  var gridRowsWaiting = [];
  var gridLive = null;
  function gridStreamProjection(data) {
    return (data.panels || []).filter(function (panel) {
      return panel && panel.projection;
    })[0] || null;
  }
  function gridStreamArray(values, n, fill, field) {
    var Vector = fill === -1 ? Int32Array
      : field === 'x' || field === 'y' || values instanceof Float32Array
        ? Float32Array : Float64Array;
    return new Vector(n).fill(fill);
  }
  // Writes the rows of `part` (its sections' starts and counts, and their
  // values in that order) into the frame `data`.
  function gridStreamWrite(data, part) {
    var stream = data.grid_stream;
    var sections = [].concat(part.section), starts = [].concat(part.start),
      counts = [].concat(part.count);
    var projection = gridStreamProjection(data);
    var write = function (target, values) {
      if (!target || !values) return;
      for (var s = 0, offset = 0; s < starts.length; s++) {
        var start = Number(starts[s]), count = Number(counts[s]);
        for (var k = 0; k < count; k++) target[start + k] = values[offset + k];
        offset += count;
      }
    };
    // A batch carries no positions for the sections read from files.
    var writeXY = part.fromFile ? write : function (target, values) {
      if (!target || !values) return;
      for (var s = 0, offset = 0; s < starts.length; s++) {
        if (gridStreamFromFile(stream, sections[s])) continue;
        var start = Number(starts[s]), count = Number(counts[s]);
        for (var k = 0; k < count; k++) target[start + k] = values[offset + k];
        offset += count;
      }
    };
    Object.keys(GRID_ROW_FIELDS).forEach(function (field) {
      if (part[field] == null) return;
      (field === 'x' || field === 'y' ? writeXY : write)(data[field], part[field]);
    });
    if (projection && part.projection) {
      write(projection.x, part.projection.x);
      write(projection.y, part.projection.y);
    }
    // A batch names its cells by canonical row (the names come from the
    // cell-name resource the first frame was read with) or by name.
    var rows = part.selection_index != null ? expandRowRange(part.selection_index)
      : part.selection_rows;
    if (rows != null) {
      write(data.selection_rows, rows);
      var names = stream.names, keys = data.selection_key;
      if (names && Array.isArray(keys)) {
        for (var s = 0, offset = 0; s < starts.length; s++) {
          var start = Number(starts[s]), count = Number(counts[s]);
          for (var k = 0; k < count; k++) keys[start + k] = names[rows[offset + k]];
          offset += count;
        }
      }
    }
    if (part.selection_key != null) write(data.selection_key, part.selection_key);
    var arrived = part.fromFile ? stream.filesLoaded : stream.loaded;
    sections.forEach(function (section) { arrived[String(section)] = true; });
    if (part.done) stream.done = true;
  }
  // Sections whose positions a Viewer Pack file holds (the panel names it):
  // the browser fetches them, the batches carry none.
  function gridStreamFromFile(stream, section) {
    return !!(stream && stream.files && stream.files[String(section)]);
  }
  // Every batch in and every file read.
  function gridStreamComplete(stream) {
    return !!stream && !!stream.done &&
      Object.keys(stream.files || {}).every(function (section) {
        return stream.filesLoaded[section];
      });
  }
  // The positions of the sections in files: all fetched at once, in parallel
  // (the browser keeps them), and written in as they come, the panels drawing
  // again once an animation frame. A file that cannot be read tells the
  // server, which sends this session's grids with their positions again.
  var gridFileParts = [], gridFileFrame = 0;
  // A few files at a time, in panel order (the order the batches come in):
  // all at once they fill the connection and hold back the batches that bring
  // the panels' colours. On a 50 Mbit/s link the first screen of the Allen
  // atlas waited until 6.6 s for its second batch, which came at 2.0 s once
  // the files were cached.
  var GRID_FILES_AT_ONCE = 3;
  function gridStreamFetchFiles(id, view, message) {
    var data = view && view.data, stream = data && data.grid_stream;
    if (!stream || !stream.files || stream.fetching) return;
    stream.fetching = true;
    var queue = (data.panels || []).filter(function (panel) {
      return panel && panel.section != null && stream.files[String(panel.section)];
    }).map(function (panel) { return String(panel.section); });
    function current() {
      var latest = singleView(id, view.dataset_context);
      return latest && latest.data && latest.data.grid_stream === stream ? latest : null;
    }
    function next() {
      if (stream.failed || !queue.length || !current()) return;
      var section = queue.shift();
      var panel = stream.files[section], count = Number(panel.count);
      fetchValidatedSingleGeometryResource(panel.geometry_resource, message, count)
        .then(function (result) {
          var coordinates = result && result.coordinates;
          if (!coordinates || coordinates.x.length !== count) {
            throw new Error('Spatial geometry length mismatch');
          }
          var latest = current();
          if (!latest) return;
          var part = { id: id, fromFile: true, section: [section],
            start: [Number(panel.start)], count: [count],
            x: coordinates.x, y: coordinates.y };
          gridStreamWrite(latest.data, part);
          gridFileParts.push(part);
          if (!gridFileFrame) {
            gridFileFrame = requestAnimationFrame(function () {
              gridFileFrame = 0;
              var parts = gridFileParts;
              gridFileParts = [];
              parts.forEach(gridStreamPaint);
              gridStreamSettle();
            });
          }
        })
        .catch(function () {
          if (stream.failed) return;
          stream.failed = true;
          if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
            Shiny.setInputValue(id + '_projection_resource_failed',
              String(panel.geometry_resource.url || ''), { priority: 'event' });
          }
        })
        .then(next);
    }
    for (var k = 0; k < GRID_FILES_AT_ONCE; k++) next();
  }
  // The first frame of a stream, at full length: its own rows in place.
  function gridStreamExpand(data) {
    var stream = data && data.grid_stream;
    if (!stream || stream.loaded) return;
    var n = Number(stream.rows);
    var projection = gridStreamProjection(data);
    var part = { section: stream.section, start: stream.start, count: stream.count };
    Object.keys(GRID_ROW_FIELDS).forEach(function (field) {
      if (data[field] == null) return;
      part[field] = data[field];
      data[field] = gridStreamArray(data[field], n, GRID_ROW_FIELDS[field], field);
    });
    if (projection) {
      part.projection = { x: projection.x, y: projection.y };
      projection.x = gridStreamArray(projection.x, n, NaN);
      projection.y = gridStreamArray(projection.y, n, NaN);
    }
    // The cells' keys of the first batch: names, and canonical rows when
    // they come from the cell-name resource. A cell still to come is ''.
    if (Array.isArray(data.selection_key) && data.selection_key.length < n) {
      part.selection_key = data.selection_key;
      data.selection_key = new Array(n).fill('');
    }
    if (data.selection_rows != null && data.selection_rows.length < n) {
      part.selection_rows = data.selection_rows;
      data.selection_rows = new Int32Array(n).fill(-1);
    }
    stream.loaded = {};
    stream.files = {};
    stream.filesLoaded = {};
    (data.panels || []).forEach(function (panel) {
      if (panel && panel.section != null && panel.geometry_resource) {
        stream.files[String(panel.section)] = panel;
      }
    });
    stream.done = Number(stream.batches) <= 1;
    gridStreamWrite(data, part);
  }
  // A section waits for its batch and, when its positions are in a file, for
  // the file.
  function gridStreamPending(data, section) {
    var stream = data && data.grid_stream, key = String(section);
    if (!stream || !stream.loaded) return false;
    return (!stream.done && !stream.loaded[key]) ||
      (gridStreamFromFile(stream, key) && !stream.filesLoaded[key]);
  }
  // Batches waiting for the frame `view` now holds go into it; those of
  // older frames are dropped.
  function drainGridRows(id, view) {
    var token = Number(view.render_token);
    gridRowsWaiting = gridRowsWaiting.filter(function (part) {
      if (part.id !== id) return true;
      var partToken = Number(part.render_token);
      if (partToken === token && view.data && view.data.grid_stream) {
        gridStreamWrite(view.data, part);
        return false;
      }
      return partToken > token;
    });
  }
  // The drawn panels of the batch's sections take its rows and draw again.
  function gridStreamPaint(part) {
    var live = gridLive;
    if (!live || live.D !== D || singleActive !== part.id) return;
    var group = catOf(live.mode), field = fieldForMode(live.mode);
    var levels = group ? group.levels.length : 0;
    var starts = [].concat(part.start), counts = [].concat(part.count);
    var map = live.rows, touched = {};
    // The view's cells (D.cells, D.rows) are the frame's key arrays, which
    // gridStreamWrite() has filled: the name index is built anew when asked.
    singleIndexMap = null;
    // Each value of the batch at its cell of the view.
    var copy = function (target, values) {
      if (!target || !values) return;
      for (var s = 0, offset = 0; s < starts.length; s++) {
        var start = Number(starts[s]), count = Number(counts[s]), k, at;
        if (!map) {
          for (k = 0; k < count; k++) target[start + k] = values[offset + k];
        } else {
          for (k = 0; k < count; k++) {
            at = map[start + k];
            if (at != null) target[at] = values[offset + k];
          }
        }
        offset += count;
      }
    };
    var stream = live.data.grid_stream;
    // A batch's positions skip the sections read from files.
    var copyXY = part.fromFile ? copy : function (target, values) {
      if (!target || !values) return;
      var sections = [].concat(part.section);
      for (var s = 0, offset = 0; s < starts.length; s++) {
        if (gridStreamFromFile(stream, sections[s])) continue;
        var start = Number(starts[s]), count = Number(counts[s]), k, at;
        for (k = 0; k < count; k++) {
          at = map ? map[start + k] : start + k;
          if (at != null) target[at] = values[offset + k];
        }
        offset += count;
      }
    };
    var written = [];
    [].concat(part.section).forEach(function (section) {
      (live.spaces[String(section)] || []).forEach(function (spaceId) {
        var space = spaceById[spaceId];
        if (!space) return;
        // Sections share one pair of arrays (sharedSliceGeometry()).
        if (part.x && space.x !== live.data.x && written.indexOf(space.x) < 0) {
          written.push(space.x);
          copyXY(space.x, part.x);
          copyXY(space.y, part.y);
        }
        space._gridPending = gridStreamPending(live.data, section);
        space._unit = null;
        // A section still waiting for its batch or its file draws once both
        // are in: drawing it from half its data was done twice.
        if (!space._gridPending) touched[spaceId] = true;
      });
    });
    if (group && part.group_code) {
      var codes = part.group_code;
      if (ArrayBuffer.isView(codes)) {
        // Codes out of range read as no group (-1), as the frame's do.
        var clean = new Int32Array(codes.length);
        for (var c = 0; c < codes.length; c++) {
          var code = codes[c];
          clean[c] = code >= 0 && code < levels ? code : -1;
        }
        codes = clean;
      } else {
        codes = Array.prototype.map.call(codes, function (value) {
          var code = Number(value);
          return code >= 0 && code < levels ? code : -1;
        });
      }
      copy(group.values, codes);
    }
    if (field && part.color && field.v) {
      var span = (field.max - field.min) || 1, scale = field.scale || 1000;
      var quantised = new Array(part.color.length);
      for (var q = 0; q < part.color.length; q++) {
        var value = Number(part.color[q]);
        quantised[q] = isFinite(value)
          ? Math.round(Math.max(0, Math.min(1, (value - field.min) / span)) * scale)
          : null;
      }
      if (field.raw && field.raw !== live.data.color) copy(field.raw, part.color);
      copy(field.v, quantised);
    }
    var projection = live.projection && spaceById[live.projection];
    if (projection && part.projection) {
      if (projection.x !== gridStreamProjection(live.data).x) {
        copy(projection.x, part.projection.x);
        copy(projection.y, part.projection.y);
      }
      // Every cell is in the embedding: it draws again only now and then.
      live.projectionRows = (live.projectionRows || 0) + 1;
      if (part.done || live.projectionRows % 4 === 0) {
        projection._unit = null;
        touched[live.projection] = true;
      }
    }
    if (part.done && group) legendCounts.delete(group.values);
    panels.forEach(function (p) {
      if (!p.spaceId || !touched[p.spaceId]) return;
      p.gpuDataState = null; p.miniBg = null;
      project(p);
      drawPanel(p);
    });
    updateMoranBadges(touched);
    if (part.done) renderLegend();
  }
  // The stream is over once every batch and file is in and drawn: a file read
  // waits for an animation frame to be drawn, and the last batch can come
  // before it (its section stayed pending).
  function gridStreamSettle() {
    if (gridLive && !gridFileParts.length && !gridFileFrame &&
        gridStreamComplete(gridLive.data.grid_stream)) gridLive = null;
  }
  function onGridRows(buffer) {
    var part = window.CBViewWire.unpack(buffer);
    if (!part || !part.id || !datasetMessageFresh(part)) return;
    var view = singleView(part.id, part.dataset_context);
    var token = Number(part.render_token);
    if (!view || !view.data || Number(view.render_token) < token ||
        !view.data.grid_stream) {
      gridRowsWaiting.push(part);
      return;
    }
    if (Number(view.render_token) !== token) return;
    gridStreamWrite(view.data, part);
    gridStreamPaint(part);
    gridStreamSettle();
  }
  // Columns asked for, or null for the automatic packing.
  // The columns a Columns field (cerebroColumnsInput()) asks for, at most
  // `count`; null for Auto or without the field.
  function columnsFrom(el, count) {
    var cols = el ? parseInt(el.value, 10) : NaN;
    return cols > 0 ? Math.max(1, Math.min(cols, count || cols)) : null;
  }
  // The Columns field of the panels being laid out: Spatial's grid, a split
  // specialist view (`<id>_split_columns`), or Linked views (`coordviews_columns`).
  function gridColumnsChoice(count) {
    var id = sectionGridActive() ? 'spatial_projection_grid_columns'
      : (singleActive ? (singleActive + '_split_columns') : 'coordviews_columns');
    var el = id && document.getElementById(id);
    lockColumns(el);
    var cap = panelCap();
    return cap && el ? Math.max(1, Math.min(cap, count || cap)) : columnsFrom(el, count);
  }
  // Under the panel limit the Columns field is fixed at the limit and cannot be
  // changed; lifting the limit gives it back as it was.
  function lockColumns(el) {
    var instance = el && el.selectize;
    if (!instance) return;
    var cap = panelCap();
    if (cap && !instance.isLocked) {
      el._columnsBefore = instance.getValue();
      if (!instance.options[String(cap)]) {
        instance.addOption({ value: String(cap), label: String(cap) });
      }
      instance.setValue(String(cap), true);
      instance.lock();
    } else if (!cap && instance.isLocked) {
      instance.unlock();
      el._columnsMost = null;  // the options are worked out again
      instance.setValue(el._columnsBefore || 'auto', true);
    }
  }
  // Hovering a chip in a multi-select's Chosen list (multiselect.js announces
  // it) shows where its panel is: a ring round the panel when it is on screen,
  // and a card with the panel's picture, its place in the layout and a map of
  // the layout with what is on screen. The card is also the answer for a panel
  // that was scrolled out of sight, where a ring cannot be seen.
  var chosenPane = null, chosenCard = null, chosenToken = 0, chosenTimer = 0;
  var CHOSEN_PICTURES = { 'cv-pick-bg': 1, 'spatial_projection_grid_background_images': 1 };
  function chosenSpaceId(field, value, group) {
    var found = null;
    if (field === 'cv-pick-proj') {
      found = projectionId(value);
    } else if (field === 'cv-pick-spatial') {
      found = spatialId(value);
    } else if (field === 'spatial_projection_sections') {
      singleGridSpaces.forEach(function (spaceId) {
        var space = spaceById[spaceId];
        if (!found && space && space._gridSection === value) found = spaceId;
      });
    } else if (field === 'cv-pick-bg') {
      var space = pictureSections()[parseInt(value, 10)];
      found = space && space.id;
    } else if (field === 'spatial_projection_grid_background_images') {
      singleGridSpaces.forEach(function (spaceId) {
        var section = spaceById[spaceId];
        if (!found && section && section._gridSection === group) found = spaceId;
      });
    }
    return found;
  }
  // What a Background images item stands for: the picture, in its section.
  function chosenImage(detail, space) {
    if (!space) return null;
    var images = spatialImages(space);
    var id = detail.field === 'cv-pick-bg'
      ? String(detail.value).split('|').slice(1).join('|') : null;
    var held = images.filter(function (im) {
      return id !== null ? String(im.id) === id : (im.label || im.id) === detail.label;
    })[0] || null;
    if (held || detail.field !== 'spatial_projection_grid_background_images') return held;
    return chosenGridPicture(detail, space);
  }
  // The grid frame holds only the picture each section shows. A picture of the
  // list that is not shown is asked for from the server, once for each, and
  // the card is drawn when it arrives.
  var chosenGridPictures = {};
  function chosenGridPicture(detail, space) {
    var key = currentDatasetContextKey() + '::' + detail.value;
    var got = chosenGridPictures[key];
    if (got && got.uri) return { id: detail.value, label: detail.label, uri: got.uri };
    if (!got && typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      chosenGridPictures[key] = { waiting: true };
      Shiny.setInputValue('spatial_background_preview_request',
        { token: detail.value, section: space._gridSection, key: key, nonce: Date.now() },
        { priority: 'event' });
    }
    return null;
  }
  function receiveBackgroundPreview(message) {
    if (!message || !message.uri || !datasetMessageFresh(message)) return;
    chosenGridPictures[message.key] = { uri: message.uri };
    var last = chosenLast;
    if (last && last.field === 'spatial_projection_grid_background_images' &&
        last.value === message.token) {
      showChosenHover(last);
    }
  }
  // The coordinates of a projection or a section that no panel shows (the
  // Linked views' pickers hold them all); null where the browser has none.
  function chosenSource(field, value) {
    if (field === 'cv-pick-proj') {
      var pj = D.projections && D.projections[value];
      return pj && pj.x && pj.y ? { label: projSpaceLabel(value), x: pj.x, y: pj.y, spatial: false } : null;
    }
    if (field === 'cv-pick-spatial') {
      var sample = spatialSamples().filter(function (sm) { return sm.name === value; })[0];
      return sample && sample.x && sample.y
        ? { label: sample.label || sample.name, x: sample.x, y: sample.y, cells: sample._cells, spatial: true }
        : null;
    }
    if (field === 'spatial_projection_sections') return chosenSectionPreview(value);
    if (GENE_FIELDS[field]) return chosenGenePreview(field, value);
    return null;
  }
  // A gene of a gene list (Gene(s), a gene box, an RGB channel): its values come
  // from the server (a sample of them), once for each gene and frame, and are
  // drawn on the projection shown, or, on the Spatial page, on the section.
  // The fields of genes, and the input their page answers the request on.
  var GENE_FIELDS = {
    expression_genes_input: 'expression_gene_preview_request',
    expression_rgb_gene_r: 'expression_gene_preview_request',
    expression_rgb_gene_g: 'expression_gene_preview_request',
    expression_rgb_gene_b: 'expression_gene_preview_request',
    coordviews_gene: 'coordviews_gene_preview_request',
    coordviews_gene_r: 'coordviews_gene_preview_request',
    coordviews_gene_g: 'coordviews_gene_preview_request',
    coordviews_gene_b: 'coordviews_gene_preview_request',
    spatial_projection_feature_to_display: 'spatial_gene_preview_request',
    spatial_projection_coexpr_r: 'spatial_gene_preview_request',
    spatial_projection_coexpr_g: 'spatial_gene_preview_request',
    spatial_projection_coexpr_b: 'spatial_gene_preview_request'
  };
  // An RGB channel's box previews in the channel's colour.
  var CHANNEL_COLORS = { r: [220, 38, 38], g: [22, 163, 74], b: [37, 99, 235] };
  function geneChannelColor(field, t) {
    var m = /(?:_|coexpr_)(r|g|b)$/.exec(field);
    var c = m && field !== 'coordviews_gene' ? CHANNEL_COLORS[m[1]] : null;
    if (!c) return null;
    t = Math.max(0, Math.min(1, t));
    var mix = function (to) { return Math.round(232 + (to - 232) * t); };
    return 'rgb(' + mix(c[0]) + ',' + mix(c[1]) + ',' + mix(c[2]) + ')';
  }
  var chosenGeneRows = { frame: null, rows: {} };
  function chosenGenePalette(panel) {
    var colorField = null;
    try { colorField = fieldForMode(panelColorMode(panel)); } catch (e) { colorField = null; }
    return colorField && colorField.palette && colorField.palette.length >= 256
      ? colorField.palette : null;
  }
  function chosenGenePreview(field, gene) {
    var spatialPage = GENE_FIELDS[field] === 'spatial_gene_preview_request';
    if (chosenGeneRows.frame !== D) chosenGeneRows = { frame: D, rows: {} };
    // The projection shown (Linked views may show sections too, which list
    // only the cells they hold).
    var shown = panels.filter(function (p) {
      return p.spaceId && p.pane && visibleRect(p.pane);
    });
    if (spatialPage) {
      // The Spatial page draws the section first chosen, from the sample alone.
      var sections = document.getElementById('spatial_projection_sections');
      var items = sections && sections.selectize && sections.selectize.items;
      var section = items && items[0];
      if (!section) return null;
      // The embedding beside the sections, when the page shows one, is drawn
      // from the cells of every section chosen.
      var beside = document.getElementById('spatial_projection_grid_projection');
      var embedding = beside && beside.value && beside.value !== '__none__' && items.length > 1
        ? beside.value : '';
      var skey = currentDatasetContextKey() + '::' + section + '::' + gene + '::' + embedding +
        '::' + (embedding ? items.join('|') : '');
      var got = chosenGeneRows.rows[skey];
      if (got && got.v) {
        var spalette = chosenGenePalette(shown[0]);
        var part = function (label, data) {
          var order = [];
          for (var q = 0; q < data.v.length; q++) order.push(q);
          order.sort(function (a, b) { return data.v[a] - data.v[b]; });
          return { label: label, x: data.x, y: data.y, spatial: !!data.section, noMap: true,
            picks: order,
            colorAt: function (i) {
              var t = got.max > 0 ? data.v[i] / got.max : 0;
              return geneChannelColor(field, t) ||
                (spalette ? spalette[Math.round(Math.max(0, Math.min(1, t)) * 255)] : viridisCss(t));
            } };
        };
        var one = part(section, { x: got.x, y: got.y, v: got.v, section: true });
        var note = 'Expression, 0 to ' + got.max.toFixed(1) + ' (this gene alone)';
        if (got.embedding) {
          return { label: gene, noMap: true, note: note,
            pair: [part(got.embedding.label, got.embedding), one] };
        }
        one.label = gene + ' · ' + section;
        one.note = 'Expression on ' + section + ', 0 to ' + got.max.toFixed(1) + ' (this gene alone)';
        return one;
      }
      if (!got && typeof Shiny !== 'undefined' && Shiny.setInputValue) {
        chosenGeneRows.rows[skey] = { waiting: true };
        Shiny.setInputValue(GENE_FIELDS[field],
          { gene: gene, section: section, embedding: embedding, sections: items.slice(),
            key: skey, nonce: Date.now() },
          { priority: 'event' });
      }
      return null;
    }
    var panel = shown.filter(function (p) {
      var sp = spaceById[p.spaceId];
      return sp && !sp._cells && sp.x && sp.x.length === D.n;
    })[0] || shown[0];
    var space = panel && spaceById[panel.spaceId];
    if (!space || !space.x || !space.y) return null;
    var held = chosenGeneRows.rows[gene];
    if (held && held.v) {
      if (held.n !== space.x.length) return null;   // not the cells of this plot
      var picks = [];
      for (var k = 0; k < held.v.length; k++) picks.push(k);
      picks.sort(function (a, b) { return held.v[a] - held.v[b]; });
      // The colours the plot has for expression, so the card reads like it.
      var palette = chosenGenePalette(panel);
      return { label: gene, x: space.x, y: space.y, spatial: false, noMap: true,
        picks: picks.map(function (k) { return k * held.step; }),
        colorAt: function (i) {
          var v = held.v[i / held.step], t = held.max > 0 ? v / held.max : 0;
          return geneChannelColor(field, t) ||
            (palette ? palette[Math.round(Math.max(0, Math.min(1, t)) * 255)] : viridisCss(t));
        },
        note: 'Expression on this plot, 0 to ' + held.max.toFixed(1) + ' (this gene alone)' };
    }
    if (!held && typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      chosenGeneRows.rows[gene] = { waiting: true };
      Shiny.setInputValue(GENE_FIELDS[field],
        { gene: gene, key: currentDatasetContextKey() + '::' + gene, nonce: Date.now() },
        { priority: 'event' });
    }
    return null;
  }
  function receiveGenePreview(message) {
    if (!message || !message.v || !datasetMessageFresh(message)) return;
    if (chosenGeneRows.frame !== D) chosenGeneRows = { frame: D, rows: {} };
    if (message.section != null) {
      var emb = message.embedding;
      chosenGeneRows.rows[message.key] = { v: [].concat(message.v), x: [].concat(message.x),
        y: [].concat(message.y), max: message.max,
        embedding: emb && emb.v ? { label: emb.label, v: [].concat(emb.v), x: [].concat(emb.x),
          y: [].concat(emb.y) } : null };
    } else {
      chosenGeneRows.rows[message.gene] = { v: [].concat(message.v), n: message.n,
        step: message.step, max: message.max };
    }
    var last = chosenLast;
    if (last && GENE_FIELDS[last.field] && last.value === message.gene) {
      showChosenHover(last);
    }
  }
  // Spatial's sections not chosen have no points in the browser: the server
  // sends a small sample of positions, once for each, when one is pointed at.
  var chosenSectionPreviews = {}, chosenLast = null;
  function chosenSectionPreview(section) {
    var key = currentDatasetContextKey() + '::' + section;
    var held = chosenSectionPreviews[key];
    if (held && held.x) return held;
    if (!held && typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      chosenSectionPreviews[key] = { waiting: true };
      Shiny.setInputValue('spatial_section_preview_request',
        { section: section, key: key, nonce: Date.now() }, { priority: 'event' });
    }
    return null;
  }
  function receiveSectionPreview(message) {
    if (!message || !message.x || !message.y || !datasetMessageFresh(message)) return;
    chosenSectionPreviews[message.key] = { label: message.section, x: message.x, y: message.y,
      spatial: true, mono: true };
    var last = chosenLast;
    if (last && last.field === 'spatial_projection_sections' && last.value === message.section) {
      showChosenHover(last);
    }
  }
  function chosenLayout(target) {
    var cells = [];
    panels.forEach(function (p) {
      if (!p.spaceId || !p.pane || !visibleRect(p.pane)) return;
      var rect = p.pane.getBoundingClientRect();
      cells.push({ panel: p, left: rect.left, top: rect.top,
        on: rect.bottom > 0 && rect.top < window.innerHeight &&
          rect.right > 0 && rect.left < window.innerWidth });
    });
    var edges = function (key) {
      var out = [];
      cells.map(function (c) { return c[key]; }).sort(function (a, b) { return a - b; })
        .forEach(function (v) { if (!out.length || v - out[out.length - 1] > 8) out.push(v); });
      return out;
    };
    var lefts = edges('left'), tops = edges('top');
    var near = function (list, v) {
      var at = 0;
      list.forEach(function (x, i) { if (Math.abs(x - v) < Math.abs(list[at] - v)) at = i; });
      return at;
    };
    cells.forEach(function (c) {
      c.col = near(lefts, c.left); c.row = near(tops, c.top); c.me = c.panel === target;
    });
    return { cells: cells, cols: lefts.length, rows: tops.length };
  }
  // A panel far off the screen is neither sized nor drawn until it comes near
  // (offStage()); the thumbnail draws it once, as scrolling to it would.
  function chosenEnsureDrawn(p) {
    if (!(p._pendingSize || p._resizedUndrawn)) return;
    try {
      if (p._pendingSize) resizePanel(p, p._pendingSize[0], p._pendingSize[1]);
      var state = shownState(p);
      draw(p, state.mask, state.count);
    } catch (e) { /* the thumbnail stays blank */ }
  }
  // The thumbnail fills a box of CHOSEN_W x CHOSEN_H CSS px with what it shows:
  // the box takes the aspect of the content, so nothing is letterboxed.
  var CHOSEN_W = 232, CHOSEN_H = 176, CHOSEN_PAIR_W = 150;
  function chosenCanvas(aw, ah, boxW, boxH) {
    var s = Math.min((boxW || CHOSEN_W) / aw, (boxH || CHOSEN_H) / ah);
    var w = Math.max(48, Math.round(aw * s)), h = Math.max(48, Math.round(ah * s));
    var canvas = document.createElement('canvas');
    canvas.width = w * 2; canvas.height = h * 2;   // twice the size: sharp on screens that scale
    canvas.style.width = w + 'px'; canvas.style.height = h + 'px';
    canvas.className = 'cv-chosen-thumb';
    return canvas;
  }
  // The part of the panel's canvas the points are drawn in (CSS px): the
  // aspect-fitted plot area of a panel that is not zoomed, else all of it.
  function chosenPlotRect(p, cssW, cssH) {
    var x = p._sox, y = p._soy, w = p._SX, h = p._SY;
    if (p.view || !(w > 0 && h > 0) || !isFinite(x + y)) return { x: 0, y: 0, w: cssW, h: cssH };
    x = Math.max(0, x); y = Math.max(0, y);
    return { x: x, y: y, w: Math.min(cssW - x, w), h: Math.min(cssH - y, h) };
  }
  // A section's (or projection's) coordinates alone: the layers of the points,
  // not the picture behind them, which belongs to the Background images.
  function chosenPointsThumb(panel) {
    chosenEnsureDrawn(panel);
    var box = panel.canvas.getBoundingClientRect();
    if (!(box.width > 0 && box.height > 0)) return null;
    var r = chosenPlotRect(panel, box.width, box.height);
    if (!(r.w > 0 && r.h > 0)) return null;
    var canvas = chosenCanvas(r.w, r.h);
    var context = canvas.getContext('2d');
    if (!context) return null;
    var paint = function (gpuLayer) {
      context.fillStyle = '#ffffff';
      context.fillRect(0, 0, canvas.width, canvas.height);
      [gpuLayer, panel.canvas].forEach(function (layer) {
        if (!layer) return;
        var k = (layer.width || layer.naturalWidth) / box.width;
        try {
          context.drawImage(layer, r.x * k, r.y * k, r.w * k, r.h * k,
            0, 0, canvas.width, canvas.height);
        } catch (e) { /* blank */ }
      });
    };
    var gpu = panel.gpuCanvas || panel.pane.querySelector('.cv-gpu-layer');
    var gpuOn = gpu && gpu.style.display !== 'none';
    paint(gpuOn ? gpu : null);
    // A WebGL layer that drawImage() cannot copy (some browsers hand back an
    // empty image) is read as a picture instead, then the layers are redrawn.
    if (gpuOn && !chosenHasInk(context, canvas.width, canvas.height)) {
      var picture = new Image();
      picture.onload = function () { paint(picture); };
      try { picture.src = gpu.toDataURL('image/png'); } catch (e) { /* blank */ }
    }
    return canvas;
  }
  // A projection or section no panel shows: its points, drawn small, in the
  // colours the views use (a sample of at most 20000 cells).
  function chosenSketch(src, box) {
    if (src.pair) return chosenSketchPair(src.pair);
    var ref = panels.filter(function (p) {
      return p.spaceId && p.pane && visibleRect(p.pane) && p.ok;
    })[0];
    var free = src.mono || src.picks;
    if (!ref && !free) return null;
    var xs = src.x, ys = src.y, cells = src.cells, picks = src.picks;
    var m = picks ? picks.length : cells ? cells.length : xs.length;
    if (!m) return null;
    var step = picks ? 1 : Math.max(1, Math.ceil(m / 20000));
    var mask = null;
    try { mask = free ? null : shownState(ref).mask; } catch (e) { mask = null; }
    var idx = [], x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
    for (var c = 0; c < m; c += step) {
      var i = picks ? picks[c] : cells ? cells[c] : c, xv = xs[i], yv = ys[i];
      if (xv == null || yv == null || isNaN(xv) || isNaN(yv)) continue;
      if (mask && mask.length > i && !mask[i]) continue;
      idx.push(i);
      if (xv < x0) x0 = xv; if (xv > x1) x1 = xv;
      if (yv < y0) y0 = yv; if (yv > y1) y1 = yv;
    }
    if (!idx.length) return null;
    var dw = (x1 - x0) || 1, dh = (y1 - y0) || 1;
    var aspect = src.spatial ? Math.max(0.3, Math.min(3.5, dw / dh)) : 4 / 3;
    var canvas = chosenCanvas(aspect * 100, 100, box && box[0], box && box[1]);
    var context = canvas.getContext('2d');
    if (!context) return null;
    context.fillStyle = '#ffffff';
    context.fillRect(0, 0, canvas.width, canvas.height);
    var pad = 8, iw = canvas.width - 2 * pad, ih = canvas.height - 2 * pad;
    var radius = Math.max(1.4, Math.min(4, 0.5 * Math.sqrt(iw * ih / idx.length)));
    var buckets = {};
    idx.forEach(function (i) {
      var col;
      try {
        col = src.colorAt ? src.colorAt(i) : src.mono ? '#4b5563' : colorOf(i, ref);
      } catch (e) { col = '#888888'; }
      (buckets[col] || (buckets[col] = [])).push(i);
    });
    Object.keys(buckets).forEach(function (col) {
      context.fillStyle = col;
      context.beginPath();
      buckets[col].forEach(function (i) {
        var px = pad + (xs[i] - x0) / dw * iw, py = pad + (1 - (ys[i] - y0) / dh) * ih;
        context.moveTo(px + radius, py);
        context.arc(px, py, radius, 0, 6.2832);
      });
      context.fill();
    });
    return canvas;
  }
  // Two sketches side by side, each named below: the embedding and the section.
  function chosenSketchPair(parts) {
    var row = document.createElement('div');
    row.className = 'cv-chosen-pair';
    parts.forEach(function (part) {
      var cell = document.createElement('div');
      var canvas = chosenSketch(part, [CHOSEN_PAIR_W, CHOSEN_H]);
      if (!canvas) return;
      cell.appendChild(canvas);
      var name = document.createElement('div');
      name.className = 'cv-chosen-note';
      name.textContent = part.label;
      cell.appendChild(name);
      row.appendChild(cell);
    });
    return row.childNodes.length ? row : null;
  }
  // A Background images chip shows its picture: the file itself, whole.
  function chosenPictureThumb(space, img) {
    if (!img) return null;
    var holder = document.createElement('div');
    holder.className = 'cv-chosen-wait';
    holder.textContent = 'Loading the picture…';
    var show = function (el) {
      var w = el.naturalWidth || el.width, h = el.naturalHeight || el.height;
      if (!(w > 0 && h > 0) || !holder.parentNode) return;
      var canvas = chosenCanvas(w, h);
      var context = canvas.getContext('2d');
      if (!context) return;
      context.fillStyle = '#ffffff';
      context.fillRect(0, 0, canvas.width, canvas.height);
      context.drawImage(el, 0, 0, canvas.width, canvas.height);
      holder.parentNode.replaceChild(canvas, holder);
    };
    var active = currentImage(space);
    var key = img.uri && decodedImageKey(img.uri);
    var ready = (active && active.id === img.id && space._imgEl && space._imgReady && space._imgEl) ||
      (key && decodedImages.get(key));
    var fetchPicture = function () {
      var im = new Image();
      im.onload = function () { show(im); };
      im.onerror = function () { holder.textContent = 'The picture could not be read'; };
      im.src = img.uri;
    };
    holder._load = function () {
      if (ready) { show(ready); return; }
      if (img.uri) { fetchPicture(); return; }
      if (!img.asset_key) { holder.textContent = 'This picture is not available'; return; }
      // A picture the server sends on request: asked for, then waited for.
      requestDeferredAsset(img.asset_key);
      var tries = 0;
      var wait = setInterval(function () {
        if (img.uri) { clearInterval(wait); if (holder.parentNode) fetchPicture(); }
        else if (++tries > 40 || !holder.parentNode) clearInterval(wait);
      }, 250);
    };
    return holder;
  }
  function chosenHasInk(context, W, H) {
    try {
      var data = context.getImageData(0, 0, W, H).data;
      for (var i = 0; i < data.length; i += 4) {
        if (data[i] < 250 || data[i + 1] < 250 || data[i + 2] < 250) return true;
      }
    } catch (e) { return true; }
    return false;
  }
  // A panel drawn just now may paint a moment later (its renderer attaches
  // asynchronously): the thumbnail is made again until it has something in it.
  function chosenRefresh(panel, thumb, token, tries) {
    if (tries <= 0) return;
    setTimeout(function () {
      if (token !== chosenToken || !thumb.parentNode) return;
      if (chosenHasInk(thumb.getContext('2d'), thumb.width, thumb.height)) return;
      var next = chosenPointsThumb(panel);
      if (!next) return;
      thumb.parentNode.replaceChild(next, thumb);
      chosenRefresh(panel, next, token, tries - 1);
    }, 250);
  }
  function hideChosenHover() {
    chosenToken++;
    if (chosenPane) chosenPane.classList.remove('cv-chosen-hover');
    chosenPane = null;
    if (chosenCard) chosenCard.style.display = 'none';
  }
  function showChosenHover(detail) {
    hideChosenHover();
    if (!D || detail.value == null) return;
    var isPicture = !!CHOSEN_PICTURES[detail.field];
    var spaceId = chosenSpaceId(detail.field, detail.value, detail.group);
    var panel = spaceId && panels.filter(function (p) {
      return p.spaceId === spaceId && p.pane && visibleRect(p.pane);
    })[0] || null;
    var space = spaceId ? spaceById[spaceId] : null;
    var image = isPicture ? chosenImage(detail, space) : null;
    var source = !panel && !isPicture ? chosenSource(detail.field, detail.value) : null;
    if (isPicture ? !image : !(panel || source)) return;
    var layout = chosenLayout(panel);
    var me = layout.cells.filter(function (c) { return c.me; })[0] || null;
    if (me && me.on) {
      chosenPane = panel.pane;
      chosenPane.classList.add('cv-chosen-hover');
    }
    if (!chosenCard) {
      chosenCard = document.createElement('div');
      chosenCard.className = 'cv-chosen-card';
      document.body.appendChild(chosenCard);
    }
    var card = chosenCard;
    card.textContent = '';
    // Two thumbnails side by side (a gene on Spatial with an embedding) need more room.
    card.style.width = source && source.pair ? '336px' : '';
    var thumb = isPicture ? chosenPictureThumb(space, image)
      : panel ? chosenPointsThumb(panel) : chosenSketch(source);
    if (thumb) {
      card.appendChild(thumb);
      if (isPicture) thumb._load && thumb._load();
      else if (panel) chosenRefresh(panel, thumb, chosenToken, 6);
    }
    var title = panel && panel.pane.querySelector('.cv-ptitle');
    var name = document.createElement('div');
    name.className = 'cv-chosen-name';
    name.textContent = (title && title.textContent.trim()) ||
      (space && space.label) || (source && source.label) || '';
    if (image) name.textContent += ' · ' + (image.label || image.id);
    card.appendChild(name);
    var place = document.createElement('div');
    place.className = 'cv-chosen-note';
    if (source && source.note) {
      place.textContent = source.note;
    } else if (!me) {
      place.textContent = isPicture ? 'Its section is not on screen' : 'Not in the views yet';
    } else {
      var where = me.on ? 'on screen'
        : (me.top < 0 ? 'above the screen' : 'below the screen');
      place.textContent = layout.rows > 1 || layout.cols > 1
        ? 'Row ' + (me.row + 1) + ', column ' + (me.col + 1) + ' · ' + where
        : where;
    }
    card.appendChild(place);
    if (layout.cells.length > 1 && !(source && source.noMap)) {
      var map = document.createElement('div');
      map.className = 'cv-chosen-map';
      var cw = Math.max(4, Math.min(18, Math.floor(150 / layout.cols) - 3));
      var ch = Math.max(3, Math.min(11, Math.floor(70 / layout.rows) - 3));
      map.style.gridTemplateColumns = 'repeat(' + layout.cols + ',' + cw + 'px)';
      layout.cells.forEach(function (c) {
        var cell = document.createElement('i');
        cell.style.gridColumn = String(c.col + 1);
        cell.style.gridRow = String(c.row + 1);
        cell.style.height = ch + 'px';
        if (c.me) cell.className = 'is-me';
        if (!c.on) cell.className += ' is-off';
        map.appendChild(cell);
      });
      card.appendChild(map);
      var legend = document.createElement('div');
      legend.className = 'cv-chosen-note';
      legend.textContent = 'Solid: on screen. Dashed: out of sight.';
      card.appendChild(legend);
    }
    card.style.display = 'block';
    var side = 'right';
    var left = detail.dropdown.right + 12;
    if (left + card.offsetWidth > window.innerWidth - 8) {
      side = 'left';
      left = Math.max(8, detail.dropdown.left - 12 - card.offsetWidth);
    }
    var middle = detail.chip.top + detail.chip.height / 2;
    var top = Math.max(8, Math.min(window.innerHeight - card.offsetHeight - 8,
      middle - card.offsetHeight / 2));
    card.style.left = left + 'px';
    card.style.top = top + 'px';
    card.setAttribute('data-side', side);
    card.style.setProperty('--cv-chosen-arrow', Math.round(middle - top - 5) + 'px');
  }
  if (typeof window !== 'undefined' && window.addEventListener) window.addEventListener('cerebro:chosen-hover', function (event) {
    var detail = event.detail || {};
    chosenLast = detail.value != null ? detail : null;
    clearTimeout(chosenTimer);
    // A list of genes is long: the pointer passes many on its way, and only
    // the one it rests on is asked for.
    if (GENE_FIELDS[detail.field] && detail.value != null) {
      hideChosenHover();
      chosenTimer = setTimeout(function () { showChosenHover(detail); }, 180);
      return;
    }
    showChosenHover(detail);
  });

  // The Columns field offers Auto and 1..N, N being what the layout can use:
  // no more columns than panels, and no more than fit at the panel's minimum
  // width (50 panels in a 1400 px window still allow only a handful). What the
  // user picked is remembered, so a window that grows again gets it back.
  function limitColumnsChoices(el, most) {
    var instance = el && el.selectize;
    if (!instance || instance.isLocked) return;
    most = Math.max(1, Math.min(8, most));
    if (!el._columnsListened) {
      el._columnsListened = true;
      instance.on('change', function (value) { el._columnsAsked = value; });
    }
    if (el._columnsMost === most) return;
    el._columnsMost = most;
    var asked = el._columnsAsked || instance.getValue() || 'auto';
    instance.clear(true);  // clearOptions() keeps the selected one
    instance.clearOptions();
    instance.addOption({ value: 'auto', label: 'Auto' });
    for (var i = 1; i <= most; i++) {
      instance.addOption({ value: String(i), label: String(i) });
    }
    var cols = parseInt(asked, 10);
    instance.setValue(cols > 0 ? String(Math.min(cols, most)) : 'auto', true);
  }
  function gridSyncZoom() {
    if (sectionGridActive()) {
      var el = document.getElementById('spatial_projection_grid_sync_zoom');
      // A dropdown of "on" / "off" (a switch in older layouts).
      return !!el && (el.tagName === 'SELECT' ? el.value === 'on' : !!el.checked);
    }
    if (singleActive && singleSpaceIds.length > 1) {
      var splitEl = document.getElementById(singleActive + '_split_sync_zoom');
      return !!splitEl && (splitEl.tagName === 'SELECT' ? splitEl.value === 'on' : !!splitEl.checked);
    }
    return false;
  }
  // Where each shown section's panel is, by section: the panels are slots
  // that change sections when the grid changes.
  function gridPaneRects() {
    var out = {};
    panels.forEach(function (p) {
      if (!p.spaceId || !p.pane || p.pane.classList.contains('cv-hidden')) return;
      var r = p.pane.getBoundingClientRect();
      if (r.width && r.height) out[p.spaceId] = r;
    });
    return out;
  }
  // A section added, removed or moved: each panel glides from where its section
  // was, and a section new to the grid fades in (FLIP: the panels are laid out
  // in place first, then moved back and released). Transforms only, on the
  // compositor; past 36 panels, or with reduced motion, they just appear.
  var GRID_MOVE_MAX = 36;
  function animateGridChange(before) {
    if (!before || typeof window === 'undefined' || (window.matchMedia &&
        window.matchMedia('(prefers-reduced-motion: reduce)').matches)) return;
    var shown = panels.filter(function (p) {
      return p.spaceId && p.pane && !p.pane.classList.contains('cv-hidden');
    });
    if (!shown.length || shown.length > GRID_MOVE_MAX) return;
    var viewH = window.innerHeight || 1000;
    shown.forEach(function (p) {
      var pane = p.pane, to = pane.getBoundingClientRect();
      if (!to.width || to.bottom < -viewH || to.top > 2 * viewH) return;
      var from = before[p.spaceId];
      pane.style.transition = 'none';
      if (from) {
        var dx = from.left - to.left, dy = from.top - to.top;
        var scale = Math.min(from.width / to.width, from.height / to.height);
        if (Math.abs(dx) < 1 && Math.abs(dy) < 1 && Math.abs(scale - 1) < 0.01) {
          pane.style.transition = '';
          return;
        }
        pane.style.transformOrigin = 'top left';
        pane.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(' + scale + ')';
      } else {
        pane.style.transformOrigin = 'center';
        pane.style.opacity = '0';
        pane.style.transform = 'scale(.96)';
      }
      void pane.offsetWidth;
      pane.style.transition = 'transform .3s cubic-bezier(.2, .8, .2, 1), opacity .24s ease';
      pane.style.transform = '';
      pane.style.opacity = '';
      clearTimeout(pane._gridMoveTimer);
      pane._gridMoveTimer = setTimeout(function () {
        pane.style.transition = '';
        pane.style.transformOrigin = '';
      }, 340);
    });
  }
  function applySectionGrid() {
    if (!sectionGridActive() || !D) return;
    var next = gridShownSpaces();
    if (next.join('|') !== singleSpaceIds.join('|')) {
      var before = focusPanel ? null : gridPaneRects();
      singleSpaceIds = next;
      // A section shown for the first time loads its own image now.
      next.forEach(function (spaceId) {
        var space = spaceById[spaceId];
        if (space && space._imgToken == null && isSpatialSpace(space)) {
          loadSpaceImage(space);
        }
      });
      ensurePanelSlots(next.length); buildPanels(); layoutPanels();
    }
    _layoutKey = null;
    resizeAll();
    drawAll();
    if (before) animateGridChange(before);
    if (gridSyncZoom()) {
      var first = panels.filter(function (p) {
        return singleGridSpaces.indexOf(p.spaceId) >= 0;
      })[0];
      if (first) syncGridView(first);
    }
  }
  // With Sync zoom on, the other panels follow a panel's camera. On Spatial's
  // section grid only sections sync with each other; on split projection views
  // all split panels share the same coordinate space and sync together.
  function syncGridView(source) {
    if (gridSyncing || !source || !gridSyncZoom() ||
        singleSpaceIds.indexOf(source.spaceId) < 0) return;
    var spatialGrid = sectionGridActive();
    if (spatialGrid && singleGridSpaces.indexOf(source.spaceId) < 0) return;
    gridSyncing = true;
    try {
      panels.forEach(function (p) {
        if (p === source || singleSpaceIds.indexOf(p.spaceId) < 0) return;
        if (spatialGrid && singleGridSpaces.indexOf(p.spaceId) < 0) return;
        p.view = source.view ? clampView(p, {
          cx: source.view.cx, cy: source.view.cy, span: source.view.span
        }) : null;
        project(p);
        drawPanel(p);
      });
    } finally {
      gridSyncing = false;
    }
  }
  // Switching between one section and the grid needs a new frame from the
  // server. Until it is drawn, a skeleton of the coming layout (one card per
  // panel, titled) covers the old panels at once, so the click is answered
  // where it was made; the drawn frame then fades in under it.
  var gridSkeleton = null, gridSkeletonTimer = 0, lastGridAspect = 1.3;
  var gridSkeletonLayout = null;
  function selectLabels(id) {
    var el = document.getElementById(id);
    if (!el) return [];
    if (el.selectize) {
      return el.selectize.items.map(function (value) {
        var option = el.selectize.options[value];
        return option ? String(option.label || option.text || value) : String(value);
      });
    }
    return Array.prototype.map.call(el.selectedOptions || [], function (option) {
      return option.text || option.value;
    });
  }
  function hideGridSkeleton() {
    clearTimeout(gridSkeletonTimer);
    var skeleton = gridSkeleton;
    gridSkeleton = null;
    gridSkeletonLayout = null;
    var host = document.querySelector('.coordviews-page .cv-panes');
    if (host && host.classList.contains('cv-panes-pending')) {
      host.classList.remove('cv-panes-pending');
      host.classList.add('cv-panes-enter');
      setTimeout(function () { host.classList.remove('cv-panes-enter'); }, 300);
    }
    if (!skeleton) return;
    skeleton.classList.add('cv-grid-skeleton-out');
    setTimeout(function () { if (skeleton.parentNode) skeleton.parentNode.removeChild(skeleton); }, 260);
  }
  function showGridSkeleton(layout) {
    var host = document.querySelector('.coordviews-page .cv-panes');
    var page = host && host.closest('.tab-pane');
    if (!host || !page || !page.classList.contains('active')) return;
    var labels;
    if (layout === 'grid') {
      labels = selectLabels('spatial_projection_sections');
      if (panelCap()) labels = labels.slice(0, panelCap());
      var embedding = document.getElementById('spatial_projection_grid_projection');
      if (embedding && embedding.value && embedding.value !== '__none__') {
        labels = [embedding.value].concat(labels);
      }
    } else {
      labels = selectLabels('spatial_projection_sections').slice(0, 1);
    }
    if (!labels.length) return;
    hideGridSkeleton();
    var rect = host.getBoundingClientRect();
    var gap = parseFloat(getComputedStyle(host).columnGap) || 8;
    var scrollHost = host.closest('.content-wrapper');
    var availH = Math.max(240, visibleHeight(scrollHost) - Math.max(0, rect.top) - 2 * VIEWPORT_GUTTER);
    var pack = layout === 'grid'
      ? sectionGridPacking(labels.length, rect.width, availH, 18, 58, gap, lastGridAspect,
        columnsFrom(document.getElementById('spatial_projection_grid_columns'), labels.length))
      : { cols: 1, height: Math.max(240, availH - 58) };
    var skeleton = document.createElement('div');
    skeleton.className = 'cv-grid-skeleton';
    // Over the panels, which keep their size underneath (the engine measures
    // them), cut to the window.
    var parent = host.parentNode;
    if (getComputedStyle(parent).position === 'static') parent.style.position = 'relative';
    skeleton.style.top = host.offsetTop + 'px';
    skeleton.style.left = host.offsetLeft + 'px';
    skeleton.style.width = host.offsetWidth + 'px';
    skeleton.style.maxHeight = Math.round(availH) + 'px';
    skeleton.setAttribute('aria-hidden', 'true');
    skeleton.style.gridTemplateColumns = 'repeat(' + pack.cols + ', minmax(0, 1fr))';
    skeleton.style.gap = gap + 'px';
    skeleton.innerHTML = labels.map(function (label) {
      return '<div class="cv-grid-skeleton-card"><div class="cv-grid-skeleton-title">' +
        esc(label) + '</div><div class="cv-grid-skeleton-plot" style="height:' +
        Math.round(pack.height) + 'px"></div></div>';
    }).join('') +
      // A turning ring, which a busy page keeps turning (a transform
      // animation runs off the main thread) while the sections load.
      '<div class="cv-grid-spinner" role="status" aria-label="Loading sections"></div>';
    host.parentNode.insertBefore(skeleton, host);
    host.classList.add('cv-panes-pending');
    gridSkeleton = skeleton;
    gridSkeletonLayout = layout;
    // A frame that never comes (an error, a data set switch) must not leave
    // the page covered.
    gridSkeletonTimer = setTimeout(hideGridSkeleton, 30000);
  }
  function wireSectionGrid() {
    if (!window.jQuery) return;
    // A grid panel's title shows only its section (the single view). With a
    // panel enlarged, a thumbnail's title enlarges it instead, as a photo
    // viewer's thumbnails do.
    document.addEventListener('click', function (event) {
      var title = event.target.closest && event.target.closest('.cv-ptitle');
      if (!title || !sectionGridActive()) return;
      var pane = title.closest('.cv-pane');
      var panel = panels.filter(function (p) { return p.pane === pane; })[0];
      if (focusPanel) {
        if (panel && panel.key !== focusPanel) setFocusPanel(panel.key);
        return;
      }
      var space = panel && spaceById[panel.spaceId];
      var el = document.getElementById('spatial_projection_sections');
      if (!space || space._gridSection == null || !el || !el.selectize) return;
      el.selectize.setValue([space._gridSection]);
    });
    document.addEventListener('mouseover', function (event) {
      var title = event.target.closest && event.target.closest('.cv-ptitle');
      if (!title) return;
      title.title = !sectionGridActive() ? ''
        : (focusPanel ? 'Enlarge this section' : 'Show only this section');
      title.classList.toggle('cv-ptitle-link', sectionGridActive());
    });
    window.addEventListener('cerebro:cell-view-ready', function (event) {
      if (!gridSkeleton || !event.detail || event.detail.id !== 'spatial_projection') return;
      // Only the frame of the layout asked for ends the wait.
      if (sectionGridActive() !== (gridSkeletonLayout === 'grid')) return;
      if (sectionGridActive()) lastGridAspect = sectionGridAspect();
      hideGridSkeleton();
    });
    window.jQuery(document).on('shiny:inputchanged.cerebroSectionGrid', function (event) {
      // Sections: one is the single view, several the grid. Only a change
      // between the two waits for a frame (the input also fires when its
      // control binds with what is on screen); a change among several only
      // rearranges the drawn panels.
      if (event.name === 'spatial_projection_sections' && singleActive === 'spatial_projection') {
        var count = Array.isArray(event.value) ? event.value.length : (event.value ? 1 : 0);
        if (!count) return;
        var wanted = count > 1 ? 'grid' : 'single';
        if ((wanted === 'grid') !== sectionGridActive() ||
            (wanted === 'grid' && !gridFrameHolds(event.value))) {
          setTimeout(function () { showGridSkeleton(wanted); }, 0);
        } else if (wanted === 'grid') {
          setTimeout(applySectionGrid, 0);
        }
        return;
      }
      if (event.name === 'spatial_projection_grid_columns' ||
          event.name === 'spatial_projection_grid_sync_zoom') {
        // The input's new value is in the DOM once the event has run.
        setTimeout(applySectionGrid, 0);
      }
      if (event.name === 'coordviews_columns') {
        setTimeout(function () {
          if (!D || singleActive) return;
          _layoutKey = null;
          flipLayout(function () { resizeAll(); drawAll(); });
        }, 0);
      }
      var splitMatch = /^(overview_projection|expression_projection|trajectory_projection|ir_clonalUMAP_projection)_split_(columns|sync_zoom)$/.exec(event.name);
      if (splitMatch) {
        setTimeout(function () {
          if (!D || singleActive !== splitMatch[1]) return;
          _layoutKey = null;
          resizeAll();
          drawAll();
          if (splitMatch[2] === 'sync_zoom' && gridSyncZoom()) {
            var first = panels.filter(function (p) {
              return p.spaceId && singleSpaceIds.indexOf(p.spaceId) >= 0;
            })[0];
            if (first) syncGridView(first);
          }
        }, 0);
      }
    });
  }

  // One RGB channel drawn on its own: the same 8-bit intensities and
  // low-expression threshold as the composite, with only this channel
  // enabled. Raw values stay for hover and selection summaries. Returns the
  // field's colour mode; D.rgb is the frame's (singleRgbData()).
  var RGB_CHANNEL_NAMES = ['Red', 'Green', 'Blue'];
  // A panel's title; an RGB channel's panel gets its channel's colour dot.
  function setPaneTitle(title, space, fallback) {
    if (!title) return;
    var text = String(space ? space.label : fallback);
    // The cell count ("name · 1,000 cells") is lighter and smaller than the name.
    var counted = /^(.*?)(\s\u00b7\s[\d,]+ cells?)$/.exec(text);
    title.textContent = counted ? counted[1] : text;
    if (counted) {
      var count = document.createElement('span');
      count.className = 'cv-ptitle-count';
      count.textContent = counted[2];
      title.appendChild(count);
    }
    var channel = space && space._rgbChannel;
    if (channel && RGB_CHANNELS[channel]) {
      var dot = document.createElement('span');
      dot.className = 'cv-title-dot';
      dot.style.background = RGB_CHANNELS[channel];
      dot.setAttribute('aria-hidden', 'true');
      title.insertBefore(dot, title.firstChild);
    }
  }
  function rgbChannelMode(id, channel, index, data, aligned) {
    var gene = D.rgb.genes[index], maximum = D.rgb.maxima[channel];
    var field = quantisedField(gene, data.rgb[channel] || [],
      data.selection_key || [], {color_range: [0, maximum], paint_order: data.paint_order},
      null, aligned);
    field.v = D.rgb[channel]; field.scale = 255;
    field.min = 0; field.max = maximum; field.rgbChannel = channel;
    field.palette = Array.from({length: 256}, function (_, value) {
      var color = rgbGpuColor(channel === 'r' ? value : 0,
        channel === 'g' ? value : 0, channel === 'b' ? value : 0);
      return 'rgb(' + (color & 255) + ',' + ((color >> 8) & 255) + ',' + ((color >> 16) & 255) + ')';
    });
    var fieldName = 'single:' + id + ':rgb:' + channel;
    D.fields[fieldName] = field;
    return FIELD_PREFIX + fieldName;
  }
  function buildSpecialistPanels(id, payload) {
    var meta = payload.meta || {}, data = payload.data || {},
      extra = payload.extra || {};
    if (!Array.isArray(data.panels) || !data.panels.length) return null;
    var keys = Array.isArray(data.selection_key) ? data.selection_key : [];
    var positional = keysArePositional(keys);
    var cellBoundaries = singleCellBoundaries(extra);
    var spaces = [], modes = {}, mode;
    var channelModes = null;
    if (meta.color_type === 'rgb') {
      // The blend of up to three genes, as a single view draws it (the
      // Spatial grid's co-expression): grey where none is expressed. With
      // separate channels each section becomes one panel per channel.
      D.rgb = singleRgbData(data, positional);
      mode = RGB_MODE;
      if (meta.rgb_layout === 'separate' && D.rgb.genes.some(Boolean)) {
        channelModes = [];
        ['r', 'g', 'b'].forEach(function (channel, index) {
          if (!D.rgb.genes[index]) return;
          channelModes.push({ channel: channel, name: RGB_CHANNEL_NAMES[index],
            mode: rgbChannelMode(id, channel, index, data, positional) });
        });
      }
    } else if (meta.color_type === 'categorical') {
      var levels = Array.isArray(meta.traces) ? meta.traces.map(String) : [];
      var groups;
      if (data.group_code != null) {
        // Codes index the traces directly, in the frame's cell order.
        groups = emptyVector(-1);
        var codeAt = function (at, i) {
          var code = Number(data.group_code[i]);
          if (at != null) groups[at] = code >= 0 && code < levels.length ? code : -1;
        };
        if (positional) {
          for (var codeRow = 0; codeRow < keys.length; codeRow++) codeAt(codeRow, codeRow);
        } else {
          alignedRows(keys).forEach(codeAt);
        }
      } else {
        var rawGroups = alignFlatValues(keys, data.group || [], null);
        groups = rawGroups.map(function (value) {
          var at = levels.indexOf(String(value)); return at < 0 ? -1 : at;
        });
      }
      var groupName = '__single_group__' + id;
      var group = {
        values: groups,
        levels: levels,
        colors: Array.isArray(meta.group_colors) ? meta.group_colors : [],
        label: typeof meta.color_variable === 'string' ? meta.color_variable : null
      };
      (meta.shared_filters ? D.groups : D.cat_extra)[groupName] = group;
      mode = groupName;
    } else {
      var fieldName = 'single:' + id + ':value';
      D.fields[fieldName] = quantisedField(
        meta.color_variable || 'Value',
        (Array.isArray(data.color) || ArrayBuffer.isView(data.color))
          ? data.color : [],
        keys,
        data,
        null,
        positional
      );
      mode = FIELD_PREFIX + fieldName;
    }
    var frameRows = null;
    // A panel that draws every row of the frame in its order (the grid's
    // embedding) takes its positions as they are.
    var ownValues = function (panelKeys, values, fallback) {
      if (positional && panelKeys === keys && values && values.length === keys.length) {
        return ArrayBuffer.isView(values) ? values : Float64Array.from(values, function (value) {
          return value == null ? NaN : Number(value);
        });
      }
      return alignFlatValues(panelKeys, values, fallback);
    };
    var shared = sharedSliceGeometry(data, keys);
    var unitArrays = shared ? {
      nx: new Float32Array(shared.x.length), ny: new Float32Array(shared.x.length)
    } : null;
    data.panels.forEach(function (panel, panelIndex) {
      // A slice panel draws rows [start, start + count) of the frame's x, y
      // and keys instead of carrying its own copies.
      var slice = panel.start != null && panel.count != null;
      var sharedSlice = slice && shared ? shared.cells[panelIndex] : null;
      var start = slice ? Number(panel.start) : 0, count = slice ? Number(panel.count) : 0;
      var panelKeys = slice ? keys.slice(start, start + count)
        : Array.isArray(panel.selection_key) ? panel.selection_key : keys;
      var t = Math.max(0, Math.min(1, Number(panel.transition) || 0));
      var xs = panel.x || [];
      var ys = panel.y || [];
      if (Array.isArray(panel.from_x) && Array.isArray(panel.to_x)) {
        xs = panel.from_x.map(function (value, i) {
          return Number(value) + (Number(panel.to_x[i]) - Number(value)) * t;
        });
        ys = panel.from_y.map(function (value, i) {
          return Number(value) + (Number(panel.to_y[i]) - Number(value)) * t;
        });
      }
      // Typed, NaN where the slice has no cell (unitOf and every coordinate
      // reader treat NaN as unpositioned), in the precision the frame sent.
      var sliceValues = function (values) {
        var Vector = values instanceof Float32Array ? Float32Array : Float64Array;
        var out = new Vector(D.n).fill(NaN);
        frameRows = frameRows || alignedRows(keys);
        for (var j = 0; j < count; j++) {
          var at = frameRows[start + j], value = values && values[start + j];
          if (at != null && value != null) out[at] = value;
        }
        return out;
      };
      // The canonical rows the slice draws, in canonical order: unitOf and
      // buildGpuData then visit these cells only.
      var sliceCells = function () {
        var marked = new Uint8Array(D.n), found = 0, j, at;
        frameRows = frameRows || alignedRows(keys);
        for (j = 0; j < count; j++) {
          at = frameRows[start + j];
          if (at != null && !marked[at]) { marked[at] = 1; found++; }
        }
        var cells = new Int32Array(found);
        for (j = 0, at = 0; j < D.n; j++) if (marked[j]) cells[at++] = j;
        return cells;
      };
      var spaceId = 'single::' + id + '::' + (panel.id || panelIndex);
      // No per-cell hover text or mask means default hover for every cell.
      var space = {
        id: spaceId,
        _role: panel.id || null,
        label: panel.label || panel.id || id,
        x: sharedSlice ? shared.x
          : slice ? sliceValues(data.x) : ownValues(panelKeys, xs, null),
        y: sharedSlice ? shared.y
          : slice ? sliceValues(data.y) : ownValues(panelKeys, ys, null),
        _hover: slice || !panel.hover ? null : alignFlatValues(panelKeys, panel.hover, ''),
        _hoverEnabled: true,
        _hoverMask: null
      };
      if (slice) space._cells = sharedSlice || sliceCells();
      if (sharedSlice) space._unitArrays = unitArrays;
      // A section of the Spatial grid: the browser orders and hides these.
      if (panel.section != null) {
        space._gridSection = String(panel.section);
        if (gridStreamPending(data, panel.section)) space._gridPending = true;
      }
      if (cellBoundaries.length) {
        var panelCells = new Set(panelKeys.map(String));
        space.cellBoundaries = cellBoundaries.filter(function (boundary) {
          return panelCells.has(boundary.cell);
        });
      }
      if (Array.isArray(panel.from_x) && Array.isArray(panel.to_x)) {
        var fromX = alignFlatValues(panelKeys, panel.from_x, null);
        var fromY = alignFlatValues(panelKeys, panel.from_y, null);
        var toX = alignFlatValues(panelKeys, panel.to_x, null);
        var toY = alignFlatValues(panelKeys, panel.to_y, null);
        space._transition = {
          fromX: fromX, fromY: fromY, toX: toX, toY: toY,
          fromUnit: unitOf({ x: fromX, y: fromY }),
          toUnit: unitOf({ x: toX, y: toY })
        };
        space._unit = transitionUnit(
          space._transition.fromUnit, space._transition.toUnit, t
        );
      }
      if (panel.projection) space._projectionName = panel.id || 'projection';
      if (panel.spatial) {
        space.background_scope = panel.label || 'Trekker';
        space._sampleName = panel.label || 'Trekker';
        space._preserveAspect = !!panel.preserve_aspect;
      }
      space.builder_point_size = panel.builder_point_size;
      space._pointSizeHint = panel.point_size_hint;
      space.builder_point_opacity = panel.builder_point_opacity;
      space.xRange = panel.x_range;
      space.yRange = panel.y_range;
      var panelImage = panel.background_image || meta.background_image;
      space._backgroundIdentity = canonicalIdentity(panel.image_identity || meta.background_identity);
      var panelBounds = panel.image_bounds || meta.image_bounds;
      if (panelImage && panelBounds) {
        var opacity = Number(meta.background_opacity);
        space.images = [{
          id: panel.image_id || (panel.image_identity
            ? JSON.stringify(panel.image_identity)
            : meta.background_identity
            ? JSON.stringify(meta.background_identity) : 'trekker-background'),
          label: panel.image_label || meta.image_label || 'Tissue background',
          uri: panelImage,
          bounds: panelBounds,
          preset: panel.image_preset || {
            opacity: isFinite(opacity) ? opacity : 1,
            offsetX: Number(meta.background_offset_x) || 0,
            offsetY: Number(meta.background_offset_y) || 0,
            scaleX: Number(meta.background_scale_x) || 1,
            scaleY: Number(meta.background_scale_y) || 1,
            flipX: !!meta.background_flip_x,
            flipY: !!meta.background_flip_y,
            rotation: Number(meta.background_rotation) || 0
          }
        }];
        space._customImageId = space.images[0].id;
      }
      if (channelModes && panel.section != null) {
        // "Section01 Red", "Section01 Green", ...: copies over the same cells.
        channelModes.forEach(function (channel) {
          var copy = Object.assign({}, space, {
            id: spaceId + ':' + channel.channel,
            label: space.label + ' ' + channel.name,
            _rgbChannel: channel.channel
          });
          spaceById[copy.id] = copy;
          spaces.push(copy.id);
          modes[copy.id] = channel.mode;
        });
        return;
      }
      spaceById[spaceId] = space;
      spaces.push(spaceId);
      modes[spaceId] = mode;
      // The reference panel of a split: every cell, coloured by the split
      // column whose codes (in frame order) the frame carries.
      var ref = data.split_ref;
      if (panel.ref && ref && Array.isArray(ref.codes) && Array.isArray(ref.levels)) {
        frameRows = frameRows || alignedRows(keys);
        var refValues = new Int32Array(D.n).fill(-1);
        for (var r = 0; r < ref.codes.length; r++) {
          var refAt = frameRows[r];
          if (refAt != null && refAt >= 0 && refAt < D.n) refValues[refAt] = ref.codes[r];
        }
        D.cat_extra = D.cat_extra || {};
        D.cat_extra.__split_ref__ = { values: refValues, levels: ref.levels.map(String) };
        space._splitRef = true;
        modes[spaceId] = '__split_ref__';
      }
    });
    gridLive = null;
    if (data.grid_stream && !gridStreamComplete(data.grid_stream) && !channelModes) {
      gridLive = { data: data, D: D, mode: mode, spaces: {}, projection: null,
        rows: positional ? null : (frameRows || alignedRows(keys)) };
      spaces.forEach(function (spaceId) {
        var space = spaceById[spaceId];
        if (space._gridSection != null) {
          (gridLive.spaces[space._gridSection] =
            gridLive.spaces[space._gridSection] || []).push(spaceId);
        } else if (space._projectionName) {
          gridLive.projection = spaceId;
        }
      });
    }
    return { spaces: spaces, modes: modes };
  }
  function buildSingleSpaces(id, payload) {
    var meta = payload.meta || {}, data = payload.data || {}, extra = payload.extra || {};
    hydrateSparseSingleColor(data);
    hydrateColorPacketMap(
      data, 'packed_colors', 'packed_color_cache_keys', 'color');
    hydrateColorPacketMap(
      data, 'packed_rgb', 'packed_rgb_cache_keys', 'rgb');
    var specialistPanels = buildSpecialistPanels(id, payload);
    if (specialistPanels) return specialistPanels;
    var categorical = meta.color_type === 'categorical';
    var aligned = alignSingleCoordinates({ meta: meta, data: data, hover: payload.hover }, categorical);
    var baseId = 'single::' + id, spaces = [], modes = {};
    var edges = singleEdges(extra);
    var hulls = singleHulls(extra);
    // A new frame sets the factor; rebuilding the same frame keeps it.
    if (singlePointScaleFrame[id] !== data) {
      singlePointScaleFrame[id] = data;
      singlePointScale[id] = Number(data.point_scale) > 0 ? Number(data.point_scale) : 1;
    }
    var pointSizes = (Array.isArray(data.point_sizes) ||
      ArrayBuffer.isView(data.point_sizes))
      ? alignFlatValues(
        Array.isArray(data.selection_key) ? data.selection_key : [],
        data.point_sizes,
        null
      ) : null;
    var cellBoundaries = singleCellBoundaries(extra);
    var molecules = singleMolecules(extra);
    var hasZ = aligned.z !== null;
    var hasHover = aligned.hoverEnabled.some(Boolean);
    var makeSpace = function (spaceId, label) {
      var space = { id: spaceId, label: label || id, x: aligned.x, y: aligned.y };
      space._projectionName = spaceId;
      space._hover = aligned.hover;
      space._hoverColumns = aligned.hoverColumns;
      space._hoverEnabled = hasHover;
      space._hoverMask = aligned.hoverEnabled;
      if (hasZ) space.z = aligned.z;
      if (!hasZ) {
        space.xRange = data.x_range;
        space.yRange = data.y_range;
      }
      var borderWidth = Number(data.point_line && data.point_line.width);
      if (borderWidth > 0) {
        space.pointBorder = {
          color: cssColor(data.point_line.color, 'rgba(90,90,90,.35)'),
          width: Math.max(0.5, borderWidth * 0.7)
        };
      }
      if (Array.isArray(meta.axes)) space.axes = meta.axes.slice(0, 3);
      if ((Array.isArray(edges) && edges.length) ||
          (!Array.isArray(edges) && (
            (edges.x0 && edges.x0.length) || (edges.from && edges.from.length)
          ))) {
        space.trajectory = true; space.edges = edges;
      }
      if (pointSizes) { space.pointSizes = pointSizes; space._pointScaleId = id; }
      if (hulls.length) space.hulls = hulls;
      if (cellBoundaries.length) space.cellBoundaries = cellBoundaries;
      if (molecules.length) space.molecules = molecules;
      if (meta.is_spatial) {
        space.background_scope = id;
        space._sampleName = meta.image_label || 'Spatial';
        // The section's own size ("Auto"), when the server sent one.
        if (Number(data.point_size_hint) > 0) space._pointSizeHint = Number(data.point_size_hint);
        var bounds = meta.image_bounds || null;
        if (meta.background_image && bounds) {
          var imageId = meta.background_identity
            ? JSON.stringify(meta.background_identity) : 'single-background';
          var opacity = Number(meta.background_opacity);
          space.images = [{
            id: imageId, label: meta.image_label || 'Tissue background',
            uri: meta.background_image, bounds: bounds,
            preset: {
              opacity: isFinite(opacity) ? opacity : 1,
              offsetX: Number(meta.background_offset_x) || 0,
              offsetY: Number(meta.background_offset_y) || 0,
              scaleX: Number(meta.background_scale_x) || 1,
              scaleY: Number(meta.background_scale_y) || 1,
              flipX: !!meta.background_flip_x,
              flipY: !!meta.background_flip_y,
              rotation: Number(meta.background_rotation) || 0
            }
          }];
          space._customImageId = imageId;
        }
      }
      spaceById[spaceId] = space; spaces.push(spaceId); return space;
    };
    if (categorical) {
      var groupName = '__single_group__' + id;
      D.cat_extra[groupName] = {
        values: aligned.groups,
        levels: aligned.levels,
        colors: aligned.colors,
        label: typeof meta.color_variable === 'string' ? meta.color_variable : null
      };
      makeSpace(baseId, meta.space_label || id);
      modes[baseId] = groupName;
    } else if (meta.color_type === 'rgb') {
      D.rgb = singleRgbData(data);
      if (meta.rgb_layout === 'separate' && D.rgb.genes.some(Boolean)) {
        ['r', 'g', 'b'].forEach(function (channel, index) {
          var gene = D.rgb.genes[index];
          if (!gene) return;
          var spaceId = baseId + ':rgb:' + channel;
          makeSpace(spaceId, gene);
          spaceById[spaceId]._rgbChannel = channel;
          modes[spaceId] = rgbChannelMode(id, channel, index, data, false);
        });
      } else {
        makeSpace(baseId, meta.space_label || id);
        modes[baseId] = RGB_MODE;
      }
    } else if (meta.color_type === 'coexpression') {
      var directName = 'single:' + id + ':rgb';
      D.fields[directName] = directColorField(
        meta, Array.isArray(data.color) ? data.color : [],
        Array.isArray(data.selection_key) ? data.selection_key : []
      );
      makeSpace(baseId, meta.space_label || id);
      modes[baseId] = FIELD_PREFIX + directName;
    } else {
      var keys = Array.isArray(data.selection_key) ? data.selection_key : [];
      var multiple = data.color && !Array.isArray(data.color) &&
        !ArrayBuffer.isView(data.color) && typeof data.color === 'object';
      var entries = multiple ? Object.keys(data.color).map(function (name) {
        return [name, data.color[name]];
      }) : [[meta.color_variable || 'Value', data.color || []]];
      entries.forEach(function (entry, panel) {
        var fieldName = 'single:' + id + ':' + panel;
        var panelScale = data.panel_colorscales && data.panel_colorscales[entry[0]];
        D.fields[fieldName] = quantisedField(
          entry[0], entry[1] || [], keys, data, panelScale);
        var spaceId = entries.length === 1 ? baseId : baseId + ':' + panel;
        makeSpace(spaceId, entry[0]); modes[spaceId] = FIELD_PREFIX + fieldName;
      });
    }
    return applySplitSpaces(data, { spaces: spaces, modes: modes }, meta);
  }
  // The [min, max] of the finite values of `values`, or null.
  function finiteRange(values) {
    var lo = Infinity, hi = -Infinity;
    for (var i = 0; i < values.length; i++) {
      var v = values[i];
      if (v == null || v !== v) continue;
      if (v < lo) lo = v;
      if (v > hi) hi = v;
    }
    return lo < hi ? [lo, hi] : null;
  }
  function validRange(range) {
    return Array.isArray(range) && range.length === 2 &&
      isFinite(Number(range[0])) && isFinite(Number(range[1])) &&
      Number(range[0]) !== Number(range[1]);
  }
  // Split by draws every group up to the limit R sends (core/split_by.R: the
  // frame's split.max_panels, the bundle's split_limits). A "Groups" field
  // right of Split by shows All groups (the default) or just one of them, which
  // is also how a group past the limit is reached; a note says so for as long
  // as groups are left out. The limits are read here and nowhere else.
  // Each page keeps its own Split by state: the column it was last split by and
  // the one group it shows (none: all). A page's pick is never another page's,
  // also when both split by the same column.
  var splitPicked = {};         // page -> { column, group }
  var splitGroupsSpec = null;
  function splitScope() { return singleActive || '__linked__'; }
  function splitPick(column) {
    var state = splitPicked[splitScope()];
    return state && state.column === column ? state.group : null;
  }
  function setSplitPick(column, group) {
    splitPicked[splitScope()] = { column: column, group: group };
  }
  function resetSplitPick() { delete splitPicked[splitScope()]; }
  var SPLIT_ALL = '__all__';
  function splitLimits() {
    var sent = (D && D.split_limits) || {};
    return { panels: Number(sent.max_panels) || 100, levels: Number(sent.max_levels) || 500 };
  }
  // The slots (levels, N/A last) to draw: the group picked, else the first.
  function splitSlots(column, names, present, perSpace) {
    // A new Split by column starts again at All groups.
    var state = splitPicked[splitScope()];
    if (state && state.column !== column) resetSplitPick();
    var one = splitPick(column);
    if (one != null) {
      var hit = present.filter(function (slot) { return names[slot] === one; });
      if (hit.length) return hit;
    }
    return present.slice(0, Math.max(1, perSpace));
  }
  function splitLimitNote(shown, total) {
    return 'Showing the first ' + shown + ' of ' + total + ' groups. Choose one in Groups to see it.';
  }
  function splitAnchor() {
    if (!singleActive) return $('cv-split-ctl');
    var selects = document.querySelectorAll('select[id$="_split_by"]');
    for (var i = 0; i < selects.length; i++) {
      var host = selects[i].closest('.form-group') || selects[i].parentNode;
      if (host && host.getClientRects().length) return host;
    }
    return null;
  }
  // The "Groups" field, built beside Split by whenever a split is on.
  // `spec`: { column, total, names, present, sizes, shown, apply }.
  function syncSplitGroups(spec) {
    var anchor = spec && splitAnchor();
    var box = document.getElementById('cv-split-groups-box');
    var sig = anchor ? [spec.column, spec.total, anchor.id || ''].join('|') : '';
    if (box && (!anchor || box._sig !== sig || anchor.nextSibling !== box)) {
      var old = box.querySelector('select');
      if (old && old.selectize) old.selectize.destroy();
      box.remove(); box = null;
    }
    if (!anchor) return;
    var one = splitPick(spec.column);
    var current = one != null && spec.present.some(function (slot) {
      return spec.names[slot] === one;
    }) ? one : SPLIT_ALL;
    if (!box) {
      box = document.createElement('div');
      box.id = 'cv-split-groups-box'; box._sig = sig;
      box.className = 'form-group shiny-input-container cv-split-groups';
      box.innerHTML = '<label class="control-label" for="cv-split-groups">Groups</label>' +
        '<select id="cv-split-groups"></select><div class="cv-split-note"></div>';
      anchor.parentNode.insertBefore(box, anchor.nextSibling);
      window.jQuery(box.querySelector('select')).selectize({
        persist: false, valueField: 'value', labelField: 'text', searchField: ['text'],
        options: [{ value: SPLIT_ALL, text: 'All groups' }].concat(spec.present.map(function (slot) {
          return { value: spec.names[slot], text: spec.names[slot], n: spec.sizes[slot] };
        })),
        render: {
          option: function (item) {
            return '<div class="option">' + esc(item.text) + (item.n == null ? '' :
              ' <span class="cv-split-count">' + item.n.toLocaleString() + ' cells</span>') + '</div>';
          }
        },
        onChange: function (value) {
          var column = box._spec.column;
          setSplitPick(column, value === SPLIT_ALL || !value ? null : value);
          setTimeout(box._spec.apply, 0);
        }
      });
    }
    box._spec = spec;
    box.querySelector('.cv-split-note').textContent =
      current === SPLIT_ALL && spec.total > spec.shown.length
        ? splitLimitNote(spec.shown.length, spec.total) : '';
    var instance = box.querySelector('select').selectize;
    if (instance && instance.getValue() !== current) instance.setValue(current, true);
  }
  // "Split by": every space of the frame becomes one panel per level of the
  // split column (data.split). The panels share the frame's positions, colours
  // and hover text; each lists only its own cells in `_cells`, so a level costs
  // an index array and nothing is copied. All panels share one axis range, so
  // the groups can be compared. `built` is returned unchanged when the frame
  // cannot be split (3-D, no codes, codes of another length).
  function applySplitSpaces(data, built, meta) {
    splitGroupsSpec = null;
    var out = applySplitSpacesCore(data, built, meta);
    if (!splitGroupsSpec) resetSplitPick();
    syncSplitGroups(splitGroupsSpec);
    return out;
  }
  function applySplitSpacesCore(data, built, meta) {
    var split = data.split;
    if (!split || !D || !D.n || !built.spaces.length) return built;
    var codes = split.values || split.codes;
    var levels = Array.isArray(split.levels) ? split.levels.map(String) : [];
    // A categorical frame lists its keys per colour level; the codes follow
    // that order (viewerSplitPayload() in R), so they are read by position.
    var keys = Array.isArray(data.selection_key) ? data.selection_key : [];
    if (Array.isArray(keys[0])) keys = [].concat.apply([], keys);
    var total = keys.length || D.n;
    if (!codes || codes.length !== total || !levels.length) return built;
    var first = spaceById[built.spaces[0]];
    if (!first || first.z || !first.x || first.x.length !== D.n) return built;
    var rows = keys.length && !keysArePositional(keys) ? alignedRows(keys) : null;
    var empty = levels.length, sizes = new Int32Array(levels.length + 1);
    var slotOf = function (i) {
      var code = Number(codes[i]);
      return code >= 0 && code < empty ? code : empty;
    };
    var i, at;
    for (i = 0; i < total; i++) {
      at = rows ? rows[i] : i;
      if (at != null && at >= 0 && at < D.n) sizes[slotOf(i)]++;
    }
    var cells = [], filled = new Int32Array(levels.length + 1);
    for (i = 0; i <= empty; i++) cells.push(new Int32Array(sizes[i]));
    for (i = 0; i < total; i++) {
      at = rows ? rows[i] : i;
      if (at == null || at < 0 || at >= D.n) continue;
      var slot = slotOf(i);
      cells[slot][filled[slot]++] = at;
    }
    // The browser draws cells in canonical order (unitOf(), buildGpuData()).
    if (rows) cells.forEach(function (list) { list.sort(); });
    var shown = [];
    for (i = 0; i <= empty; i++) if (sizes[i] > 0) shown.push(i);
    // The split keeps the global view: a reference panel of every cell
    // coloured by the Split by column comes first (unless the page already
    // colours by that column), then each space's own whole projection, then
    // the groups. They count against a browser's panel cap, not against the
    // page's group limit.
    var wantRef = !(meta && meta.color_type === 'categorical' &&
      String(meta.color_variable) === String(split.column));
    var maxPanels = Number(split.max_panels) || splitLimits().panels, cap = panelCap();
    var limit = Math.min(maxPanels, cap || Infinity);
    var perSpace = Math.floor((limit - (cap && cap <= maxPanels && wantRef ? 1 : 0)) /
      built.spaces.length);
    if (cap && cap <= maxPanels) perSpace -= 1;
    var allNames = levels.concat(['N/A']), presentSlots = shown;
    shown = splitSlots(String(split.column), allNames, presentSlots, perSpace);
    var pageId = singleActive;
    splitGroupsSpec = {
      column: String(split.column), total: presentSlots.length,
      names: allNames, present: presentSlots, sizes: sizes, shown: shown,
      apply: function () {
        if (singleActive === pageId && visibleSingleId() === pageId) {
          activateSingle(pageId, false, true);
        }
      }
    };
    if (!shown.length) return built;
    var ranges = {};
    var xRange = validRange(first.xRange) ? first.xRange : finiteRange(first.x);
    var yRange = validRange(first.yRange) ? first.yRange : finiteRange(first.y);
    ranges.x = xRange; ranges.y = yRange;
    var unitArrays = {
      nx: new Float32Array(D.n), ny: new Float32Array(D.n)
    };
    var out = { spaces: [], modes: {} };
    if (wantRef) {
      var refGroup = '__split_ref__';
      var refCodes = new Int32Array(D.n).fill(-1);
      for (i = 0; i < total; i++) {
        at = rows ? rows[i] : i;
        var refCode = Number(codes[i]);
        if (at != null && at >= 0 && at < D.n && refCode >= 0 && refCode < empty) {
          refCodes[at] = refCode;
        }
      }
      var named = D.groups && D.groups[split.column];
      D.cat_extra = D.cat_extra || {};
      // The column's own colours, by level name when the page loaded it.
      var refColors = named && named.colors && named.levels
        ? levels.map(function (name) {
          return named.colors[named.levels.map(String).indexOf(name)];
        }) : null;
      D.cat_extra[refGroup] = {
        values: refCodes, levels: levels,
        colors: refColors && refColors.every(Boolean) ? refColors : undefined
      };
      var refId = built.spaces[0] + '::split:ref';
      var refBase = spaceById[built.spaces[0]];
      spaceById[refId] = Object.assign({}, refBase, {
        id: refId,
        label: String(split.column) + ' \u00b7 ' + D.n.toLocaleString() + ' cells',
        _projectionName: refId,
        _cells: null,
        _unitArrays: unitArrays,
        _splitRef: true,
        _splitLevel: -2,
        xRange: ranges.x || refBase.xRange,
        yRange: ranges.y || refBase.yRange
      });
      out.spaces.push(refId);
      out.modes[refId] = refGroup;
    }
    built.spaces.forEach(function (baseId) {
      var base = spaceById[baseId];
      delete spaceById[baseId];
      var wholeId = baseId + '::split:all';
      var wholeTitle = 'All cells \u00b7 ' + D.n.toLocaleString() + ' cells';
      spaceById[wholeId] = Object.assign({}, base, {
        id: wholeId,
        label: built.spaces.length > 1 ? base.label + ' \u00b7 ' + wholeTitle : wholeTitle,
        _projectionName: wholeId,
        _cells: null,
        _unitArrays: unitArrays,
        _splitLevel: -1,
        xRange: ranges.x || base.xRange,
        yRange: ranges.y || base.yRange
      });
      out.spaces.push(wholeId);
      out.modes[wholeId] = built.modes[baseId];
      shown.forEach(function (slot) {
        var spaceId = baseId + '::split:' + slot;
        var name = slot === empty ? 'N/A' : levels[slot];
        var title = name + ' \u00b7 ' + sizes[slot].toLocaleString() + ' cells';
        var copy = Object.assign({}, base, {
          id: spaceId,
          label: built.spaces.length > 1 ? base.label + ' \u00b7 ' + title : title,
          _projectionName: spaceId,
          _cells: cells[slot],
          _unitArrays: unitArrays,
          _splitLevel: slot,
          xRange: ranges.x || base.xRange,
          yRange: ranges.y || base.yRange
        });
        spaceById[spaceId] = copy;
        out.spaces.push(spaceId);
        out.modes[spaceId] = built.modes[baseId];
      });
    });
    return out;
  }
  function stashSingleState() {
    var view = singleActive && singleView(singleActive);
    if (!view) return;
    view.selection = selectedCellIds();
    var group = catOf(singleSpaceModes[singleLeadId()]);
    view.hiddenGroups = group ? Array.from(hidden).map(function (index) {
      return group.levels[index];
    }).filter(function (name) { return name != null; }) : [];
    view.mode = selectMode;
    view.lenses = panels.filter(function (p) { return p.spaceId; }).map(function (p) {
      return { spaceId: p.spaceId, focusFrom: p.focusFrom,
        view: p.view && Object.assign({}, p.view), rot: p.rot && Object.assign({}, p.rot),
        lassoData: p.lassoData && p.lassoData.map(function (q) { return q.slice(); }) };
    });
  }
  function singleGpuReady(panel) {
    var renderer = panel && panel.gpu;
    if (!renderer || !renderer.ready) return Promise.resolve();
    return Promise.resolve(renderer.ready).catch(function () {}).then(function () {
      if (panel.gpu && panel.gpu !== renderer) return singleGpuReady(panel);
    });
  }
  // What cerebro:cell-view-ready reports for the frame just drawn.
  function cellViewReadyDetail(id, payload) {
    var panel = panels.filter(function (p) { return p.spaceId; })[0];
    return {
      id: id,
      painted: true,
      renderKey: payload.data && payload.data.render_key,
      renderToken: payload.render_token,
      pointCount: panel && panel.canvas && Number(panel.canvas.dataset.pointCount),
      dataset_context: payload.dataset_context
    };
  }
  // Canvas drawing is synchronous, but the browser composites it a frame or
  // two later: report then, unless `current()` says the view moved on.
  function dispatchCellViewReady(detail, current, before) {
    requestAnimationFrame(function () {
      requestAnimationFrame(function () {
        if (!current()) return;
        if (before) before();
        window.dispatchEvent(new CustomEvent('cerebro:cell-view-ready', { detail: detail }));
      });
    });
  }
  function reportSinglePainted(id, payload, paintedData) {
    var paintedMeta = payload.meta;
    var detail = cellViewReadyDetail(id, payload);
    var activePanels = panels.filter(function (panel) { return panel.spaceId; });
    Promise.all(activePanels.map(singleGpuReady)).then(function () {
      if (singleActive !== id || D !== paintedData || payload.meta !== paintedMeta ||
          visibleSingleId() !== id) {
        return false;
      }
      drawAll();
      return Promise.all(activePanels.map(function (panel) {
        return panel.gpu && typeof panel.gpu.idle === 'function'
          ? panel.gpu.idle().catch(function () {})
          : Promise.resolve();
      }));
    }).then(function (settled) {
      if (settled === false) return;
      dispatchCellViewReady(detail, function () {
        return singleActive === id && D === paintedData &&
          payload.meta === paintedMeta && visibleSingleId() === id;
      }, function () { reportSelection('primary'); });
    });
  }
  function sameSingleLayout(previous, meta, data) {
    if (!previous || !previous.data || !previous.meta || data.reset_axes) return false;
    if (previous.meta.space_label !== meta.space_label || !!previous.data.z !== !!data.z) return false;
    if (previous.meta.rgb_layout !== meta.rgb_layout) return false;
    if (meta.rgb_layout === 'separate' &&
        JSON.stringify(previous.data.rgb_genes) !== JSON.stringify(data.rgb_genes)) return false;
    // Flat continuous payloads also describe multiple panels through a named
    // colour map. Reusing a single mean-expression panel for that map leaves
    // its space ID pointing at geometry that no longer exists.
    function colourPanels(value) {
      // Incoming packets have not been hydrated by buildSingleSpaces yet.
      // Their gene names already identify the layout, without decoding values.
      var color = value.packed_colors || value.color;
      return color && typeof color === 'object' && !Array.isArray(color) &&
        !ArrayBuffer.isView(color) ? Object.keys(color) : [];
    }
    if (JSON.stringify(colourPanels(previous.data)) !==
        JSON.stringify(colourPanels(data))) return false;
    function splitLayout(value) {
      var split = value.split;
      return split ? [split.column, split.levels, !!(split.values || split.codes)] : null;
    }
    if (JSON.stringify(splitLayout(previous.data)) !==
        JSON.stringify(splitLayout(data))) return false;
    function layout(value) {
      return (value.panels || []).map(function (panel) {
        return [panel.id, panel.label, !!panel.spatial, !!panel.projection, !!panel.z];
      });
    }
    return JSON.stringify(layout(previous.data)) === JSON.stringify(layout(data));
  }

  function sameSingleImages(left, right) {
    left = left || []; right = right || [];
    return left.length === right.length && left.every(function (image, index) {
      var other = right[index];
      return image.id === other.id && image.uri === other.uri && image.asset_key === other.asset_key &&
        JSON.stringify(image.bounds) === JSON.stringify(other.bounds) &&
        JSON.stringify(image.preset) === JSON.stringify(other.preset);
    });
  }

  function activateSingle(id, resetAxes, preserveTargetState, eventKind, reuseSurface, refreshFilters) {
    var payload = singleView(id);
    if (!payload || rebuildingBase ||
        !sameDatasetContext(payload.dataset_context, currentDatasetContext())) return false;
    if (!singleActive && linkedBundle && D && !linkedState) {
      linkedState = exportRuntimeWorkspace();
    }
    if (CBViewState.shouldStashSingleState(
      singleActive,
      id,
      preserveTargetState
    )) {
      stashSingleState();
    }
    if (resetAxes) payload.lenses = [];
    var previousSpaces = reuseSurface ? spaceById : null;
    var previousFocus = reuseSurface ? focusPanel : null;
    if (!reuseSurface) restoreLinkedSurface();
    singleActive = id; singleSpaceIds = []; singleSpaceModes = {}; singleGridSpaces = []; singleGridExtras = [];
    if (!reuseSurface && !mountSingleSurface(id)) { singleActive = null; return false; }
    var base = singlePayloadBundle(id, payload);
    D = Object.assign({}, base, {
      fields: Object.assign({}, base.fields),
      cat_extra: Object.assign({}, base.cat_extra)
    });
    spaceById = {}; spatialTemplate = null; _clipD = null;
    var built = buildSingleSpaces(id, payload);
    // A per-group panel holds one group's cells; caching it as the shared
    // projection would hand those coordinates to the next ungrouped render.
    if (built.spaces.length && payload.meta && payload.meta.space_label &&
        !Array.isArray(payload.data && payload.data.panels) &&
        !(payload.data && payload.data.split)) {
      cacheSharedProjection(
        String(payload.meta.space_label),
        spaceById[built.spaces[0]],
        D.n
      );
    }
    payload.data.reset_axes = false;
    singleSpaceIds = built.spaces; singleSpaceModes = built.modes;
    singleGridSpaces = id === 'spatial_projection'
      ? built.spaces.filter(function (spaceId) {
        return spaceById[spaceId] && spaceById[spaceId]._gridSection != null;
      }) : [];
    singleGridExtras = singleGridSpaces.length
      ? built.spaces.filter(function (spaceId) {
        return singleGridSpaces.indexOf(spaceId) < 0;
      }) : [];
    if (singleGridSpaces.length) singleSpaceIds = gridShownSpaces();
    sanitiseColors(D);
    singleSpaceIds.forEach(function (spaceId) {
      var space = spaceById[spaceId], old = previousSpaces && previousSpaces[spaceId];
      if (!isSpatialSpace(space)) return;
      // Cell sampling/recolouring does not invalidate a decoded background.
      if (old && sameSingleImages(old.images, space.images)) {
        ['_imgEl', '_imgReady', '_imgState', '_imgToken'].forEach(function (key) {
          space[key] = old[key];
        });
        // A pending decode callback belongs to the old space; reload only then.
        if (space._imgReady || !currentImage(space)) return;
      }
      loadSpaceImage(space);
    });
    colorBy = singleSpaceModes[singleLeadId()] || colorBy;
    hidden = new Set(); groupFilter = {}; deferredColorRequest = null;
    applySingleClientFilters(id);
    sel = null; selectionSource = null;
    selectionSourceSpace = null;
    pick = null; hoverCell = null; focusPanel = previousFocus;
    var appearance = payload.meta.appearance || payload.appearanceOverrides
      ? Object.assign({}, payload.meta.appearance || {}, payload.appearanceOverrides || {}) : null;
    if (appearance) {
      labelsOn = appearance.group_labels === true;
      bordersOn = !!appearance.draw_border;
      pictureOutlineOn = appearance.picture_outline !== false;
      keepPlotsSquare = !!appearance.keep_square;
    } else {
      var labelsControl = $('cv-labels');
      var bordersControl = $('cv-borders');
      var squareControl = $('cv-square-plots');
      var outlineControl = $('cv-picture-outline');
      if (outlineControl) pictureOutlineOn = !!outlineControl.checked;
      if (labelsControl) labelsOn = !!labelsControl.checked;
      if (bordersControl) bordersOn = !!bordersControl.checked;
      if (squareControl) keepPlotsSquare = !!squareControl.checked;
    }
    var shared = payload.data && payload.data.client_percentage
      ? sharedScatterValues() : null;
    var incomingPercentage = Number(shared
      ? shared.percentage_cells_to_show
      : payload.data && payload.data.percentage_cells_to_show);
    pctShow = isFinite(incomingPercentage)
      ? Math.max(10, Math.min(100, incomingPercentage)) : 100;
    pctMask = null; rebuildPctMask();
    dissolvePct = 0; dissolveThresh = null; evidenceOn = false; nicheSet = null;
    unpinTip(); closeCard(); cardMeta = null;
    var group = catOf(singleSpaceModes[singleLeadId()]);
    if (group && Array.isArray(payload.hiddenGroups)) {
      payload.hiddenGroups.forEach(function (name) {
        var index = group.levels.indexOf(String(name)); if (index >= 0) hidden.add(index);
      });
    }
    var incomingPointSize = Number(payload.data && payload.data.point_size);
    if (isFinite(incomingPointSize) && incomingPointSize >= 1) {
      ps = Math.min(20, incomingPointSize);
    }
    var incomingOpacity = Number(payload.data && payload.data.point_opacity);
    if (isFinite(incomingOpacity)) pointOpacity = Math.max(0, Math.min(1, incomingOpacity));
    var panelPointSize = Array.isArray(payload.data && payload.data.panels) &&
      payload.data.panels.some(function (panel) {
        return panel && panel.builder_point_size != null;
      });
    var panelPointOpacity = Array.isArray(payload.data && payload.data.panels) &&
      payload.data.panels.some(function (panel) {
        return panel && panel.builder_point_opacity != null;
      });
    psSeeded = true;
    pointSizeEdited = !panelPointSize;
    pointOpacityEdited = !panelPointOpacity;
    if (payload.pointAppearance) {
      if (Number.isFinite(payload.pointAppearance.point_size)) {
        ps = payload.pointAppearance.point_size; pointSizeEdited = true;
      }
      if (Number.isFinite(payload.pointAppearance.point_opacity)) {
        pointOpacity = payload.pointAppearance.point_opacity; pointOpacityEdited = true;
      }
    }
    syncSharedScatter();
    if (reuseSurface) {
      panels.forEach(function (panel) {
        if (!panel.spaceId) return;
        panel.colorBy = singleSpaceModes[panel.spaceId] || null;
        panel.miniBg = null; panel.miniUnit = null;
        updateCanvasDescription(panel);
        project(panel);
      });
    } else {
      ensurePanelSlots(singleSpaceIds.length); buildPanels(); layoutPanels();
    }
    updateSingleInteractionMode();
    if (!reuseSurface || refreshFilters) {
      renderGroupFilters();
      updateSpaceScopedControls();
    }
    // The Spatial page's own background editor follows the sections on screen.
    if (id === 'spatial_projection') {
      renderImagePicker();
      updateSpaceScopedControls();
    }
    setTrekkerSettingsVisible(!!D.trekker);
    var trekkerInsights = $('cv-tk-insights');
    if (trekkerInsights) trekkerInsights.style.display = D.trekker ? '' : 'none';
    if (D.trekker) fillTrekkerInsights();
    selectMode = payload.mode || 'lasso'; syncModeButtons(); syncCursors();
    var saved = payload.lenses || [];
    panels.forEach(function (p, index) {
      if (!p.spaceId) return;
      var lens = window.CBViewState.lensForSpace(saved, p.spaceId, index);
      if (!lens) return;
      p.view = lens.view || null; p.rot = lens.rot || null;
      p.lassoData = lens.lassoData || null; p.focusFrom = lens.focusFrom || null;
      project(p);
    });
    // A restored selection may name cells this view does not draw (a trajectory
    // holds only some of the data set's cells): the report says how many it kept.
    var restoreReport = null;
    if (Array.isArray(payload.selection) && payload.selection.length) {
      var cells = singleIndex(), restored = new Set();
      payload.selection.forEach(function (cell) {
        var at = cells.get(String(cell)); if (at != null) restored.add(at);
      });
      sel = restored.size ? restored : null;
      restoreReport = { requested: payload.selection.length, restored: restored.size };
    }
    // A reused surface keeps its panels, but the restored lenses may carry a
    // Focus state of their own: the toggle follows it either way.
    if (!reuseSurface) (sel ? syncFocusButtons : leaveFocus)();
    else syncFocusButtons();
    renderLegend();
    var drawn = resizeAll();
    renderSelbar();
    if (!drawn) drawAll();
    reportSingleHiddenGroups(); reportSelection(eventKind || 'interaction', restoreReport);
    var heldView = singleView(id), heldAux = heldView && heldView._heldAux;
    if (heldAux) {
      heldView._heldAux = null;
      if (sameDatasetContext(heldAux.dataset_context, heldView.dataset_context) &&
          Number(heldView.aux_render_token) === Number(heldAux.render_token)) {
        applyActiveSingleAux(heldView, heldAux);
      }
    }
    // Gene's selection core is requested by click or brush, and, once the page
    // is idle, in the background: sending all cell IDs at once would compete
    // with the user's first gene operation on the R thread.
    if (id !== 'expression_projection' && id !== 'trajectory_projection') requestSingleAux();
    else {
      var idleView = singleView(id);
      whenIdle(function () {
        if (singleActive === id && singleView(id) === idleView &&
            sameDatasetContext(idleView.dataset_context, currentDatasetContext())) requestSingleAux();
      });
    }
    // The page loader stays until the first painted frame is visible;
    // otherwise users see a blank gap between it and the specialist view.
    var paintedSingleData = D;
    dispatchCellViewReady(cellViewReadyDetail(id, payload), function () {
      return singleActive === id && D === paintedSingleData && visibleSingleId() === id;
    });
    return true;
  }
  // Hands the shared surface back to Linked views, keeping the specialist state.
  function leaveSingle() {
    stashSingleState(); restoreLinkedSurface();
    singleActive = null; singleSpaceIds = []; singleSpaceModes = {}; singleGridSpaces = []; singleGridExtras = [];
  }

  function activateLinked() {
    if (!linkedBundle) return;
    var state = linkedState;
    leaveSingle();
    // Rebuilding the panels and restoring the workspace each redraw every
    // panel (layout, projections, sections, colour, selection): eight full
    // redraws of a million points. Paint once, with the final state.
    var deferred = drawAllDeferred;
    drawAllDeferred = true;
    rebuildingBase = true;
    try {
      onData(linkedBundle);
      rebuildingBase = false;
      if (state) restoreWorkspace(state);
      var focusFrom = state && state._focusFrom || {};
      panels.forEach(function (p) { p.focusFrom = focusFrom[p.spaceId] || null; });
      (sel ? syncFocusButtons : leaveFocus)();
      syncSharedScatter();
      syncPointControls();
    } finally {
      rebuildingBase = false;
      drawAllDeferred = deferred;
    }
    drawAll();
    linkedState = null;
    var pending = deferredLinkedSupplements;
    deferredLinkedSupplements = [];
    pending.forEach(function (item) {
      if (item.buffer) onBinarySupplement(item.buffer);
      else applyHydratedSupplement(item.extra, item.metric);
    });
  }

  function registerSingle(id, context) {
    context = context || currentDatasetContext();
    var cacheKey = singleCacheKey(id, context);
    if (!cacheKey || !sameDatasetContext(context, currentDatasetContext())) return null;
    if (!singleViews[cacheKey]) {
      singleViews[cacheKey] = { id: id, dataset_context: context };
    }
    return singleViews[cacheKey];
  }

  // The HLA network's legend is a row above its canvas, sent with the outputs
  // of the server flush that also sends the frame. The binary frame arrives
  // first: drawn at once, it is drawn again when the new legend resizes the
  // canvas. While that flush is still busy, draw it once its outputs are in:
  // Shiny sends them right after "idle", so wait two frames past it.
  var OUTPUT_SIZED_VIEWS = ['hla_motif_network'];
  function renderSingleAfterOutputs(message) {
    if (OUTPUT_SIZED_VIEWS.indexOf(message.id) >= 0 && window.jQuery &&
        document.documentElement.classList.contains('shiny-busy')) {
      window.jQuery(document).one('shiny:idle', function () {
        requestAnimationFrame(function () {
          requestAnimationFrame(function () {
            if (datasetMessageFresh(message)) renderSingle(message);
          });
        });
      });
      return;
    }
    renderSingle(message);
  }
  function renderSingle(message) {
    if (!message || !message.id || !datasetMessageFresh(message)) return false;
    var api = datasetContextApi();
    var context = api.fromMessage(message);
    var id = message.id;
    var cacheKey = singleCacheKey(id, context);
    var renderToken = Number(message.render_token);
    if (!Number.isSafeInteger(renderToken) || renderToken < 1) {
      return false;
    }
    var previous = registerSingle(id, context); if (!previous) return false;
    if (previous.render_token != null && renderToken <= previous.render_token) {
      return false;
    }
    var unrequested = !singleRequests.has(singleRequestKey(id, context));
    singleRequests.delete(singleRequestKey(id, context));
    var meta = message.meta || {};
    var data = message.data || {};
    var hover = message.hover || {};
    var extra = message.extra || {};
    meta = meta || {}; data = data || {};
    gridStreamExpand(data);
    var host = singleHost(id), keys = data.selection_key || [];
    var pointCount = data.n != null ? Number(data.n) : (Array.isArray(keys[0])
      ? keys.reduce(function (total, values) { return total + values.length; }, 0)
      : keys.length);
    var backgroundIdentity = canonicalIdentity(message.background_identity != null
      ? message.background_identity : meta.background_identity);
    if (host) {
      host.dataset.datasetEpoch = String(context.epoch);
      host.dataset.datasetKey = String(context.dataset_key);
      host.dataset.renderGeneration = String(context.generation);
      host.dataset.renderState = 'received';
      host.dataset.pointCount = String(isFinite(pointCount) ? pointCount : 0);
      if (backgroundIdentity) host.dataset.backgroundIdentity = backgroundIdentity;
      else delete host.dataset.backgroundIdentity;
    }
    var changedGroup = previous.meta && previous.meta.color_variable !== meta.color_variable;
    var reuseSurface = singleActive === id && visibleSingleId() === id &&
      ['overview_projection', 'expression_projection', 'spatial_projection'].indexOf(id) >= 0 &&
      previous.meta.color_type === meta.color_type &&
      sameSingleLayout(previous, meta, data);
    if (!sameSingleLayout(previous, meta, data)) previous.pointAppearance = null;
    singleViews[cacheKey] = Object.assign(previous, {
      id: id, meta: meta || {}, data: data || {}, hover: hover || {},
      extra: extra || {}, dataset_context: context,
      render_token: renderToken, aux_render_token: renderToken,
      datasetIdentity: message.dataset_identity || {},
      background_identity: backgroundIdentity
    });
    singleViews[cacheKey].unrequested = unrequested;
    drainGridRows(id, singleViews[cacheKey]);
    gridStreamFetchFiles(id, singleViews[cacheKey], message);
    if (changedGroup) singleViews[cacheKey].hiddenGroups = [];
    if (data.reset_axes) singleViews[cacheKey].lenses = [];
    var pending = singleViews[cacheKey].pendingSavedState;
    if (pending) {
      singleViews[cacheKey].pendingSavedState = null;
      applySingleState(id, pending);
    } else if (visibleSingleId() === id) {
      activateSingle(id, !!data.reset_axes, false, 'primary', reuseSurface, changedGroup);
    }
    return true;
  }
  // The data fields a cell_view_recolor_binary message may replace.
  // A Spatial grid coloured by a group carries its colours as group codes.
  var SINGLE_COLOR_FIELDS = [
    'color', 'rgb', 'rgb_genes', 'colorscale', 'panel_colorscales',
    'color_range', 'reversescale', 'paint_order', 'render_key', 'sparse_color',
    'color_cache_key', 'packed_rgb', 'packed_rgb_cache_keys', 'zero_color',
    'group_code', 'canonical_group'
  ];
  function updateSingleExpression(id, previousMeta, previousData, message) {
    var view = singleView(id), data = view.data, meta = view.meta;
    var pendingIds = D && Array.isArray(D.cells) && D.cells.length === 0 &&
      data.selection_key == null && previousData.selection_key == null &&
      Number.isSafeInteger(data.wire_token) &&
      data.wire_token === previousData.wire_token && Number(data.n) === D.n;
    // The R recolor protocol guarantees unchanged geometry. Keep the shortcut
    // narrow: an active, flat Gene canvas with one panel. An unchanged
    // progressive frame also has canonical positions before its IDs arrive.
    // Other views, layouts and geometry changes retain the full activation path.
    if (id !== 'expression_projection' || singleActive !== id || !D ||
        rebuildingBase || singleSpaceIds.length !== 1 ||
        singleSpaceIds[0] !== 'single::' + id || data.z || data.panels ||
        (!pendingIds && (!Array.isArray(D.cells) || D.cells.length !== D.n ||
          !Array.isArray(data.selection_key) || data.selection_key.length !== D.n)) ||
        data.x !== previousData.x || data.y !== previousData.y ||
        data.selection_key !== previousData.selection_key ||
        !['continuous', 'rgb'].includes(previousMeta.color_type) ||
        !['continuous', 'rgb'].includes(meta.color_type)) return false;
    if (Object.keys(message.data || {}).some(function (key) {
      return SINGLE_COLOR_FIELDS.indexOf(key) < 0;
    }) || Object.keys(message.meta || {}).some(function (key) {
      return ['color_type', 'color_variable', 'render_token'].indexOf(key) < 0 &&
        JSON.stringify(meta[key]) !== JSON.stringify(previousMeta[key]);
    })) return false;
    var spaceId = singleSpaceIds[0], space = spaceById[spaceId];
    var activePanels = panels.filter(function (p) { return p.spaceId; });
    if (!space || space.z || activePanels.length !== 1 ||
        activePanels[0].spaceId !== spaceId) return false;
    var rgb = meta.color_type === 'rgb';
    if (rgb) {
      if (!data.rgb || ['r', 'g', 'b'].some(function (channel) {
        return !data.rgb[channel] || data.rgb[channel].length !== D.n;
      })) return false;
    } else if (!(Array.isArray(data.color) || ArrayBuffer.isView(data.color)) ||
        data.color.length !== D.n) return false;
    // Writing values by position equals the Map-based alignment of the render
    // only when every key is unique; the index is cached from that render.
    // Every canonical cell in order (rows 'all') is unique by construction:
    // building the barcode Map of a million cells only to count it costs more
    // than the recolour itself.
    if (!pendingIds && D.rows !== 'all' && singleIndex().size !== D.n) return false;
    var fieldName = 'single:' + id + ':0', mode;
    if (rgb) {
      // Flat single-view cells and coordinates were built in selection_key
      // order. An unchanged geometry payload needs no per-cell Map lookup.
      D.rgb = singleRgbData(data, true);
      delete D.fields[fieldName];
      mode = RGB_MODE;
    } else {
      var label = meta.color_variable || 'Value';
      D.fields[fieldName] = quantisedField(label, data.color,
        data.selection_key, data, data.panel_colorscales && data.panel_colorscales[label], true);
      delete D.rgb;
      mode = FIELD_PREFIX + fieldName;
    }
    space.label = rgb ? (meta.space_label || id) : (meta.color_variable || 'Value');
    colorBy = mode; singleSpaceModes[spaceId] = mode;
    // These caches used to be invalidated incidentally by replacing D.
    // A new expression can change paint order even when its field name is equal.
    _ordD = null; _clipD = null;
    _fldCacheD = null; _fldCacheVal = null;
    activePanels.forEach(function (p) {
      p.colorBy = mode; p.miniBg = null;
      var title = $('cv-title-' + p.key.toLowerCase());
      setPaneTitle(title, space, p.spaceId);

    });
    pick = null; unpinTip(); closeCard(); cardMeta = null;
    renderLegend(); renderSelbar();
    // A mode/label change can alter header and colourbar height. Refit the
    // existing panels without rebuilding their geometry or restoring state.
    _layoutKey = null; if (!resizeAll()) drawAll();
    // A second RGB packet can land while the pointer is stationary. Re-pick
    // against the retained geometry and refresh values after the colour change.
    activePanels.forEach(refreshPanelHover);
    reportSinglePainted(id, view, D);

    return true;
  }

  function recolorSingle(message) {
    if (!message || !message.id || !datasetMessageFresh(message)) return false;
    var view = singleView(message.id, message.dataset_context);
    if (!view || !view.data || view.data.x == null || view.data.y == null) {
      return false;
    }
    if (!sameDatasetContext(view.dataset_context, message.dataset_context) ||
        Number(message.render_token) <= Number(view.render_token)) return false;
    view.render_token = Number(message.render_token);
    var previousMeta = view.meta || {}, previousData = view.data;
    var data = Object.assign({}, view.data);
    SINGLE_COLOR_FIELDS.forEach(function (name) { delete data[name]; });
    view.meta = Object.assign({}, view.meta || {}, message.meta || {});
    view.data = Object.assign(data, message.data || {});
    hydrateSparseSingleColor(view.data);
    hydrateColorPacketMap(view.data, 'packed_rgb', 'packed_rgb_cache_keys', 'rgb');
    view.hiddenGroups = [];
    if (visibleSingleId() === message.id &&
        !updateSingleExpression(message.id, previousMeta, previousData, message) &&
        !updateGridColors(message.id, previousMeta, message)) {
      activateSingle(message.id, false, false, 'primary');
    }
    return true;
  }

  // A Spatial grid coloured anew by the same kind of colouring keeps its
  // panels, their unit positions and the cells' GPU positions: only the
  // frame's colouring is replaced, and the panels draw again through
  // updateGpuColors(). Rebuilding the whole view took 0.6 s for the 59
  // sections of the Allen atlas. A switch between groups and values, or a
  // frame whose keys are not its cells in order, is activated anew.
  function updateGridColors(id, previousMeta, message) {
    var view = singleView(id), data = view && view.data, meta = view && view.meta;
    if (id !== 'spatial_projection' || singleActive !== id || !D || rebuildingBase ||
        !sectionGridActive() || !data || !Array.isArray(data.panels) || !meta ||
        meta.color_type !== previousMeta.color_type ||
        (meta.color_type !== 'categorical' && meta.color_type !== 'continuous') ||
        Object.keys(message.data || {}).some(function (key) {
          return SINGLE_COLOR_FIELDS.indexOf(key) < 0;
        })) return false;
    var keys = Array.isArray(data.selection_key) ? data.selection_key : [];
    if (!keysArePositional(keys)) return false;
    var mode = singleSpaceModes[singleGridSpaces[0]];
    if (meta.color_type === 'categorical') {
      var groupName = '__single_group__' + id;
      if (mode !== groupName || data.group_code == null) return false;
      var levels = Array.isArray(meta.traces) ? meta.traces.map(String) : [];
      var codes = data.group_code, values = emptyVector(-1);
      for (var row = 0; row < keys.length; row++) {
        var code = Number(codes[row]);
        values[row] = code >= 0 && code < levels.length ? code : -1;
      }
      (meta.shared_filters ? D.groups : D.cat_extra)[groupName] = {
        values: values,
        levels: levels,
        colors: Array.isArray(meta.group_colors) ? meta.group_colors : [],
        label: typeof meta.color_variable === 'string' ? meta.color_variable : null
      };
    } else {
      var fieldName = 'single:' + id + ':value';
      if (mode !== FIELD_PREFIX + fieldName) return false;
      D.fields[fieldName] = quantisedField(
        meta.color_variable || 'Value',
        (Array.isArray(data.color) || ArrayBuffer.isView(data.color)) ? data.color : [],
        keys, data, null, true
      );
    }
    hidden = new Set();
    _ordD = null; _clipD = null; _fldCacheD = null; _fldCacheVal = null;
    panels.forEach(function (p) { p.miniBg = null; });
    pick = null; unpinTip(); closeCard(); cardMeta = null;
    renderLegend(); renderSelbar();
    _layoutKey = null; if (!resizeAll()) drawAll();
    updateMoranBadges();
    reportSinglePainted(id, view, D);
    return true;
  }

  function clearSelection() {
    pick = null; unpinTip(); closeCard(); clearLassos(); setSelection(null);
  }

  function clearSingleSelection(id) {
    var view = registerSingle(id); if (!view) return;
    view.selection = []; view.lenses = (view.lenses || []).map(function (lens) {
      return Object.assign({}, lens, { lassoData: null });
    });
    if (singleActive === id) clearSelection();
  }

  function captureSingleState(id) {
    var view = singleView(id);
    if (!view || !view.data) return null;
    if (singleActive === id) stashSingleState();
    // A grouped view has one lens per panel. Save the panel that holds the
    // brush, so the outline and its view return to that panel.
    var lenses = view.lenses || [];
    var panel = Math.max(0, lenses.findIndex(function (candidate) {
      return candidate && candidate.lassoData && candidate.lassoData.length > 2;
    }));
    var lens = lenses[panel] || {};
    var rotation = lens.rot || {};
    return {
      cells: (view.selection || []).slice(),
      geometry: lens.lassoData && lens.lassoData.length > 2 ? {
        mode: view.mode === 'box' ? 'box' : 'lasso', panel: panel,
        polygon: lens.lassoData.map(function (point) { return point.slice(); })
      } : null,
      view: {
        viewport: lens.view ? Object.assign({}, lens.view) : null,
        rotation: { x: Number(rotation.rx) || 0, y: Number(rotation.ry) || 0 },
        mode: view.mode || 'lasso', zoomed: !!lens.view,
        hidden_groups: (view.hiddenGroups || []).slice()
      }
    };
  }

  // A frame's arrays do not change: their extent is kept per array, since
  // the summary is asked for often (tests poll it) and walking 3.9 million
  // positions took a third of a second each time.
  var numericExtentCache = typeof WeakMap === 'function' ? new WeakMap() : null;
  function numericExtent(value) {
    var cacheable = numericExtentCache && value && typeof value === 'object';
    if (cacheable && numericExtentCache.has(value)) return numericExtentCache.get(value);
    var min = Infinity, max = -Infinity, count = 0;
    function visit(entry) {
      if (ArrayBuffer.isView(entry) && !(entry instanceof DataView)) {
        for (var i = 0, n = entry.length; i < n; i++) {
          var v = entry[i];
          if (v === v && v !== Infinity && v !== -Infinity) {
            if (v < min) min = v;
            if (v > max) max = v;
            count++;
          }
        }
        return;
      }
      if (Array.isArray(entry)) {
        for (var j = 0; j < entry.length; j++) visit(entry[j]);
        return;
      }
      var number = Number(entry);
      if (!isFinite(number)) return;
      min = Math.min(min, number); max = Math.max(max, number); count++;
    }
    visit(value);
    var result = count ? Object.freeze({ min: min, max: max, count: count }) : null;
    if (cacheable) numericExtentCache.set(value, result);
    return result;
  }

  function singleSummary(id) {
    var context = currentDatasetContext();
    var view = singleView(id, context);
    var ready = datasetContextApi().phase() === 'ready' && !!(view && view.data &&
      sameDatasetContext(view.dataset_context, context));
    var keys = ready && view.data.selection_key || [];
    var pointCount = ready && view.data.n != null
      ? Number(view.data.n)
      : (ready && Array.isArray(keys[0])
        ? keys.reduce(function (total, values) { return total + values.length; }, 0)
        : (ready ? keys.length : 0));
    return Object.freeze({
      ready: ready,
      viewId: id,
      dataset_context: context,
      datasetKey: context && context.dataset_key || null,
      generation: context && context.generation || null,
      epoch: context && context.epoch || null,
      pointCount: isFinite(pointCount) ? pointCount : 0,
      pointSize: ready ? (singleActive === id ? ps : view.data.point_size) : null,
      pointOpacity: ready ? (singleActive === id ? pointOpacity : view.data.point_opacity) : null,
      panels: ready && singleActive === id ? panelAppearance() : [],
      xExtent: ready ? numericExtent(view.data.x) : null,
      yExtent: ready ? numericExtent(view.data.y) : null,
      backgroundIdentity: ready ? view.background_identity || null : null,
      backgroundIdentities: ready ? (view.data.panels || []).map(function (panel) {
        return canonicalIdentity(panel.image_identity);
      }).filter(Boolean) : [],
      wireToken: ready && view.data.wire_token != null
        ? view.data.wire_token : null,
      grid: ready && singleActive === id ? gridSummary() : null
    });
  }
  // The section grid as drawn: the sections and their order, each shown
  // panel's cell count and whether its image is on screen.
  function gridSummary() {
    if (!sectionGridActive()) return null;
    var label = function (spaceId) {
      var space = spaceById[spaceId];
      return space ? (space._gridSection != null ? space._gridSection : space.label) : null;
    };
    var first = spaceById[singleGridSpaces[0]];
    return Object.freeze({
      sections: singleGridSpaces.map(label),
      shown: singleSpaceIds.map(label),
      // Shown sections whose cells a streaming grid has still to send.
      pending: singleSpaceIds.filter(function (spaceId) {
        return !!(spaceById[spaceId] && spaceById[spaceId]._gridPending);
      }).map(label),
      cells: singleSpaceIds.map(function (spaceId) {
        var space = spaceById[spaceId];
        return space && space._cells ? space._cells.length : D.n;
      }),
      images: singleSpaceIds.map(function (spaceId) {
        var space = spaceById[spaceId];
        return !!(space && space._imgReady && currentImage(space));
      }),
      // Points each shown panel put on screen (the GPU's count, else the
      // panel's positioned cells): a panel left blank reads 0.
      drawn: singleSpaceIds.map(function (spaceId) {
        var panel = panels.filter(function (p) { return p.spaceId === spaceId; })[0];
        if (!panel) return 0;
        if (panel.gpuCanvas && panel.gpuCanvas.style.display !== 'none' &&
            panel.gpuCanvas.dataset.pointCount != null) {
          return Number(panel.gpuCanvas.dataset.pointCount);
        }
        var space = spaceById[spaceId], unit = space && space._unit, count = 0;
        if (!unit || !unit.ok) return 0;
        var cells = space._cells;
        if (!cells) { for (var i = 0; i < unit.ok.length; i++) count += unit.ok[i]; return count; }
        for (var at = 0; at < cells.length; at++) count += unit.ok[cells[at]];
        return count;
      }),
      sharedGeometry: singleGridSpaces.every(function (spaceId) {
        return spaceById[spaceId].x === first.x;
      }),
      columns: gridColumnsChoice(singleSpaceIds.length),
      syncZoom: gridSyncZoom(),
      // Selected cells in each shown panel: a selection spans the sections.
      selected: singleSpaceIds.map(function (spaceId) {
        var space = spaceById[spaceId], count = 0;
        if (!sel || !space) return 0;
        if (!space._cells) return sel.size;
        for (var at = 0; at < space._cells.length; at++) {
          if (sel.has(space._cells[at])) count++;
        }
        return count;
      }),
      // The colour scale every panel reads, and the values each panel holds.
      colorRange: (function () {
        var shown = panels.filter(function (p) { return p.spaceId; })[0];
        var field = shown && fieldOf(shown);
        return field ? [field.min, field.max] : null;
      })(),
      valueRanges: singleSpaceIds.map(function (spaceId) {
        var space = spaceById[spaceId], panel = panels.filter(function (p) {
          return p.spaceId === spaceId;
        })[0];
        var field = panel && fieldOf(panel), values = field && field.raw;
        if (!values || !space || !space._cells) return null;
        var low = Infinity, high = -Infinity;
        for (var at = 0; at < space._cells.length; at++) {
          var value = values[space._cells[at]];
          if (value == null || !isFinite(value)) continue;
          if (value < low) low = value;
          if (value > high) high = value;
        }
        return isFinite(low) ? [low, high] : null;
      }),
      views: singleSpaceIds.map(function (spaceId) {
        var panel = panels.filter(function (p) { return p.spaceId === spaceId; })[0];
        return panel && panel.view ? Object.assign({}, panel.view) : null;
      })
    });
  }

  function downloadSinglePNG(id) {
    if (singleActive !== id) return false;
    return downloadVisiblePanelsPNG(pngFilename(id));
  }

  // `afterRender` keeps the state for the next render of the view: restored
  // controls (a grouping column) re-render it, and that render resets the
  // panels and the brush applied before it. Views are kept per dataset, so a
  // render of another dataset never receives it.
  function applySingleState(id, saved, options) {
    var target = registerSingle(id); if (!target) return { selectedCells: 0 };
    if (!target.data || (options && options.afterRender)) {
      target.pendingSavedState = saved;
      return { selectedCells: saved && saved.selection ? saved.selection.cells.length : 0 };
    }
    // A newer restore replaces a state still waiting for its render.
    if (target.pendingSavedState !== saved) target.pendingSavedState = null;
    var selection = saved && saved.selection || {};
    var view = saved && saved.view || {};
    var viewport = view.zoomed === false ? null : view.viewport;
    var panel = selection.geometry && Number(selection.geometry.panel) || 0;
    target.selection = (selection.cells || []).map(String);
    target.hiddenGroups = (view.hidden_groups || []).map(String);
    target.mode = view.mode || 'lasso';
    target.lenses = [];
    for (var index = 0; index < panel; index++) target.lenses.push({});
    target.lenses.push({
      view: viewport ? Object.assign({}, viewport) : null,
      rot: view.rotation ? {
        rx: Number(view.rotation.x) || 0, ry: Number(view.rotation.y) || 0
      } : null,
      lassoData: selection.geometry && selection.geometry.polygon
        ? selection.geometry.polygon.map(function (point) {
          return [Number(point[0]), Number(point[1])];
        }) : null
    });
    if (visibleSingleId() === id) activateSingle(id, false, true);
    return { selectedCells: target.selection.length };
  }

  // A restored view waits for the render its controls trigger. Any trusted
  // user interaction supersedes that wait, so a later, unrelated render cannot
  // reapply the saved view over what the user is looking at now.
  function dropPendingSingleState(id) {
    var view = id && singleView(id);
    if (view) view.pendingSavedState = null;
  }

  function onData(bundle) {
    if (!datasetMessageFresh(bundle)) return false;
    wireToken++;
    awaitingSupplement = null;
    applyData(bundle);
    return true;
  }

  function requestWireFallback(datasetId, fingerprint) {
    Shiny.setInputValue('coordviews_wire_fallback', {
      dataset_id: datasetId || '',
      dataset_fingerprint: fingerprint || '',
      dataset_context: currentDatasetContext(),
      nonce: Date.now()
    }, { priority: 'event' });
  }

  // Asks for the JSON bundle of the data set currently on screen.
  function fallbackCurrent() {
    requestWireFallback(D && D.dataset_id, D && configFingerprint());
  }

  function onBinaryData(buffer) {
    var token = ++wireToken;
    var started = performance.now();
    var decoded;
    var decodedAt;
    try {
      if (!window.CBViewWire || !window.CBViewWire.supported) {
        throw new Error('Linked views binary transport is unavailable');
      }
      decoded = reuseSharedProjection(window.CBViewWire.unpack(buffer));
      decodedAt = performance.now();
    } catch (error) {
      if (token !== wireToken) return;
      requestWireFallback('', '');
      return;
    }
    hydrateLinkedPrimaryResources(decoded).then(function (hydrated) {
      if (token !== wireToken) return;
      var applyStarted = performance.now();
      // A progressive primary frame is concealed until its supplement is
      // merged: ask for the supplement now and draw both at once, instead of
      // drawing and painting first a frame nobody sees (1.3 million cells:
      // 0.2 s). Drawn alone if the supplement is late.
      var bundle = hydrated.bundle;
      awaitingSupplement = bundle && bundle.progressive === true &&
        typeof Shiny !== 'undefined' && Shiny.setInputValue ? bundle : null;
      applyData(bundle);
      if (bundle && awaitingSupplement === bundle) {
        if (D === bundle && requestSupplement(true)) {
          window.setTimeout(function () {
            if (awaitingSupplement !== bundle) return;
            awaitingSupplement = null;
            if (D === bundle) { drawAll(); reportWorkspaceReady(); }
          }, 1500);
        } else {
          awaitingSupplement = null;
          if (D === bundle) { drawAll(); reportWorkspaceReady(); }
        }
      }
      var applyMs = performance.now() - applyStarted;
      var rendererStats = panels.length && panels[0].gpu && panels[0].gpu.stats
        ? panels[0].gpu.stats() : {};
      transportMetrics.primary = CBViewState.telemetry.transport(
        decoded.transport_profile,
        {
        bytes: buffer.byteLength,
        requestToBinaryMs: isFinite(linkedRequestTiming.requestAtMs)
          ? decodedAt - linkedRequestTiming.requestAtMs : null,
        decodeMs: decodedAt - started,
        projectionFetchMs: hydrated.projectionFetchMs,
        projectionBytes: hydrated.projectionBytes,
        projectionDownloadMs: hydrated.projectionDownloadMs,
        projectionDecodeMs: hydrated.projectionDecodeMs,
        metadataFetchMs: hydrated.metadataFetchMs,
        metadataBytes: hydrated.metadataBytes,
        applyMs: applyMs,
        rendererInitializationMs: Number(rendererStats.initializationMs),
        decodeToDrawMs: performance.now() - decodedAt
        },
        true,
        Date.now()
      );
    }).catch(function () {
      if (token !== wireToken) return;
      requestWireFallback(decoded && decoded.dataset_id,
        decoded && decoded.dataset_fingerprint);
    });
  }

  function hydrateLinkedGeometry(extra) {
    (extra.spaces || []).forEach(function (space) {
      var ref = space.geometry_ref;
      if (!ref) return;
      var base = D.projections && D.projections[ref.projection];
      if (!base || !base.x || !base.y || base.x.length !== D.n || base.y.length !== D.n ||
          !ref.exclude || typeof ref.exclude.length !== 'number') throw new Error('Invalid linked geometry reference');
      var last = -1;
      for (var j = 0; j < ref.exclude.length; j++) {
        var index = ref.exclude[j];
        if (!Number.isInteger(index) || index <= last || index >= D.n) throw new Error('Invalid linked geometry subset');
        last = index;
      }
      space.x = ref.exclude.length ? base.x.slice() : base.x;
      space.y = ref.exclude.length ? base.y.slice() : base.y;
      for (var k = 0; k < ref.exclude.length; k++) {
        space.x[ref.exclude[k]] = NaN; space.y[ref.exclude[k]] = NaN;
      }
      var original = spaceById[projectionId(ref.projection)];
      if (!ref.exclude.length && original) space._unit = original._unit;
    });
    return extra;
  }

  // Spatial scenes of a supplement may carry only their own points: `rows`
  // (0-based canonical rows) with x/y in the same order, either in the message
  // or fetched from the section's Pack geometry. Linked views draws arrays over
  // every cell, NaN outside the scene.
  function linkedSpatialScenes(extra) {
    var scenes = [];
    (extra.spaces || []).forEach(function (space) {
      if (!space || space.id !== 'spatial') return;
      scenes.push(space);
      (space.samples || []).forEach(function (sample) { scenes.push(sample); });
    });
    return scenes;
  }
  // Scenes of different cells (the sections of a data set) share one pair of
  // position arrays over every cell, and one pair of unit positions, each
  // scene writing its own cells only (as the sections of the Spatial grid
  // do, sharedSliceGeometry()). A scene that shares a cell with every pool so
  // far (an ROI inside its section) starts a pool of its own. A pair per scene
  // was 31 MB for the Allen atlas, 3.6 GB with its unit positions for its 59
  // sections.
  function scenePool(rows, n) {
    // The pools of the current data set (D), kept on the function.
    var pools = scenePool.pools;
    if (!pools || pools.data !== D) pools = scenePool.pools = { data: D, list: [] };
    var pool = null;
    for (var p = 0; p < pools.list.length && !pool; p++) {
      var candidate = pools.list[p], free = true;
      for (var j = 0; j < rows.length; j++) {
        if (candidate.taken[rows[j]]) { free = false; break; }
      }
      if (free) pool = candidate;
    }
    if (!pool) {
      pool = {
        x: new Float32Array(n).fill(NaN), y: new Float32Array(n).fill(NaN),
        taken: new Uint8Array(n),
        unit: { nx: new Float32Array(n), ny: new Float32Array(n) }
      };
      pools.list.push(pool);
    }
    for (var k = 0; k < rows.length; k++) pool.taken[rows[k]] = 1;
    return pool;
  }
  function hydrateSpatialScenes(extra) {
    linkedSpatialScenes(extra).forEach(function (scene) {
      var rows = scene.rows;
      if (rows == null) return;
      var xs = scene.x, ys = scene.y;
      if (scene.geometry_resource || !xs || !ys || typeof rows.length !== 'number' ||
          xs.length !== rows.length || ys.length !== rows.length) {
        throw new Error('Invalid spatial scene');
      }
      var n = D.n;
      for (var i = 0; i < rows.length; i++) {
        var row = rows[i];
        if (!Number.isInteger(row) || row < 0 || row >= n) throw new Error('Invalid spatial scene row');
      }
      // The scene's cells in canonical order: its panel normalises and uploads
      // only these, not every cell of the data set.
      scene._cells = Int32Array.from(rows).sort();
      delete scene.rows;
      // Two arrays over every cell per scene: build them when the scene is
      // first read (a section that is never shown never needs them).
      var dense = null;
      var expand = function () {
        if (!dense) {
          var pool = scenePool(rows, n);
          dense = {x: pool.x, y: pool.y};
          for (var j = 0; j < rows.length; j++) {
            dense.x[rows[j]] = xs[j];
            dense.y[rows[j]] = ys[j];
          }
          scene._unitArrays = pool.unit;
          rows = xs = ys = null;
        }
        return dense;
      };
      ['x', 'y'].forEach(function (key) {
        var settle = function (value) {
          Object.defineProperty(scene, key, {
            value: value, writable: true, enumerable: true, configurable: true
          });
          return value;
        };
        Object.defineProperty(scene, key, {
          enumerable: true, configurable: true,
          get: function () { return settle(expand()[key]); },
          set: settle
        });
      });
    });
    return extra;
  }

  function hydrateSparseLinked(extra) {
    var cloneIndex = extra.clone && extra.clone.index;
    var hydrateGroups = function (groups) {
      Object.keys(groups || {}).forEach(function (name) {
        var group = groups[name];
        var index = group && group.clone_index ? cloneIndex : group && group.index;
        if (!group || !index || !group.values || group.default == null) return;
        group.values = window.CBViewState.expandSparse(
          index, group.values, D.n, Number(group.default)
        );
        delete group.index; delete group.clone_index; delete group.default;
      });
    };
    hydrateGroups(extra.groups);
    hydrateGroups(extra.cat_extra);
    if (extra.clone && cloneIndex && extra.clone.code) {
      extra.clone.id = window.CBViewState.expandSparse(
        cloneIndex, extra.clone.code, D.n, -1
      );
      delete extra.clone.index; delete extra.clone.code;
    }
    return extra;
  }

  function applyCloneSupplement(extra) {
    var cloneSpace = (extra.spaces || []).filter(function (space) {
      return space && space.id === 'clone';
    })[0];
    var oldOrder = orderedSpaces();
    var appendOnly = !singleActive && colorBy !== GENE_PANELS_MODE &&
      !spaceById.clone && cloneSpace && oldOrder.every(function (id) {
        var space = spaceById[id];
        return id === 'trekker' || isProjectionSpace(space) ||
          !!(space && space.trajectory) || isSpatialSpace(space);
      });
    if (!appendOnly) return false;
    ensurePanelSlots(oldOrder.length + 1);
    buildPanels();
    var panel = panels[oldOrder.length];
    if (!panel) return false;

    mergeSupplementAttrs(D, extra);
    D.spaces = (D.spaces || []).concat(extra.spaces || []);
    D.clone = extra.clone;
    linkedBundle = D;
    sanitiseColors(extra);

    cloneSpace._unit = null;
    spaceById.clone = cloneSpace;
    syncCloneTiers();
    setSegOn('stack');
    applyCloneLayout('stack');

    panel.spaceId = 'clone';
    panel.colorBy = null;
    clearPanelView(panel);
    if (panel.pane) {
      var reappearing = panel.pane.classList.contains('cv-hidden');
      panel.pane.classList.remove('cv-hidden', 'cv-focus-primary', 'cv-focus-context');
      panel.pane.style.order = '';
      if (focusPanel) {
        panel.pane.classList.add('cv-focus-context');
        panel.pane.style.order = '1';
      }
      if (reappearing) fadeInPane(panel.pane);
    }
    var title = $('cv-title-' + panel.key.toLowerCase());
    if (title) title.textContent = cloneSpace.label || 'Clonal expansion';
    var moran = $('cv-moran-' + panel.key.toLowerCase());
    if (moran) { moran.style.display = 'none'; moran.textContent = ''; }
    var trekker = $('cv-tk-info-' + panel.key.toLowerCase());
    if (trekker) trekker.style.display = 'none';

    updateFocusButtons();
    updateZselButtons();
    syncOrbitButtons();
    updateSpaceScopedControls();
    renderWorkspaceGuide();
    renderMeta();
    fillColorPicker();
    renderGroupFilters();
    renderLegend();
    renderReadout();
    _layoutKey = null;
    resizeAll();
    return true;
  }

  // Keeps a Linked supplement until the Linked bundle is mounted again: hydration
  // and drawing use D, which a specialist page may currently own.
  function holdSupplement(item) {
    if (D === linkedBundle) return false;
    deferredLinkedSupplements.push(item);
    return true;
  }

  // Folds a supplement's group and field dictionaries into `target`.
  function mergeSupplementAttrs(target, extra) {
    target.groups = Object.assign({}, target.groups, extra.groups);
    target.cat_extra = Object.assign({}, target.cat_extra, extra.cat_extra);
    target.cat_skipped = extra.cat_skipped || target.cat_skipped;
    target.fields = Object.assign({}, target.fields, extra.fields);
    return target;
  }

  function linkedSupplementFresh(extra) {
    return !!(extra && linkedBundle && datasetMessageFresh(extra) &&
      sameDatasetContext(extra.dataset_context, linkedBundle.dataset_context) &&
      extra.dataset_id === linkedBundle.dataset_id &&
      extra.dataset_fingerprint === configFingerprint() &&
      extra.progressive_token === linkedBundle.progressive_token);
  }

  function applyHydratedSupplement(extra, metric) {
    if (!linkedSupplementFresh(extra)) return;
    // A clone supplement can arrive here in a later animation frame, after
    // navigation has mounted another page's data in the shared renderer.
    if (holdSupplement({ extra: extra, metric: metric })) return;
    var drawStarted = performance.now();
    // The primary frame waited for this supplement undrawn.
    var undrawn = !!awaitingSupplement && awaitingSupplement === D;
    awaitingSupplement = null;
    try {
      var structural = !!(extra.clone || extra.trekker ||
        (extra.spaces && extra.spaces.length) ||
        (extra.projections && Object.keys(extra.projections).length));
      var cloneOnly = !!(extra.clone && !extra.trekker &&
        extra.spaces && extra.spaces.length === 1 &&
        extra.spaces[0].id === 'clone' &&
        (!extra.projections || !Object.keys(extra.projections).length));
      if (cloneOnly && applyCloneSupplement(extra)) {
        if (extra.progressive_complete !== false) D.progressive = false;
        if (undrawn) drawAll();
        reportWorkspaceReady();
      } else if (structural) {
        var saved = exportRuntimeWorkspace();
        var hadSpatial = !!spatialTemplate;
        var merged = mergeSupplementAttrs(Object.assign({}, D, {
          projections: Object.assign({}, D.projections, extra.projections),
          spaces: (D.spaces || []).concat(extra.spaces || []),
          clone: extra.clone || D.clone,
          trekker: extra.trekker || D.trekker,
          progressive: extra.progressive_complete === false
            ? D.progressive : false
        }), extra);
        drawAllDeferred = true;
        try {
          applyData(merged);
          // The primary frame has no Spatial choice to restore. Keep the
          // default arriving sections, but preserve an explicit empty choice
          // when Spatial was already available before this supplement.
          if (!hadSpatial && spatialTemplate && saved.view) {
            saved.view.spatial_sections = selectedSpatial.slice();
          }
          restoreWorkspace(saved);
        } finally {
          drawAllDeferred = false;
        }
        drawAll();
        reportWorkspaceReady();
      } else {
        mergeSupplementAttrs(D, extra);
        if (extra.progressive_complete !== false) D.progressive = false;
        linkedBundle = D;
        sanitiseColors(D);
        fillColorPicker();
        renderGroupFilters();
        renderLegend();
        if (undrawn) drawAll();
        reportWorkspaceReady();
      }
      transportMetrics[extra.progressive_complete === false
        ? 'clone' : 'supplement'] = CBViewState.telemetry.snapshot(metric, {
        decodeToDrawMs: performance.now() - drawStarted
      });
      if (!D.progressive && pendingCloneSupplement) {
        var pending = pendingCloneSupplement;
        pendingCloneSupplement = null;
        window.requestAnimationFrame(function () {
          window.setTimeout(function () {
            applyHydratedSupplement(pending.extra, pending.metric);
          }, 0);
        });
      }
    } catch (error) {
      fallbackCurrent();
    }
  }

  function onBinarySupplement(buffer) {
    var started = performance.now();
    try {
      var extra = window.CBViewWire.unpack(buffer);
      var decodedAt = performance.now();
      if (!extra) throw new Error('Linked views supplement is empty');
      if (!linkedSupplementFresh(extra)) return;
      if (holdSupplement({ buffer: buffer })) return;
      var finish = function () {
        if (!linkedSupplementFresh(extra) || holdSupplement({ buffer: buffer })) return;
        extra = hydrateSparseLinked(
          hydrateLinkedGeometry(hydrateSpatialScenes(extra))
        );
        var metric = CBViewState.telemetry.transport(
          extra.transport_profile,
          {bytes: buffer.byteLength, decodeMs: decodedAt - started},
          false,
          Date.now()
        );
        if (extra.progressive_complete === false && D.progressive) {
          pendingCloneSupplement = { extra: extra, metric: metric };
          return;
        }
        applyHydratedSupplement(extra, metric);
      };
      // Projections the Viewer Pack serves arrive as descriptors; fetch them
      // (shared HTTP cache) before merging. Any failure takes the full bundle.
      var resourced = Object.keys(extra.projections || {}).filter(function (name) {
        var projection = extra.projections[name];
        return projection && projection.projection_resource &&
          projection.projection_resource.url;
      });
      var geometric = linkedSpatialScenes(extra).filter(function (scene) {
        return scene.geometry_resource && scene.geometry_resource.url;
      });
      if (!resourced.length && !geometric.length) {
        finish();
        return;
      }
      var bundle = linkedBundle;
      var sceneGeometry = geometric.map(function (scene) {
        var resource = scene.geometry_resource;
        return fetchValidatedSingleGeometryResource(
          resource,
          { dataset_identity: linkedBundleResourceIdentity(bundle) },
          Number(resource.cells)
        ).then(function (result) {
          scene.x = result.coordinates.x;
          scene.y = result.coordinates.y;
          delete scene.geometry_resource;
        });
      });
      Promise.all(sceneGeometry.concat(resourced.map(function (name) {
        var projection = extra.projections[name];
        return fetchValidatedProjectionResource(
          projection.projection_resource,
          { dataset_identity: linkedBundleResourceIdentity(bundle) },
          bundle.n
        ).then(function (result) {
          setProjectionCoordinates(projection, result.coordinates);
          delete projection.projection_resource;
        });
      }))).then(function () {
        try {
          finish();
        } catch (error) {
          fallbackCurrent();
        }
      }, function () {
        if (linkedSupplementFresh(extra)) {
          requestWireFallback(bundle.dataset_id, configFingerprint());
        }
      });
    } catch (error) {
      fallbackCurrent();
    }
  }

  function onBinaryAttribute(buffer) {
    try {
      var message = window.CBViewWire.unpack(buffer);
      if (!datasetMessageFresh(message) || !D || !message || message.dataset_id !== D.dataset_id ||
          message.dataset_fingerprint !== configFingerprint()) return;
      var target = message.kind === 'groups' && D.groups;
      if (!target || !target[message.name] || !message.value) return;
      var resource = message.value.values_resource;
      if (!resource) { applyAttribute(message); return; }
      // The Viewer Pack's codes for a canonical bundle. Anything the checks
      // reject is asked for again over the websocket.
      var bundle = D;
      fetchValidatedMetadataCodesResource(
        resource, bundle.n, linkedBundleResourceIdentity(bundle)
      ).then(function (result) {
        if (D !== bundle || !datasetMessageFresh(message)) return;
        message.value.values = wireGroupCodes(result.values);
        delete message.value.values_resource;
        applyAttribute(message);
      }).catch(function () {
        if (D !== bundle || !datasetMessageFresh(message)) return;
        sendAttributeRequest(message.name, true);
      });
    } catch (error) {
      requestWireFallback(D && D.dataset_id, D && configFingerprint());
    }
  }
  function applyAttribute(message) {
    var target = D && message.kind === 'groups' && D.groups;
    if (!target || !target[message.name]) return;
    target[message.name] = message.value;
    if (deferredColorRequest === message.name) {
      deferredColorRequest = null;
      setColorBy(message.name);
    } else if (groupFilter[message.name]) {
      applyActiveChange();
    }
    if (linkedSplitBy === message.name) relayoutLinkedSplit();
  }
  // Pack codes mark a missing value -1; the websocket sends R's NA, which
  // CBViewWire unpacks into a plain array holding null. Give a group the
  // same values whichever way they came.
  function wireGroupCodes(values) {
    for (var i = 0; i < values.length; i++) {
      if (values[i] < 0) {
        return Array.from(values, function (code) { return code < 0 ? null : code; });
      }
    }
    return values;
  }

  function onSingleBinary(buffer) {
    try {
      var decoded = window.CBViewWire.unpack(buffer);
      if (!decoded || !decoded.id) return;
      if (!datasetMessageFresh(decoded)) {
        releaseEarlySingleRequest(decoded);
        return;
      }
      var message = reuseSharedSingleProjection(decoded);
      if (!message) {
        singleRequests.delete(singleRequestKey(decoded.id, decoded.dataset_context));
        Shiny.setInputValue('coordviews_shared_base', {}, { priority: 'event' });
        Shiny.setInputValue(decoded.id + '_render_request', {nonce:Date.now(), dataset_context:currentDatasetContext()}, {
          priority: 'event'
        });
        return;
      }
      if (!datasetMessageFresh(message)) return;
      var namesFailed = false;
      (frameNeedsCellNames(message)
        ? resolveFrameCellNames(message).then(hydrateSingleProjectionResource, function (error) {
          namesFailed = true;
          throw error;
        })
        : hydrateSingleProjectionResource(message)).then(function (hydrated) {
        if (!datasetMessageFresh(hydrated)) return;
        if (hydrated.dataset_identity) {
          window.cerebroSavedViewDataset = hydrated.dataset_identity;
        }
        renderSingleAfterOutputs(hydrated);
      }).catch(function () {
        if (!datasetMessageFresh(message)) return;
        if (namesFailed) {
          cellNamesResourceFailed(message.id, message.data.cell_names_resource);
          return;
        }
        var failed = message.data && (
          message.data.projection_resource ||
          (message.data.trajectory_frame_resource &&
            message.data.trajectory_frame_resource.projection)
        );
        if (failed && failed.url && typeof Shiny !== 'undefined') {
          Shiny.setInputValue(
            message.id + '_projection_resource_failed',
            String(failed.url),
            { priority: 'event' }
          );
        }
      });
    } catch (error) {
      return;
    }
  }

  function onSingleAuxBinary(buffer) {
    var message;
    try {
      message = window.CBViewWire.unpack(buffer);
    } catch (error) {
      return;
    }
    if (!message || !message.cell_names_resource) {
      applySingleAux(message);
      return;
    }
    resolveAuxCellNames(message).then(applySingleAux, function () {
      cellNamesResourceFailed(message.id, message.cell_names_resource);
    });
  }
  // Without the cell-name file the names come in messages again: render the
  // view once more, after telling the server not to offer the file.
  function cellNamesResourceFailed(id, resource) {
    if (typeof Shiny === 'undefined' || !id || !resource) return;
    Shiny.setInputValue('cell_view_names_resource_failed',
      String(resource.url), {priority: 'event'});
    Shiny.setInputValue(id + '_render_request',
      {nonce: Date.now(), dataset_context: currentDatasetContext()},
      {priority: 'event'});
  }

  function applySingleAux(message) {
    try {
      if (!datasetMessageFresh(message)) return;
      var view = message && singleView(message.id, message.dataset_context);
      if (!view || !sameDatasetContext(view.dataset_context, message.dataset_context) ||
          Number(view.aux_render_token) !== Number(message.render_token)) return;
      if (!CBViewState.specialistLifecycle.acceptAux(view, message)) return;
      var hasCells = message.selection_key != null;
      if (hasCells) {
        view.data.selection_key = message.selection_key;
        view.data.selection_rows = message.selection_rows;
      }
      if (hasCells && !(message.hover && message.hover.pending)) {
        singleAuxCache[message.id] = Object.assign({}, message, {
          aux_origin_token: message.aux_origin_token != null
            ? message.aux_origin_token : message.wire_token
        });
      }
      view.hover = message.hover || {};
      // Hidden (a frame prepared behind Data info): its cells and hover reach
      // the page's state when the view is shown (activateSingle()).
      if (singleActive !== message.id) { view._heldAux = message; return; }
      applyActiveSingleAux(view, message);
    } catch (error) {
      return;
    }
  }

  // The cells and hover of an accepted aux message, for the view on screen.
  function applyActiveSingleAux(view, message) {
    try {
      var hasCells = message.selection_key != null;
      var canonicalGroups = view.data.canonical_group;
      if (hasCells) {
        var cells = singlePayloadCells(view);
        if (ArrayBuffer.isView(canonicalGroups) && canonicalGroups.length === D.n) {
          cells = CBViewState.canonicalAuxValues(view.data.selection_key, canonicalGroups, '');
        }
        if (cells.length !== D.n) return;
        D.cells = cells;
        D.rows = singlePayloadRows(view.data.selection_rows,
          ArrayBuffer.isView(canonicalGroups) ? canonicalGroups : null, D.n);
        singleIndexCells = null; singleIndexMap = null;
        reportSelection('aux');
        // Filters that waited for these rows (a section frame) apply now.
        var filters = view.clientFilters || {};
        if (Object.keys(filters).some(function (name) { return !filters[name].values; })) {
          applySingleClientFilters(message.id);
          applyActiveChange();
        }
      }
      var nested = view.meta && view.meta.color_type === 'categorical' &&
        !ArrayBuffer.isView(canonicalGroups);
      var offsets = null;
      if (nested) {
        var groups = Array.isArray(view.data.x) ? view.data.x : [];
        offsets = new Uint32Array(groups.length + 1);
        groups.forEach(function (group, index) {
          offsets[index + 1] = offsets[index] + (group ? group.length : 0);
        });
      }
      var hover = view.hover || {};
      var modes = hover.hoverinfo;
      var enabled = Array.isArray(modes)
        ? modes.some(function (mode) { return mode !== 'skip'; })
        : modes !== 'skip';
      // A frame of canonical codes with a hover mode per trace (the Immune
      // repertoire's Clonal projection from its Viewer Pack frame): a cell
      // takes its trace's mode, as a cell of a trace sent in groups does.
      var traceMask = null;
      if (ArrayBuffer.isView(canonicalGroups) && Array.isArray(modes)) {
        traceMask = new Uint8Array(canonicalGroups.length);
        for (var maskAt = 0; maskAt < canonicalGroups.length; maskAt++) {
          var traceMode = modes[canonicalGroups[maskAt]];
          traceMask[maskAt] = traceMode != null && traceMode !== 'skip' ? 1 : 0;
        }
      }
      // Hidden sections of a grid take the columns too, for when they show.
      singleSpaceIds.concat(singleGridSpaces.filter(function (spaceId) {
        return singleSpaceIds.indexOf(spaceId) < 0;
      })).forEach(function (spaceId) {
        var space = spaceById[spaceId];
        if (!space) return;
        space._hover = ArrayBuffer.isView(canonicalGroups)
          ? (CBViewState.canonicalAuxValues(hover.text, canonicalGroups, '') || [])
          : (Array.isArray(hover.text) ? hover.text : []);
        space._hoverColumns = Array.isArray(hover.columns)
          ? hover.columns.map(function (column) {
            if (!ArrayBuffer.isView(canonicalGroups)) return column;
            return Object.assign({}, column, {
              values: CBViewState.canonicalAuxValues(column.values, canonicalGroups, null)
            });
          }) : [];
        space._hoverModes = modes;
        space._hoverOffsets = offsets;
        space._hoverEnabled = enabled;
        space._hoverMask = traceMask;
      });
      // Panels hold some of the frame's cells each (activateSingle()).
      if (singleSpaceIds.length && view.meta && view.meta.space_label &&
          !Array.isArray(view.data && view.data.panels)) {
        cacheSharedProjection(
          String(view.meta.space_label),
          spaceById[singleSpaceIds[0]],
          D.n
        );
      }
      panels.forEach(function (panel) {
        var tip = $(panel.tipId);
        var cell = pinnedTip.panel === panel ? pinnedTip.cell : hoverCell;
        if (tip && cell != null && Number(tip.style.opacity) > 0) {
          if (pinnedTip.panel === panel) pinTip(panel, cell);
          else tip.innerHTML = hoverHtml(cell, false, panel);
        }
      });
      if (cardOpen()) requestCardMetadata();
    } catch (error) {
      return;
    }
  }

  function applyData(bundle) {
    if (!datasetMessageFresh(bundle)) return;
    // A data set the builders cannot turn into a bundle (no embedding, or a
    // build error) arrives as {error: "..."}. Blank the workspace and SAY so —
    // returning early would leave the PREVIOUS data set's panels on screen,
    // silently attributing one data set's cells to another.
    if (!bundle || bundle.error || !bundle.spaces || !bundle.spaces.length) {
      linkedBundle = null;
      resetSingleViews();
      showUnavailable(bundle && bundle.error);
      reportWorkspaceReady();
      return;
    }
    if (singleActive) leaveSingle();
    linkedBundle = bundle;
    D = bundle;
    Object.keys(D.projections || {}).forEach(function (name) {
      var projection = D.projections[name];
      if (projection && projection.x && projection.y) {
        cacheSharedProjection(name, projection, D.n);
      }
    });
    sanitiseColors(D);
    syncCloneTiers();
    _clipD = null;   // ranges belong to the data set that produced them
    // Image ids belong to the object that produced them, so alignment stored
    // under them is dropped when the DATA SET changes -- not when a bundle
    // arrives. A bundle can be re-sent when returning to the tab; clearing on
    // every push meant a user's alignment work survived only until they looked
    // away.
    var datasetIdentity = datasetContextApi().key(D.dataset_context);
    var dataChanged = datasetIdentity !== dataShown;
    syncLinkedHoverDefault(dataChanged);
    syncLinkedBackgroundsDefault(dataChanged);
    var previousSelected = selectedSpatial.slice();
    var hadSpatial = !!spatialTemplate;
    var previousProjections = selectedProjections.slice();
    var previousActiveName = activeSpatial() && activeSpatial()._sampleName;
    if (dataChanged) {
      // Not the single pages: dataShown is also unset on the first Linked
      // bundle of a data set, and their selections, Focus and lenses must
      // survive that. A real switch resets them (invalidateDatasetViewState).
      imgStates = {};
      imgChoice = {};
      pendingCloneDetails.clear();
      pendingCloneSupplement = null;
      deferredLinkedSupplements = [];
    }
    dataShown = datasetIdentity;
    imgToken++;
    closeCard(); cardMeta = null;   // the card described the previous data set
    var previousSpaces = spaceById;
    spaceById = {};
    spatialTemplate = null;
    D.spaces.forEach(function (s) {
      var referenced = s.geometry_ref && D.projections[s.geometry_ref.projection];
      if (!referenced || s.x !== referenced.x || s.y !== referenced.y) s._unit = null;
      if (s.id === 'spatial') spatialTemplate = s;
      else if (s.id === 'expression') { /* rebuilt from D.projections below */ }
      else {
        spaceById[s.id] = s;
        if (s.background_scope) s._sampleName = s.background_scope;
      }
    });
    var projectionNames = D.projections ? Object.keys(D.projections) : [];
    var configuredInitialProjections = Array.isArray(D.initial_projections)
      ? D.initial_projections
      : (typeof D.initial_projections === 'string' ? [D.initial_projections] : []);
    configuredInitialProjections = configuredInitialProjections.filter(function (name, index) {
      return projectionNames.indexOf(name) >= 0 &&
        configuredInitialProjections.indexOf(name) === index;
    });
    selectedProjections = dataChanged
      ? configuredInitialProjections
      : previousProjections.filter(function (name) {
      return projectionNames.indexOf(name) >= 0;
    });
    if (!selectedProjections.length && projectionNames.length) {
      selectedProjections = [D.default_projection &&
        projectionNames.indexOf(D.default_projection) >= 0
        ? D.default_projection : projectionNames[0]];
    }
    rebuildProjectionInstances(previousSpaces);
    var initialSamples = spatialSamples();
    var availableSamples = initialSamples.map(function (sample) { return sample.name; });
    selectedSpatial = dataChanged ? [] : previousSelected.filter(function (name) {
      return availableSamples.indexOf(name) >= 0;
    });
    // Show individual FOV/ROI scenes by default, without their duplicate
    // All ROIs overviews. Use scene metadata, never dataset names or labels.
    // Later bundles preserve manual choices, including overviews or none.
    if ((dataChanged || !hadSpatial) && initialSamples.length) {
      selectedSpatial = initialSamples.filter(function (sample) {
        return sample.is_roi_overview !== true;
      }).map(function (sample) { return sample.name; });
    }
    trimSelectionToCap();
    var activeName = !dataChanged && selectedSpatial.indexOf(previousActiveName) >= 0
      ? previousActiveName : selectedSpatial[0];
    activeSpatialId = activeName ? spatialId(activeName) : null;
    rebuildSpatialInstances();
    Object.keys(spaceById).forEach(function (id) {
      var direct = spaceById[id];
      if (!direct || !direct.background_scope) return;
      var images = spatialImages(direct);
      var scopeKey = backgroundStateKey(direct);
      direct._customImageId = Object.prototype.hasOwnProperty.call(imgChoice, scopeKey)
        ? imgChoice[scopeKey] : ((images[0] && images[0].id) || IMG_NONE);
      loadSpaceImage(direct);
    });
    colorBy = D.default_group ||
      (D.groups ? Object.keys(D.groups)[0] : null) || null;
    unpinTip();
    hidden = new Set(); sel = null; selectionSource = null;
    selectionSourceSpace = null;
    pick = null; hoverCell = null;
    focusPanel = null;
    // Reset point appearance only for a genuinely different data set. A bundle
    // can be re-sent after returning to the tab; that refresh must not discard
    // the user's shared override.
    if (dataChanged) {
      var authorDisplay = D.display_defaults || {};
      labelsOn = authorDisplay.group_labels === true;
      bordersOn = authorDisplay.draw_border === true;
      pictureOutlineOn = authorDisplay.spatial_picture_outline !== false;
      keepPlotsSquare = authorDisplay.keep_square === true;
      colorClip = [0, 0.01, 0.02, 0.05].indexOf(authorDisplay.color_clip) >= 0
        ? authorDisplay.color_clip : 0.01;
      var clipControl = $('cv-clip');
      if (clipControl) clipControl.value = String(colorClip);
      groupFilter = {}; deferredColorRequest = null;
      var labelsControl = $('cv-labels');
      if (labelsControl) labelsControl.checked = labelsOn;
      var bordersControl = $('cv-borders');
      if (bordersControl) bordersControl.checked = bordersOn;
      var outlineEl = $('cv-picture-outline');
      if (outlineEl) outlineEl.checked = pictureOutlineOn;
      var squareControl = $('cv-square-plots');
      if (squareControl) squareControl.checked = keepPlotsSquare;
      var configuredOpacity = Number(D.default_point_opacity);
      pointOpacity = D.default_point_opacity != null && isFinite(configuredOpacity)
        ? Math.max(0, Math.min(1, configuredOpacity)) : 0.8;
      var configuredPointSize = Number(D.default_point_size);
      ps = D.default_point_size != null && isFinite(configuredPointSize)
        ? Math.max(1, Math.min(20, configuredPointSize)) : DEFAULT_POINT_SIZE;
      pointSizeEdited = false;
      pointOpacityEdited = false;
      psSeeded = true;
      setLinkedSliderValue('cv-ps', ps, 0.2);
      setLinkedSliderValue('cv-opacity', pointOpacity, 0.05);

      var configuredPercentage = Number(D.default_percentage_cells_to_show);
      pctShow = D.default_percentage_cells_to_show != null &&
        isFinite(configuredPercentage)
        ? Math.max(10, Math.min(100, configuredPercentage)) : 100;
      pctEdited = false;
      rebuildPctMask();
      setLinkedSliderValue('cv-pct', pctShow, 10);
    }
    syncSharedScatter();
    syncPointControls();
    // A new data set starts with advanced settings closed. Not the same data
    // set: its supplement (merged here once it arrives, applyHydratedSupplement())
    // or a bundle sent again must leave a drawer the user opened meanwhile open.
    if (dataChanged) closeMore();
    // Trekker controls reset
    dissolvePct = 0; dissolveThresh = null; evidenceOn = false; nicheRadius = 250;
    nicheSet = null;
    setLinkedSliderValue('cv-dissolve', dissolvePct, 5);
    var evEl = $('cv-evidence'); if (evEl) evEl.checked = false;
    setLinkedSliderValue('cv-niche', nicheRadius, 25);

    ensurePanelSlots(orderedSpaces().length);
    renderMeta();

    buildPanels();
    // Give every present space its own panel and hide the unused slots (this also
    // places the Trekker info button on the Trekker panel).
    layoutPanels();
    syncModeButtons();
    updateSelActions();   // hide Clear until a selection exists
    updateZselButtons();
    // Immune axis present → reveal the clonal-layout switch and lay out the
    // clone space (client-owned) before the first projection runs.
    var hasClone = !!spaceById['clone'];
    if (hasClone) { setSegOn('stack'); applyCloneLayout('stack'); }
    // Show the space-scoped controls that match the spaces now on screen.
    updateSpaceScopedControls();
    // Trekker controls (dissolve + evidence) appear only when the bundle has them
    var hasTk = !!(D.trekker && (D.trekker.conf || D.trekker.evidence));
    setTrekkerSettingsVisible(hasTk);
    var tkInsights = $('cv-tk-insights');
    if (tkInsights) tkInsights.style.display = D.trekker ? '' : 'none';
    setTrekkerInsightsOpen(false);
    selectTrekkerInsight('cell');
    if (D.trekker) fillTrekkerInsights();
    // positioning-evidence markers default ON when the data set carries them
    evidenceOn = !!(D.trekker && D.trekker.evidence);
    var evChk = $('cv-evidence'); if (evChk) evChk.checked = evidenceOn;
    fillColorPicker();
    fillProjPicker();
    fillSplitPicker();
    fillSpatialPicker();
    fillBackgroundPicker();
    renderGroupFilters();
    activateSpatial(activeSpatialId);
    // hide the gene/RGB pickers on a fresh dataset (starts in a categorical mode)
    var geneCtl = $('cv-gene-ctl'), rgbCtl = $('cv-rgb-ctl');
    if (geneCtl) geneCtl.style.display = 'none';
    if (rgbCtl) rgbCtl.style.display = 'none';
    updateClipControl();
    panels.forEach(function (p) {
      var t = $('cv-title-' + p.key.toLowerCase());
      if (t) { var sp = spaceById[p.spaceId]; t.textContent = sp ? sp.label : p.spaceId; }
    });
    renderLegend();
    // The selection bar or workspace guide takes height above the panes: show
    // it before the first fit, or the panes move and are drawn again.
    renderSelbar();
    resizeAll();
    setTimeout(syncPointControls, 0);
    renderReadout();
    // Clear the server-side selection too: sel was reset to null above, but the
    // server input still holds the PREVIOUS dataset's barcodes until we push. The
    // "selected cells" plot/table (server-rendered) key off it, so without this
    // they'd show stale/wrong cells after a dataset switch.
    reportSelection();
    if (pendingColorPatch && applyColorPatch(pendingColorPatch)) {
      pendingColorPatch = null;
    }
    reportWorkspaceReady();
    if (!rebuildingBase) {
      var singleId = visibleSingleId();
      if (singleId && singleView(singleId)) activateSingle(singleId);
    }
  }

  // ---- portable local workspace ------------------------------------------
  // The JSON contains identities and interaction state only; no expression,
  // coordinates, images, receptor sequences or other source data leave D.
  function configFingerprint() {
    if (!D) return '';
    if (typeof D.dataset_fingerprint === 'string' && D.dataset_fingerprint) {
      return D.dataset_fingerprint;
    }
    if (typeof D.cell_fingerprint === 'string' && D.cell_fingerprint) {
      return D.cell_fingerprint;
    }
    if (!Array.isArray(D.cells)) return '';
    var a = 2166136261, b = 2246822519;
    D.cells.forEach(function (cell) {
      var text = String(cell) + '\u0000';
      for (var i = 0; i < text.length; i++) {
        a = Math.imul(a ^ text.charCodeAt(i), 16777619) >>> 0;
        b = Math.imul(b ^ text.charCodeAt(i), 3266489917) >>> 0;
      }
    });
    return D.cells.length + ':' + a.toString(16) + ':' + b.toString(16);
  }

  function selectedCellIds() {
    var out = [];
    if (sel && Array.isArray(D && D.cells)) {
      sel.forEach(function (index) { out.push(D.cells[index]); });
    }
    return out;
  }

  function selectedCellIndices() {
    return sel ? Array.from(sel) : [];
  }

  function namedFilters() {
    var out = {};
    Object.keys(groupFilter).forEach(function (name) {
      var group = D.groups && D.groups[name];
      if (!group) return;
      out[name] = Array.from(groupFilter[name]).map(function (index) {
        return group.levels[index];
      });
    });
    return out;
  }

  function savedHiddenLevels() {
    var group = catOf(colorBy);
    if (!group || !hidden.size) return [];
    return [{
      group: colorBy,
      levels: Array.from(hidden).sort(function (a, b) { return a - b; })
        .map(function (index) { return group.levels[index]; })
    }];
  }

  function savedLenses() {
    return panels.filter(function (panel) { return !!panel.spaceId; }).map(function (panel) {
      var view = panel.view || { cx: 0.5, cy: 0.5, span: 1 };
      return {
        space: panel.spaceId,
        viewport: { cx: view.cx, cy: view.cy, span: view.span },
        rotation: panel.rot ? { rx: panel.rot.rx, ry: panel.rot.ry } : null
      };
    });
  }

  function savedGeometry() {
    var source = null;
    panels.some(function (panel) {
      if (!panel.lassoData || !panel.spaceId) return false;
      source = {
        space: panel.spaceId,
        mode: selectMode === 'box' ? 'box' : 'lasso',
        polygon: panel.lassoData
      };
      return true;
    });
    return source;
  }

  function savedBackgrounds() {
    return selectedSpatial.map(function (name) {
      var space = spaceById[spatialId(name)];
      var images = spatialImages(space);
      if (!space || !images.length) return null;
      stashImgState(space);
      var selectedImage = space._customImageId || images[0].id;
      var image = currentImage(space) || images.filter(function (item) {
        return item.id === selectedImage;
      })[0] || images[0];
      var key = imgKey(space, image);
      var state = space._imgState || (key && imgStates[key]) || presetState(image);
      return {
        section: name,
        mode: selectedImage === IMG_NONE ? 'none' : 'image',
        image_id: selectedImage === IMG_NONE ? null : selectedImage,
        opacity: state.opacity,
        alignment: {
          show: state.show !== false,
          offset_x: state.offsetX,
          offset_y: state.offsetY,
          scale_x: state.scaleX,
          scale_y: state.scaleY,
          rotation: state.rotate,
          flip_x: !!state.flipX,
          flip_y: !!state.flipY,
          lock_aspect: state.lock !== false
        }
      };
    }).filter(Boolean);
  }

  function selectedGene(id) {
    var input = $(id);
    return input && typeof input.value === 'string' ? input.value : '';
  }
  function selectedGenes(id) {
    var input = $(id);
    if (!input) return [];
    if (input.selectize) return input.selectize.items.slice();
    return Array.prototype.map.call(input.selectedOptions || [], function (option) {
      return option.value;
    });
  }

  function exportRuntimeWorkspace() {
    var config = exportWorkspace();
    // Internal navigation/progressive redraws must retain author defaults.
    // Keep this out of the portable JSON schema; imported views still apply
    // their explicitly saved display settings.
    Object.defineProperty(config, '_pointOverrides', {
      value: { size: pointSizeEdited, opacity: pointOpacityEdited }
    });
    var focusFrom = {};
    panels.forEach(function (p) {
      if (p.spaceId && p.focusFrom) focusFrom[p.spaceId] = p.focusFrom;
    });
    Object.defineProperty(config, '_focusFrom', { value: focusFrom });
    return config;
  }
  function workspacePointOverrides(config) {
    return config._pointOverrides || { size: true, opacity: true };
  }
  function exportWorkspace() {
    if (!D) throw new Error('Load a data set before saving a linked view.');
    var active = activeSpatial();
    var focusSpace = null;
    panels.forEach(function (panel) {
      if (panel.key === focusPanel) focusSpace = panel.spaceId;
    });
    return {
      schema: 'cerebronexus-linked-view',
      // Version 2: background offsets and flips are read in the image's own
      // unrotated frame (backgrounds.corners); version 1 is converted on load.
      version: 2,
      created_at: new Date().toISOString().replace(/\.\d{3}Z$/, 'Z'),
      dataset: {
        cell_count: D.n,
        cell_fingerprint: configFingerprint()
      },
      selection: {
        cells: selectedCellIds(),
        indices: selectedCellIndices(),
        source: selectionSource || null,
        geometry: savedGeometry()
      },
      view: {
        projections: selectedProjections.slice(),
        spatial_sections: selectedSpatial.slice(),
        active_spatial: active && active._sampleName || null,
        split_by: linkedSplitBy || null,
        colour: {
          mode: colorBy,
          genes: (colorBy === GENE_MODE || colorBy === GENE_PANELS_MODE)
            ? selectedGenes('coordviews_gene') : [],
          gene: colorBy === GENE_MODE
            ? ((D.gene && D.gene.gene) || selectedGene('coordviews_gene')) : null,
          rgb_genes: colorBy === RGB_MODE
            ? ['r', 'g', 'b'].map(function (channel) {
              return selectedGene('coordviews_gene_' + channel);
            }) : [],
          clip: colorClip
        },
        filters: namedFilters(),
        hidden_levels: savedHiddenLevels(),
        display: {
          point_size: ps,
          point_opacity: pointOpacity,
          percentage_cells: pctShow,
          group_labels: labelsOn,
          cell_borders: bordersOn,
          background_images: linkedBackgroundsOn,
          selection_mode: selectMode === 'box' ? 'box' : 'lasso',
          clone_layout: CLONE_MODE,
          keep_square: keepPlotsSquare
        },
        focus_space: focusSpace,
        lenses: savedLenses(),
        spatial_backgrounds: savedBackgrounds(),
        trekker: {
          dissolve_percentage: dissolvePct,
          evidence: evidenceOn,
          niche_radius: nicheRadius
        }
      }
    };
  }

  function configError(message) {
    throw new Error(message);
  }

  function finiteNumber(value, fallback, min, max) {
    value = Number(value);
    if (!isFinite(value)) return fallback;
    return Math.max(min, Math.min(max, value));
  }

  function savedAlignmentState(saved) {
    var alignment = saved.alignment;
    return {
      show: alignment.show !== false,
      opacity: finiteNumber(saved.opacity, .6, 0, 1),
      offsetX: finiteNumber(alignment.offset_x, 0, -1e9, 1e9),
      offsetY: finiteNumber(alignment.offset_y, 0, -1e9, 1e9),
      scaleX: finiteNumber(alignment.scale_x, 1, .000001, 1e6),
      scaleY: finiteNumber(alignment.scale_y, 1, .000001, 1e6),
      rotate: finiteNumber(alignment.rotation, 0, -1e6, 1e6),
      flipX: !!alignment.flip_x,
      flipY: !!alignment.flip_y,
      lock: alignment.lock_aspect !== false
    };
  }

  // A version-1 file kept its background alignments in the old geometry.
  // Convert each one so the image lands where it was saved, and refuse the
  // file rather than restore a background that no longer matches its cells.
  function legacyBackgroundStates(config, samples) {
    var states = {};
    if (config.version !== 1) return states;
    (config.view.spatial_backgrounds || []).forEach(function (saved) {
      if (!saved.alignment || saved.mode === 'none') return;
      var sample = samples.filter(function (s) { return s.name === saved.section; })[0];
      var images = (sample && sample.images) || [];
      if (!images.length) return;
      var wanted = saved.image_id || images[0].id;
      var image = images.filter(function (img) { return img.id === wanted; })[0] || images[0];
      var state = backgrounds.legacyState(image, savedAlignmentState(saved));
      if (!state) {
        configError('The background of ' + saved.section + ' was saved with an ' +
          'uneven scale at an angle that this version cannot redraw. Save the view again.');
      }
      states[saved.section] = state;
    });
    return states;
  }

  function validateWorkspace(config) {
    if (!D) configError('Load a data set before opening a linked view.');
    if (!config || !config.dataset ||
        config.dataset.cell_fingerprint !== configFingerprint()) {
      configError('This linked view belongs to a different cell population.');
    }
    var view = config.view;
    var availableProjections = D.projections ? Object.keys(D.projections) : [];
    if (view.projections.some(function (name) {
      return availableProjections.indexOf(name) < 0;
    })) configError('The file uses a projection that is unavailable here.');

    var samples = spatialSamples();
    var availableSpatial = samples.map(function (sample) { return sample.name; });
    if (view.spatial_sections.some(function (name) {
      return availableSpatial.indexOf(name) < 0;
    })) configError('The file uses a Spatial section that is unavailable here.');

    var mode = view.colour.mode;
    if (!(catOf(mode) || fieldForMode(mode) || mode === GENE_MODE ||
      mode === GENE_PANELS_MODE || mode === RGB_MODE)) {
      configError('The file uses a colour mode that is unavailable here.');
    }
    Object.keys(view.filters).forEach(function (name) {
      if (!D.groups || !D.groups[name]) configError('The file contains an invalid filter.');
    });

    var baseSpaces = baseOrderedSpaces(view.projections, view.spatial_sections);
    var spaces = new Set(baseSpaces);
    if (mode === GENE_PANELS_MODE) {
      var maxGenes = Math.max(1, Math.floor(12 / Math.max(1, baseSpaces.length)));
      view.colour.genes.slice(0, maxGenes).forEach(function (_gene, geneIndex) {
        baseSpaces.forEach(function (spaceId) {
          spaces.add(window.CBViewState.genePanelSpaceId(geneIndex, spaceId));
        });
      });
    }
    // A Split by panel is a virtual space of its embedding (id::split:slot).
    if (view.lenses.some(function (lens) {
      return !spaces.has(String(lens.space).replace(/::split:(ref|all|\d+)$/, ''));
    })) {
      configError('The file contains an invalid view lens.');
    }

    // Exports and the server's import answer both carry the row indices.
    var indices = Array.isArray(config.selection.indices)
      ? config.selection.indices.map(Number) : null;
    if (!indices || indices.some(function (index) {
      return !Number.isInteger(index) || index < 0 || index >= D.n;
    })) configError('The file selects cells that are unavailable here.');
    return { indices: indices, legacy: legacyBackgroundStates(config, samples) };
  }

  function restoreWorkspace(config) {
    var validated = validateWorkspace(config);
    var view = config.view || {}, selection = config.selection || {};
    var restoredSelection = new Set(validated.indices);

    setSelectedProjections(view.projections);
    setSelectedSpatial(view.spatial_sections);
    var splitPicker = $('cv-pick-split');
    if (splitPicker && splitPicker.selectize) {
      splitPicker.selectize.setValue(view.split_by || LINKED_SPLIT_NONE, true);
    }
    linkedSplitBy = view.split_by || '';
    if (linkedSplitBy) setLinkedSplit(linkedSplitBy);
    (view.spatial_backgrounds || []).forEach(function (saved) {
      var space = spaceById[spatialId(saved.section)];
      if (!space) return;
      var images = spatialImages(space);
      space._customImageId = saved.mode === 'none'
        ? IMG_NONE
        : (saved.image_id || ((images[0] && images[0].id) || IMG_NONE));
      imgChoice[backgroundStateKey(space)] = space._customImageId;
      if (saved.alignment) {
        var image = currentImage(space), key = imgKey(space, image);
        if (key) {
          imgStates[key] = validated.legacy[saved.section] || savedAlignmentState(saved);
        }
      }
      loadSpaceImage(space);
    });
    if (view.active_spatial) {
      activeSpatialId = spatialId(view.active_spatial);
      activateSpatial(activeSpatialId);
    }

    var colourState = view.colour, colour = colourState.mode;
    colorClip = Number(colourState.clip);
    var clipEl = $('cv-clip'); if (clipEl) clipEl.value = String(colorClip);
    if ((colour === GENE_MODE || colour === GENE_PANELS_MODE) &&
      Array.isArray(colourState.genes) && colourState.genes.length) {
      setColorBy(colour);
      var genePicker = $('coordviews_gene');
      if (genePicker && genePicker.selectize) {
        colourState.genes.forEach(function (gene) {
          genePicker.selectize.addOption({ value: gene, label: gene });
        });
        genePicker.selectize.setValue(colourState.genes, false);
      }
    } else if (colour === GENE_MODE && colourState.gene) {
      colourByGene(colourState.gene);
    } else {
      setColorBy(colour);
      var colourEl = $('cv-pick-color');
      if (colourEl) {
        if (colourEl.selectize) colourEl.selectize.setValue(colour, true);
        else colourEl.value = colour;
      }
    }
    if (colour === RGB_MODE) {
      ['r', 'g', 'b'].forEach(function (channel, index) {
        var gene = colourState.rgb_genes[index], el = $('coordviews_gene_' + channel);
        if (el && el.selectize) {
          if (gene) el.selectize.addOption({ value: gene, label: gene });
          el.selectize.setValue(gene, false);
        } else if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
          Shiny.setInputValue('coordviews_gene_' + channel, gene);
        }
      });
    }

    groupFilter = {};
    Object.keys(view.filters || {}).forEach(function (name) {
      var group = D.groups && D.groups[name], levels = view.filters[name];
      var allowed = new Set();
      levels.forEach(function (level) {
        var index = group.levels.indexOf(level);
        allowed.add(index);
      });
      if (allowed.size < group.levels.length) {
        groupFilter[name] = allowed;
        requestDeferredGroup(name);
      }
    });
    hidden = new Set();
    var activeGroup = catOf(colorBy);
    var hiddenState = Array.isArray(view.hidden_levels)
      ? view.hidden_levels.filter(function (item) { return item.group === colorBy; })[0]
      : null;
    if (activeGroup && hiddenState) {
      hiddenState.levels.forEach(function (level) {
        var index = activeGroup.levels.indexOf(level);
        if (index >= 0) hidden.add(index);
      });
    }

    var display = view.display || {};
    ps = finiteNumber(display.point_size, ps, 0, 20);
    pointOpacity = finiteNumber(display.point_opacity, pointOpacity, 0, 1);
    pctShow = finiteNumber(display.percentage_cells, pctShow, 5, 100);
    pctEdited = isFinite(Number(display.percentage_cells)) &&
      Number(display.percentage_cells) < 100;
    psSeeded = true;
    var overrides = workspacePointOverrides(config);
    pointSizeEdited = overrides.size;
    pointOpacityEdited = overrides.opacity;
    labelsOn = display.group_labels === true;
    bordersOn = !!display.cell_borders;
    // The pictures are the Background images field's: a workspace saved with
    // them hidden (the old switch) shows them again.
    linkedBackgroundsOn = true;
    syncLinkedBackgroundsDefault(false);
    keepPlotsSquare = !!display.keep_square;
    selectMode = display.selection_mode;
    applyCloneLayout(display.clone_layout);
    setSegOn(display.clone_layout);
    dissolvePct = finiteNumber(view.trekker && view.trekker.dissolve_percentage, dissolvePct, 0, 100);
    evidenceOn = !!(view.trekker && view.trekker.evidence);
    nicheRadius = finiteNumber(view.trekker && view.trekker.niche_radius, nicheRadius, 1, 100000);
    rebuildPctMask(); rebuildDissolve();

    [['cv-ps', ps], ['cv-opacity', pointOpacity], ['cv-pct', pctShow],
      ['cv-dissolve', dissolvePct], ['cv-niche', nicheRadius]].forEach(function (item) {
      setLinkedSliderValue(item[0], item[1]);
    });
    var labelsEl = $('cv-labels'); if (labelsEl) labelsEl.checked = labelsOn;
    var bordersEl = $('cv-borders'); if (bordersEl) bordersEl.checked = bordersOn;
    var squareEl = $('cv-square-plots'); if (squareEl) squareEl.checked = keepPlotsSquare;
    var evidenceEl = $('cv-evidence'); if (evidenceEl) evidenceEl.checked = evidenceOn;

    view.lenses.forEach(function (saved) {
      panels.forEach(function (panel) {
        if (panel.spaceId !== saved.space) return;
        var viewport = saved.viewport;
        panel.view = viewport.cx === 0.5 && viewport.cy === 0.5 &&
          viewport.span === 1 ? null : clampView(panel, viewport);
        panel.rot = saved.rotation && isFinite(saved.rotation.rx) &&
          isFinite(saved.rotation.ry)
          ? { rx: Number(saved.rotation.rx), ry: Number(saved.rotation.ry) } : null;
        project(panel);
      });
    });

    clearLassos();
    var geometry = selection.geometry;
    if (geometry && Array.isArray(geometry.polygon)) {
      panels.some(function (panel) {
        if (panel.spaceId !== geometry.space) return false;
        panel.lassoData = geometry.polygon.map(function (point) {
          return [Number(point[0]), Number(point[1])];
        });
        return true;
      });
    }

    focusPanel = null;
    if (view.focus_space) {
      panels.some(function (panel) {
        if (panel.spaceId !== view.focus_space) return false;
        setFocusPanel(panel.key);
        return true;
      });
    }
    renderGroupFilters(); renderLegend(); syncModeButtons();
    _layoutKey = null; resizeAll();
    setSelection(
      restoredSelection,
      geometry && geometry.space
        ? { spaceId: geometry.space }
        : (selection.source || 'Saved view')
    );
    return { selected_cells: restoredSelection.size };
  }

  // What each shown panel draws with: its point size and opacity and how many
  // cells it shows, so a check can see that a setting reaches every panel.
  function panelAppearance() {
    if (!D) return [];
    return panels.filter(function (p) {
      return p.spaceId && p.pane && !p.pane.classList.contains('cv-hidden');
    }).map(function (p) {
      var space = spaceById[p.spaceId];
      return {
        panel: space ? (space._gridSection != null ? space._gridSection : space.label) : p.spaceId,
        pointSize: pointSizeOf(p),
        pointOpacity: pointOpacityOf(p),
        shown: shownState(p).count
      };
    });
  }
  function workspaceSummary() {
    var ownsWorkspace = !singleActive && D && D === linkedBundle && datasetMessageFresh(D);
    var primaryPanel = ownsWorkspace && panels.filter(function (panel) {
      return panel.spaceId && Number(panel.canvas.dataset.pointCount) === D.n;
    })[0];
    // Without stored fingerprints this hashes every cell ID: compute it once.
    var fingerprint = configFingerprint();
    var rendered = !!(D && fingerprint && primaryPanel);
    var complete = !!(rendered && !D.progressive);
    var gpuUploadMs = 0;
    var gpuPositionUploads = 0;
    panels.forEach(function (panel) {
      var stats = panel.gpu && panel.gpu.stats ? panel.gpu.stats() : null;
      if (stats) {
        gpuUploadMs += Number(stats.uploadSubmitMs) || 0;
        gpuPositionUploads += Number(stats.positionUploads) || 0;
      }
    });
    return {
      primaryReady: rendered,
      ready: complete,
      complete: complete,
      datasetFingerprint: D ? fingerprint : null,
      renderedPointCount: primaryPanel && D ? Number(D.n) : 0,
      selectedCells: sel ? sel.size : 0,
      selectedCellBarcodes: selectedCellIds(),
      colourMode: colorBy,
      panels: ownsWorkspace ? panelAppearance() : [],
      projections: selectedProjections.slice(),
      spatialSections: selectedSpatial.slice(),
      activeSpatial: D && activeSpatial() ? activeSpatial()._sampleName || null : null,
      transport: Object.assign({
        gpuUploadMs: gpuUploadMs,
        gpuPositionUploads: gpuPositionUploads
      }, transportMetrics)
    };
  }

  function applyWorkspace(config, colourData, selectionIndices) {
    if (Array.isArray(selectionIndices)) {
      config.selection.indices = selectionIndices;
    }
    if (D && colourData && colourData.mode === GENE_MODE) {
      D.gene = {
        gene: colourData.gene,
        v: colourData.v,
        max: colourData.max
      };
    } else if (D && colourData && colourData.mode === RGB_MODE) {
      D.rgb = {
        r: colourData.r,
        g: colourData.g,
        b: colourData.b,
        genes: colourData.genes
      };
    } else if (D && colourData && colourData.mode === GENE_PANELS_MODE) {
      D.genePanelMax = Number(colourData.max) || 1;
      D.genePanels = colourData.genes.map(function (gene, index) {
        return { gene: gene, v: colourData.values[index] || [] };
      });
    }
    var result = restoreWorkspace(config);
    return { selectedCells: result.selected_cells };
  }

  function requestedModalities() {
    var available = D && Array.isArray(D.available_modalities)
      ? D.available_modalities.filter(function (name) {
        return typeof name === 'string' && name.length;
      }) : [];
    return available.length ? available : ['all'];
  }

  var linkedReadyPaintToken = 0;

  function setLinkedPresentationReady(ready) {
    var root = document.querySelector('.linked-views-page');
    if (root) root.classList.toggle('cv-workspace-pending', !ready);
  }

  function linkedWorkspacePainted() {
    var meta = $('cv-meta');
    if (!meta || meta.offsetParent === null || !D) return false;
    return panels.some(function (panel) {
      if (!panel.spaceId ||
          Number(panel.canvas.dataset.pointCount) !== D.n) return false;
      var rect = panel.canvas.getBoundingClientRect();
      return rect.width > 0 && rect.height > 0 &&
        panel.canvas.width > 0 && panel.canvas.height > 0;
    });
  }

  function dispatchWorkspaceReady(summary, painted, eventKind) {
    window.dispatchEvent(new CustomEvent('cerebro:linkedviews-ready', {
      detail: {
        page: 'coordinated_views',
        dataset_context: D && D.dataset_context,
        primaryReady: summary.primaryReady,
        ready: summary.ready,
        painted: !!painted,
        complete: summary.complete,
        selectedCells: summary.selectedCells,
        datasetFingerprint: summary.datasetFingerprint,
        renderedPointCount: summary.renderedPointCount,
        projections: summary.projections.slice(),
        spatialSections: summary.spatialSections.slice(),
        eventKind: eventKind || 'primary'
      }
    }));
    if (summary.primaryReady) requestSupplement(false);
  }

  // Asks the server for the rest of a progressive workspace, once per bundle:
  // when its primary frame is drawn, or before (`early`, onBinaryData()).
  // TRUE when it is asked now or was before.
  function requestSupplement(early) {
    if (!D || !D.progressive || typeof Shiny === 'undefined' ||
        !Shiny.setInputValue) return false;
    var fingerprint = configFingerprint();
    if (early && !fingerprint) return false;
    var key = String(D.dataset_id || '') + '\u0000' + fingerprint +
      '\u0000' + String(D.progressive_token || '');
    if (progressiveRequestedKey !== key) {
      progressiveRequestedKey = key;
      Shiny.setInputValue('coordviews_primary_ready', {
        dataset_context: D.dataset_context,
        dataset_id: D.dataset_id,
        dataset_fingerprint: fingerprint,
        progressive_token: D.progressive_token,
        modalities: requestedModalities(),
        nonce: Date.now()
      }, { priority: 'event' });
    }
    return true;
  }

  function reportWorkspaceReady(eventKind) {
    var summary = workspaceSummary();
    // Primary UMAP delivery starts the supplement request, but is not yet the
    // linked layout. Keep its pixels concealed without interrupting rendering.
    if (!summary.complete) setLinkedPresentationReady(false);
    var token = ++linkedReadyPaintToken;
    if (!summary.primaryReady) {
      dispatchWorkspaceReady(summary, false, eventKind);
      return;
    }
    var paintedData = D;
    var paintedFingerprint = summary.datasetFingerprint;
    // Two animation frames guarantee that the synchronous Canvas/WebGL draw
    // has crossed a browser paint boundary before the shell fades its loader.
    requestAnimationFrame(function () {
      requestAnimationFrame(function () {
        if (token !== linkedReadyPaintToken || D !== paintedData) return;
        var settled = workspaceSummary();
        if (settled.datasetFingerprint !== paintedFingerprint) return;
        setLinkedPresentationReady(settled.complete);
        dispatchWorkspaceReady(settled, linkedWorkspacePainted(), eventKind);
      });
    });
  }

  // Selects the cells with these IDs (selection-actions.js carries a
  // selection here from another page). Linked views holds cell names only
  // when a frame brought them; otherwise they come from the selection spec's
  // canonical cell names, the rows its selection table reads. False while
  // Linked views is not the open, loaded workspace or the names are not yet
  // to be had (the caller asks again).
  function selectLinkedCells(ids, source) {
    if (!D || singleActive || !Array.isArray(ids)) return false;
    var wanted = new Set(ids.map(String));
    function pick(names) {
      if (singleActive) return;
      var picked = new Set();
      for (var i = 0; i < names.length; i++) {
        if (wanted.has(String(names[i]))) picked.add(i);
      }
      setSelection(picked, source || 'Another page');
    }
    if (Array.isArray(D.cells) && D.cells.length === D.n) {
      pick(D.cells);
      return true;
    }
    var spec = selectionSpec;
    if (spec && spec.cell_names && sameDatasetContext(spec.dataset_context, D.dataset_context)) {
      fetchCellNames(spec.cell_names, linkedBundleResourceIdentity(D))
        .then(function (loaded) { pick(loaded.names); })
        .catch(function () {});
      return true;
    }
    // No names in the browser: the server turns them into rows
    // ('cerebro_linked_select_rows' below).
    if (typeof Shiny === 'undefined' || !Shiny.setInputValue) return false;
    Shiny.setInputValue('coordviews_select_cells_request', {
      cells: ids.map(String), source: source || 'Another page',
      dataset_context: D.dataset_context, nonce: Date.now()
    }, { priority: 'event' });
    return true;
  }
  function receiveLinkedSelectRows(message) {
    if (!message || !D || singleActive || !Array.isArray(message.rows) ||
        !sameDatasetContext(message.dataset_context, D.dataset_context)) return;
    var picked = new Set();
    message.rows.forEach(function (row) {
      row = Number(row);
      if (row >= 0 && row < D.n) picked.add(row);
    });
    setSelection(picked, message.source || 'Another page');
  }

  window.cerebroLinkedViewsState = Object.freeze({
    ready: function () { return workspaceSummary().ready; },
    selectCells: selectLinkedCells,
    capture: exportWorkspace,
    apply: applyWorkspace,
    summary: workspaceSummary,
    downloadPNG: downloadWorkspacePNG
  });

  window.cerebroCellViews = Object.freeze({
    scalePointSizes: function (id, factor) {
      factor = Number(factor);
      if (!id || !(factor > 0)) return false;
      singlePointScale[id] = factor;
      if (D && singleActive === id) drawAll();
      return true;
    },
    summary: singleSummary,
    captureState: captureSingleState,
    applyState: applySingleState,
    downloadPNG: downloadSinglePNG,
    attachDatasetIdentity: attachSingleDatasetIdentity
  });

  // ---- boot ----------------------------------------------------------------
  // All controls are client-owned (cv- ids), so no shiny:inputchanged is needed.
  // The only server touchpoints: receive the bundle, and signal readiness once
  // the session is actually connected (setInputValue is not callable before).
  var booted = false;
  function boot() {
    if (booted) return true;
    if (typeof Shiny === 'undefined' || !Shiny.addCustomMessageHandler) return false;
    booted = true;
    // Restored controls programmatically fire input/change; those events are
    // not trusted, so they must not cancel the one render they are waiting for.
    // A dialog opened from elsewhere (the share dialog) is not inside the page
    // and must not cancel it either.
    ['pointerdown', 'click', 'wheel', 'keydown', 'input', 'change'].forEach(function (type) {
      document.addEventListener(type, function (event) {
        if (!event.isTrusted || !singleActive) return;
        var host = singleHost(singleActive);
        var pane = host && host.closest && host.closest('.tab-pane');
        if (pane && pane.contains(event.target)) dropPendingSingleState(singleActive);
      }, true);
    });
    var tooltipControl = $('hover_info_in_projections_checkbox');
    if (tooltipControl) cellTooltipsOn = tooltipControl.checked;
    Shiny.addCustomMessageHandler('cerebro_linked_select_rows', receiveLinkedSelectRows);
    Shiny.addCustomMessageHandler('cerebro_cell_tooltips', function (message) {
      if (message) setCellTooltips(!!message.enabled);
    });
    document.addEventListener('change', function (event) {
      if (event.target.id === 'hover_info_in_projections_checkbox') setCellTooltips(event.target.checked);
    });
    Shiny.addCustomMessageHandler('cerebro_scatter_defaults', function (message) {
      if (!message || !sameDatasetContext(message.dataset_context, currentDatasetContext())) return;
      // While a slider is dragged, the server echoes each step it was sent,
      // late. Applying an echo set the dragged slider and the drawing back to
      // an older step mid-drag; this page already holds the latest values.
      if ((sliderHeld || Date.now() - lastScatterEdit < 1500) &&
          sameDatasetContext(message.dataset_context, lastScatterEditContext)) return;
      sharedScatter = message;
      Object.keys(scatterControlFields).forEach(function (id) {
        setLinkedSliderValue(id, message.values[scatterControlFields[id]]);
      });
      // The echo of an edit this page already drew changes nothing on screen.
      var drawn = [ps, pointOpacity, pctShow];
      syncSharedScatter();
      if (drawn[0] === ps && drawn[1] === pointOpacity && drawn[2] === pctShow) return;
      if (D && (!singleActive || singleClientPercentage())) { applyActiveChange(); }
      else if (D && singleActive !== 'spatial_projection') { drawAll(); }
    });
    // Input bindings also emit on mount and on server updates. Accept ordinary
    // slider changes only after pointer/keyboard interaction with that control.
    function markScatterInteraction(event) {
      var container = event.target && event.target.closest &&
        event.target.closest('.shiny-input-container');
      var control = container && container.querySelector('input');
      if (control && (scatterControlFields[control.id] || spatialPointFields[control.id])) {
        scatterUserEdit = { id: control.id, context: currentDatasetContext(), time: Date.now() };
      }
    }
    document.addEventListener('pointerdown', markScatterInteraction, true);
    document.addEventListener('keydown', markScatterInteraction, true);
    // Point size and opacity draw as the slider moves, as on Linked views. R
    // only stores the value; its echo then matches what is drawn.
    window.jQuery(document).on('change.cerebroScatter', 'input', function (event) {
      var el = event.target, edit = scatterUserEdit, spatial = !!spatialPointFields[el.id];
      var field = spatialPointFields[el.id] || scatterControlFields[el.id], value = Number(el.value);
      if (!edit || edit.id !== el.id || el._cvSyncing || Date.now() - edit.time > 30000 ||
          el.id.indexOf('cv-') === 0 || !D || !singleActive || !isFinite(value) ||
          spatial !== (singleActive === 'spatial_projection') ||
          !sharedScatterControl(el.id)) return;
      if (field === 'point_size') {
        ps = Math.max(1, Math.min(20, value)); pointSizeEdited = true;
      } else if (field === 'point_opacity') {
        pointOpacity = Math.max(0, Math.min(1, value)); pointOpacityEdited = true;
      } else if (field === 'percentage_cells_to_show' && singleClientPercentage()) {
        pctShow = Math.max(10, Math.min(100, value)); applyPctSoon();
        return;
      } else return;
      drawAllSoon();
    });
    // Display toggles of the single views patch the drawn view at once; R's
    // cell_view_appearance patch then carries the values already drawn.
    var toggleFields = {
      group_labels: 'group_labels', point_border: 'draw_border',
      keep_square: 'keep_square', plotting_order: 'paint_order'
    };
    document.addEventListener('change', function (event) {
      var el = event.target, match = el && el.type === 'checkbox' &&
        /^(overview_projection|expression_projection|trajectory_projection|spatial_projection|ir_clonalUMAP)_(group_labels|point_border|keep_square|plotting_order)$/.exec(el.id);
      var id = match && (match[1] === 'ir_clonalUMAP' ? 'ir_clonalUMAP_projection' : match[1]);
      var view = id && singleActive === id && singleView(id);
      // Grouped clonal panels never draw group labels (R sends false).
      if (!view || (match[2] === 'group_labels' && view.data && view.data.panels &&
          id === 'ir_clonalUMAP_projection')) return;
      var values = {};
      values[toggleFields[match[2]]] = match[2] === 'plotting_order'
        ? (el.checked ? 'highest' : 'natural') : el.checked;
      applySingleAppearance({ id: id, dataset_context: view.dataset_context, values: values,
        dataset_fingerprint: (view.datasetIdentity || {}).cell_fingerprint });
    });
    wireSectionGrid();
    window.jQuery(document).on('shiny:inputchanged.cerebroScatter', function (event) {
      var edit = scatterUserEdit, field = scatterControlFields[event.name];
      if (!edit || !field || event.name.indexOf('cv-') === 0 || edit.id !== event.name ||
          Date.now() - edit.time > 30000 || !sameDatasetContext(edit.context, currentDatasetContext()) ||
          (event.el && event.el._cvSyncing) || !sharedScatterControl(event.name)) return;
      var values = sharedScatterValues();
      if (values && Number(event.value) === values[field]) return;
      publishScatterEdit(field, Number(event.value));
    });
    // Newly rendered hidden drawers receive the latest values without causing
    // a second user edit or replacing their DOM on every slider movement.
    window.jQuery(document).on('shiny:bound.cerebroScatter', function (event) {
      var values = sharedScatterValues(), field = scatterControlFields[event.target.id];
      if (values && field) setLinkedSliderValue(event.target.id, values[field]);
    });
    Shiny.addCustomMessageHandler('cerebro_gpu_acceleration', function (message) {
      if (message) setGpuAcceleration(message.enabled);
    });
    document.addEventListener('change', function (event) {
      if (event.target && event.target.id === 'webgl_checkbox') {
        setGpuAcceleration(event.target.checked);
      }
    });
    var gpuPreference = document.getElementById('webgl_checkbox');
    if (gpuPreference) setGpuAcceleration(gpuPreference.checked);
    Shiny.addCustomMessageHandler('coordviews_data', onData);
    Shiny.addCustomMessageHandler('coordviews_binary', onBinaryData);
    Shiny.addCustomMessageHandler('coordviews_attribute', onBinaryAttribute);
    Shiny.addCustomMessageHandler('coordviews_supplement', onBinarySupplement);
    Shiny.addCustomMessageHandler('coordviews_clone_details', function (message) {
      if (!D || !D.clone || !message || !datasetMessageFresh(message) ||
          message.dataset_fingerprint !== configFingerprint() ||
          !Array.isArray(message.ids) || !Array.isArray(message.labels)) return;
      if (!Array.isArray(D.clone.label)) D.clone.label = [];
      if (!Array.isArray(D.clone.n_cdr3)) D.clone.n_cdr3 = [];
      message.ids.forEach(function (raw, index) {
        var id = Number(raw);
        if (!Number.isInteger(id) || id < 0 || id >= D.clone.n_clones) return;
        D.clone.label[id] = message.labels[index];
        D.clone.n_cdr3[id] = Number(message.n_cdr3[index]) || 1;
        pendingCloneDetails.delete(id);
      });
      renderReadout();
      if (cardOpen()) renderCard();
    });
    Shiny.addCustomMessageHandler('coordviews_asset', function (message) {
      if (!D || !message || !datasetMessageFresh(message) ||
          message.dataset_fingerprint !== configFingerprint() ||
          !message.key || !message.uri) return;
      var cacheKey = deferredAssetCacheKey(message.key);
      pendingAssets.delete(cacheKey);
      assetCache[cacheKey] = message.uri;
      applyDeferredAsset(message.key, message.uri);
    });
    Shiny.addCustomMessageHandler('cell_view_binary', onSingleBinary);
    Shiny.addCustomMessageHandler('cell_view_recolor_binary', function(buffer) {
      recolorSingle(window.CBViewWire.unpack(buffer));
    });
    Shiny.addCustomMessageHandler('cell_view_aux_binary', onSingleAuxBinary);
    Shiny.addCustomMessageHandler('cell_view_grid_rows', onGridRows);
    Shiny.addCustomMessageHandler(
      'cell_view_resource_catalog',
      function (message) {
        if (!datasetMessageFresh(message) || !Array.isArray(message.resources)) return;
        if (typeof message.default_resource_name === 'string' &&
            message.default_resource_name) {
          singleDefaultResourceNames.set(
            message.id, message.default_resource_name
          );
        } else {
          singleDefaultResourceNames.delete(message.id);
        }
        message.resources.forEach(function (resource) {
          registerSingleGeometryResource({
            id: message.id,
            resource: resource,
            dataset_identity: message.dataset_identity
          });
        });
        (message.category_resources || []).forEach(function (resource) {
          registerSingleCategoryResource({
            id: message.id,
            resource: resource,
            dataset_identity: message.dataset_identity
          });
        });
        // The first click can precede this catalog because both the dynamic
        // controls and their resource descriptors arrive in the same Shiny
        // flush. Retry as soon as the catalog is registered so the immutable
        // geometry download overlaps the remaining server preparation.
        if (singleRequests.has(singleRequestKey(message.id, message.dataset_context))) {
          prefetchRegisteredSingleResource(message.id);
          prefetchRegisteredSingleCategory(message.id);
        }
      }
    );
    Shiny.addCustomMessageHandler('coordviews_colors', function (patch) {
      if (!datasetMessageFresh(patch)) return;
      if (!applyColorPatch(patch)) pendingColorPatch = patch;
    });
    Shiny.addCustomMessageHandler('cerebro_background_preset_code', showPresetCode);
    Shiny.addCustomMessageHandler('spatial_section_preview', receiveSectionPreview);
    Shiny.addCustomMessageHandler('expression_gene_preview', receiveGenePreview);
    Shiny.addCustomMessageHandler('spatial_gene_preview', receiveGenePreview);
    Shiny.addCustomMessageHandler('spatial_background_preview', receiveBackgroundPreview);
    // Overlay data (region outlines) for the drawn frame: replaced in place,
    // without touching the frame's cells or their GPU data.
    Shiny.addCustomMessageHandler('cell_view_extra', function (message) {
      if (!message || !message.id || !message.extra || !datasetMessageFresh(message)) return;
      var view = singleView(message.id, message.dataset_context);
      var identity = view && view.datasetIdentity || {};
      if (!view || String(identity.cell_fingerprint || '') !==
          String(message.dataset_fingerprint || '')) return;
      view.extra = Object.assign({}, view.extra || {}, message.extra);
      if (singleActive !== message.id || !('group_hulls' in message.extra)) return;
      var hulls = singleHulls(view.extra);
      panels.forEach(function (p) {
        var space = p.spaceId && spaceById[p.spaceId];
        if (!space) return;
        if (hulls.length) space.hulls = hulls; else delete space.hulls;
        p.cloneBase = null;
      });
      drawAll();
    });
    Shiny.addCustomMessageHandler('cell_view_filters', updateSingleClientFilters);
    Shiny.addCustomMessageHandler('cell_view_selection_spec', receiveSelectionSpec);
    Shiny.addCustomMessageHandler('cell_view_column', receiveClientColumn);
    Shiny.addCustomMessageHandler('trajectory_table_resource', receiveTrajectoryTable);
    Shiny.addCustomMessageHandler('cell_view_appearance', applySingleAppearance);
    function applySingleAppearance(message) {
      if (!message || !message.id || !message.values || !datasetMessageFresh(message)) return;
      var view = singleView(message.id, message.dataset_context);
      var identity = view && view.datasetIdentity || {};
      if (!view || String(identity.cell_fingerprint || '') !==
          String(message.dataset_fingerprint || '')) return;
      view.meta = view.meta || {};
      view.meta.appearance = Object.assign(
        {},
        view.meta.appearance || {},
        message.values
      );
      view.appearanceOverrides = Object.assign({}, view.appearanceOverrides || {}, message.values);
      ['point_size', 'point_opacity'].forEach(function (key) {
        if (Number.isFinite(message.values[key])) {
          view.data[key] = message.values[key];
          view.pointAppearance = view.pointAppearance || {};
          view.pointAppearance[key] = message.values[key];
        }
      });
      // "Highest expression on top" reorders the expression fields drawn.
      var reordered = false;
      if (Object.prototype.hasOwnProperty.call(message.values, 'paint_order')) {
        view.data.paint_order = message.values.paint_order;
        if (singleActive === message.id && D && D.fields) {
          var highest = message.values.paint_order === 'highest';
          Object.keys(D.fields).forEach(function (name) {
            var field = D.fields[name];
            if (field && field.followsPaintOrder && field.paintOrder !== highest) {
              field.paintOrder = highest; reordered = true;
            }
          });
        }
      }
      if (singleActive !== message.id) return;
      if (reordered) drawAll();
      var drawn = [ps, pointOpacity, labelsOn, bordersOn, pictureOutlineOn, keepPlotsSquare].join('|');
      if (Number.isFinite(message.values.point_size)) {
        ps = Math.max(1, Math.min(20, message.values.point_size)); pointSizeEdited = true;
      }
      if (Number.isFinite(message.values.point_opacity)) {
        pointOpacity = Math.max(0, Math.min(1, message.values.point_opacity)); pointOpacityEdited = true;
      }
      if (Object.prototype.hasOwnProperty.call(message.values, 'group_labels')) {
        labelsOn = message.values.group_labels === true;
      }
      if (Object.prototype.hasOwnProperty.call(message.values, 'draw_border')) {
        bordersOn = !!message.values.draw_border;
      }
      if (Object.prototype.hasOwnProperty.call(message.values, 'picture_outline')) {
        pictureOutlineOn = message.values.picture_outline !== false;
      }
      if (Object.prototype.hasOwnProperty.call(message.values, 'keep_square')) {
        keepPlotsSquare = !!message.values.keep_square;
      }
      // Controls binding with the values already drawn change nothing: lay
      // out only if the panels' size changed meanwhile.
      if ([ps, pointOpacity, labelsOn, bordersOn, pictureOutlineOn, keepPlotsSquare].join('|') === drawn) {
        resizeAll(true);
      } else {
        // A layout change draws in resizeAll(); draw here only when it did not.
        var resized = Object.prototype.hasOwnProperty.call(message.values, 'keep_square') &&
          flipLayout(function () { return resizeAll(); });
        if (!resized) drawAll();
      }
      window.dispatchEvent(new CustomEvent('cerebro:view-appearance', { detail: {
        id: message.id, values: message.values, dataset_context: message.dataset_context
      } }));
    }

    // Single-gene expression vector (0-255) for the current gene.
    // A reply is only for the gene still being asked about. Two things used to
    // go wrong here. Between asking and answering the picker already showed the
    // new gene while the points and the colourbar still showed the OLD one --
    // the workspace naming one gene and drawing another. And a reply with
    // ok = FALSE was dropped on the floor, so a gene the server could not
    // provide left the previous one's colours on screen under its name, with
    // nothing to say the request had failed.
    Shiny.addCustomMessageHandler('coordviews_geneval', function (m) {
      if (!D || !m || !datasetMessageFresh(m) ||
          !sameDatasetContext(m.dataset_context, D.dataset_context)) return;
      if (m.ok && geneWanted != null && m.gene !== geneWanted) return; // stale reply
      geneWanted = null;
      if (!m.ok) {
        // Nothing to draw. Say so rather than keep showing the last gene.
        var hadGene = !!D.gene;
        window.CBViewState.clearExpression(D, 'gene');
        clipRange();
        if (colorBy === GENE_MODE) {
          renderColorbar(true, null, m.gene + ' — not available');
          // Without a previous gene the points are already drawn without one:
          // only the colour bar can have moved the panels.
          if (hadGene) drawAll(); else resizeAll(true);
          updateMoranBadges();
        }
        return;
      }
      D.gene = { gene: m.gene, v: m.v, max: m.max };
      // A new gene is a new distribution, so the trimmed range has to be
      // recomputed before anything reads a colour from it.
      clipRange();
      if (colorBy === GENE_MODE) { renderLegend(); drawAll(); updateMoranBadges(); }
    });
    Shiny.addCustomMessageHandler('coordviews_genepanels', function (m) {
      if (!D || !m || !datasetMessageFresh(m) ||
          !sameDatasetContext(m.dataset_context, D.dataset_context)) return;
      if (!m.ok) {
        window.CBViewState.clearExpression(D, 'panels');
        if (colorBy === GENE_PANELS_MODE) {
          buildPanels(); layoutPanels(); renderLegend(); if (!resizeAll()) drawAll();
        }
        return;
      }
      var genes = Array.isArray(m.genes) ? m.genes : [m.genes];
      var values = m.values || [];
      if (genes.length === 1 && (!values.length || typeof values[0] === 'number')) {
        values = [values];
      }
      D.genePanelMax = Number(m.max) || 1;
      D.genePanels = genes.map(function (gene, index) {
        return { gene: gene, v: values[index] || [] };
      });
      if (colorBy !== GENE_PANELS_MODE) return;
      var limit = Math.max(1, Math.floor(12 / genePanelBaseCount));
      var picker = $('coordviews_gene');
      if (picker && picker.selectize && picker.selectize.items.length > limit) {
        picker.selectize.setValue(picker.selectize.items.slice(0, limit));
        return;
      }
      var order = orderedSpaces();
      ensurePanelSlots(Math.min(12, order.length));
      buildPanels();
      var current = panels.filter(function (panel) { return !!panel.spaceId; });
      var sameOrder = current.length === order.length && current.every(
        function (panel, index) { return panel.spaceId === order[index]; }
      );
      if (!sameOrder) {
        layoutPanels();
      } else {
        current.forEach(function (panel) {
          var space = spaceById[panel.spaceId];
          panel.colorBy = space && space._panelColorMode || null;
          var title = $('cv-title-' + panel.key.toLowerCase());
          setPaneTitle(title, space, panel.spaceId);
        });
      }
      renderLegend(); if (!resizeAll()) drawAll();
    });
    // The exact meta row behind the open detail card. Ignored if the card has
    // since moved on to another cell (or closed) — a slow reply must not
    // repaint a card that is now describing something else.
    Shiny.addCustomMessageHandler('coordviews_cell_meta', receiveCardMetadata);
    // Three 0-255 channels for RGB co-expression.
    Shiny.addCustomMessageHandler('coordviews_rgbval', function (m) {
      if (!D || !m || !datasetMessageFresh(m) ||
          !sameDatasetContext(m.dataset_context, D.dataset_context)) return;
      if (!m.ok) {
        window.CBViewState.clearExpression(D, 'rgb');
        if (colorBy === RGB_MODE) { renderLegend(); drawAll(); }
        return;
      }
      D.rgb = { r: m.r, g: m.g, b: m.b, genes: m.genes };
      if (colorBy === RGB_MODE) { renderLegend(); drawAll(); }
    });
    var genePanelColor = $('cv-gene-panel-color');
    if (genePanelColor) genePanelColor.onchange = function () {
      if (colorBy !== GENE_PANELS_MODE) return;
      layoutPanels(); renderLegend(); drawAll();
    };
    // The first panel is persistent across data sets. Initialise its GPU
    // renderer while the app is becoming interactive so the first Linked views
    // click does not also pay for context creation and shader compilation.
    ensurePanelSlots(1);
    buildPanels();

    // Report whether the workspace is on screen -- both ways, and not just the
    // first time. Building the bundle walks every cell of the loaded object and
    // this is one tab of eighteen, so a session that never opens it should pay
    // nothing; while hidden, both full data and palette patches are held back.
    //
    // The condition is "the workspace has a layout box", not the sidebar's
    // active-tab input: that reports shinydashboard's idea of which tab is
    // selected, which a programmatic tab switch leaves untouched even though the
    // panels are plainly visible. Size is true however the tab was opened.
    var lastVis = null;
    if (window.jQuery) {
      window.jQuery(document).on(
        'shiny:inputchanged.cerebroDatasetSwitch',
        function (event) {
          if (event.name !== 'crb_file_selector') return;
          resetSingleViews();
          lastVis = null;
        }
      );
    }
    window.addEventListener('cerebro:dataset-context', function (event) {
      var detail = event && event.detail || {};
      if (!detail.changed && detail.phase === 'ready' && !detail.phaseChanged) return;
      if (detail.changed || detail.phase !== 'ready') invalidateDatasetViewState(detail);
      else markSingleHosts('waiting', detail.dataset_context);
      lastVis = null;
      reportVisibility();
    });
    function requestSingleView(id) {
      var context = currentDatasetContext();
      // A pending context is the one the server is loading: requesting the view
      // with it lets the server draw the first frame as soon as the load ends,
      // instead of after the page controls it builds in the same pass. The
      // frame itself is accepted only once that context is ready.
      var phase = datasetContextApi() && datasetContextApi().phase();
      if (!context || (phase !== 'ready' && phase !== 'pending')) return false;
      var requestKey = singleRequestKey(id, context);
      var kept = id && singleView(id);
      // A frame the server sent before the page asked (prepared behind Data
      // info) is drawn from the page's copy. The request still goes out once:
      // it arms the page's observer on the server, which answers it with the
      // frame's acknowledgement only (overview_projection_adopt_request()).
      if (kept && kept.unrequested && phase === 'ready' &&
          !singleAsked.has(requestKey) && Shiny.setInputValue) {
        singleAsked.add(requestKey);
        kept.unrequested = false;
        // `kept`: the page holds the frame this request is answered by.
        Shiny.setInputValue(id + '_render_request', {nonce:Date.now(), dataset_context:context, kept:true}, {
          priority: 'event'
        });
        return false;
      }
      if (!id || kept || singleRequests.has(requestKey) ||
          !Shiny.setInputValue) return false;
      singleRequests.add(requestKey);
      singleAsked.add(requestKey);
      CBViewState.specialistLifecycle.begin(singleTiming, id, true);
      prefetchRegisteredSingleResource(id);
      prefetchRegisteredSingleCategory(id);
      Shiny.setInputValue(id + '_render_request', {nonce:Date.now(), dataset_context:context}, {
        priority: 'event'
      });
      return true;
    }
    function tabSingleViewId(link) {
      var href = link && link.getAttribute('href');
      if (!href || href.slice(0, 11) !== '#shiny-tab-') return null;
      var pane = document.getElementById(href.slice(1));
      var host = pane && pane.querySelector(
        '.cerebro-cell-view-host[data-cell-view-id]'
      );
      return host && host.dataset.cellViewId || null;
    }
    function reportVisibility() {
      reportRendererStatus();
      var el = $('cv-meta');
      var linkedVis = !!(el && el.offsetParent !== null);
      var singleId = visibleSingleId();
      var vis = linkedVis;
      var key = linkedVis ? 'linked' : (singleId || 'hidden');
      var host = singleId && singleHost(singleId);
      var surface = host && host.querySelector('.cerebro-cell-view-surface');
      var mounted = !singleId || !!(surfaceHome && surface &&
        surface.contains(surfaceHome.panes));
      if (key === lastVis && mounted) return;
      if (key !== lastVis) { clearTransientHover(); unpinTip(); closeCard(); }
      lastVis = key;
      requestSingleView(singleId);
      if (singleId && singleView(singleId)) {
        CBViewState.specialistLifecycle.begin(singleTiming, singleId, false);
        activateSingle(singleId, false, false, 'cached');
      } else if (linkedVis && linkedBundle && (singleActive || D !== linkedBundle)) {
        // A non-canvas tab clears singleActive but leaves the specialist data
        // mounted in D. Restore the Linked bundle on return through those tabs
        // too, before its projection controls operate on the shared renderer.
        activateLinked();
      } else if (linkedVis && !linkedBundle) {
        leaveSingle();
        showUnavailable('Loading linked views…');
        setLinkedPresentationReady(false);
      } else if (singleActive) {
        leaveSingle();
        if (linkedVis) showUnavailable('Loading linked views…');
      }
      if (linkedVis && !singleActive && workspaceSummary().primaryReady) {
        reportWorkspaceReady('cached');
      }
      if (Shiny.setInputValue) {
        if (vis && !isFinite(linkedRequestTiming.requestAtMs)) stampLinkedRequest();
        Shiny.setInputValue('coordviews_visible', vis);
      }
    }
    function stampLinkedRequest() {
      linkedRequestTiming.requestAtMs = performance.now();
    }
    setInterval(reportVisibility, 250);
    reportVisibility();
    // The poll is the backstop; a tab switch is a click, so report on the way
    // out too. Without this the server can still believe the workspace is on
    // screen for up to one interval after the user has left it.
    document.addEventListener('click', function (event) {
      var target = event.target && event.target.closest
        ? event.target.closest('a[href="#shiny-tab-coordinated_views"]') : null;
      var tabLink = event.target && event.target.closest
        ? event.target.closest('a[href^="#shiny-tab-"]') : null;
      if (target && Shiny.setInputValue) {
        stampLinkedRequest();
        Shiny.setInputValue('coordviews_visible', true, { priority: 'event' });
      }
      // Ahead of the tab's own `sidebar` input: the server then has the request
      // when the tab opens and draws the view before building its controls.
      requestSingleView(tabSingleViewId(tabLink));
      setTimeout(function () {
        requestSingleView(tabSingleViewId(tabLink));
        reportVisibility();
      }, 0);
    }, true);
    // Re-report visibility after either a resumed connection or a
    // fresh server session. Keep an already-confirmed context usable here: a
    // resumed session need not replay its ready message, while a fresh session
    // will immediately publish pending/ready with its new epoch and invalidate
    // this state through the authoritative context gate.
    var onConnected = function () {
      progressiveRequestedKey = null;
      lastVis = null;
      reportVisibility();
    };
    window.jQuery(document).on('shiny:connected', onConnected);

    // The alignment controls are server-rendered after the client bundle. When
    // Shiny replaces that small fragment, populate its section tabs again; the
    // observer watches only the host itself, so painting tab buttons cannot
    // trigger a render loop.
    var imageHost = $('coordviews_image_ui');
    if (imageHost && window.MutationObserver) {
      new MutationObserver(function () {
        renderImagePicker();
        syncAllImgRangeValues();
      })
        .observe(imageHost, { childList: true });
    }

    // clear button + point-size slider live in the top bar (client-owned)
    document.addEventListener('click', function (e) {
      var t = e.target;
      if (!t || !t.closest) return;
      if (t.closest('#cv-more-btn, #trekker_more_button')) {
        setTimeout(syncPointControls, 0);
      }
      if (t.closest('#cv-tk-insights-toggle')) {
        var tkToggle = $('cv-tk-insights-toggle');
        setTrekkerInsightsOpen(
          !tkToggle || tkToggle.getAttribute('aria-expanded') !== 'true'
        );
        return;
      }
      var tkTab = t.closest('.cv-tk-tab[data-tk-tab]');
      if (tkTab) {
        selectTrekkerInsight(tkTab.getAttribute('data-tk-tab'));
        return;
      }
      var evidenceThumb = t.closest('.cv-evidence-thumb');
      if (evidenceThumb) {
        var image = evidenceThumb.querySelector('img');
        var dlg = $('cv-evidence-modal'), modalImage = $('cv-evidence-modal-img');
        var modalCell = $('cv-evidence-modal-cell');
        if (dlg && modalImage && image && dlg.showModal) {
          modalImage.src = image.src;
          if (modalCell) modalCell.textContent = evidenceThumb.dataset.cell || '';
          dlg.showModal();
        }
        return;
      }
      var moranBadge = t.closest('.cv-moran-badge');
      if (moranBadge) { openMoranDialog(moranBadge); return; }
      if (t.closest('#cv-workspace-overview')) {
        if (focusPanel) setFocusPanel(focusPanel);
        return;
      }
      // The pinned tooltip's two actions. Checked before anything else, because
      // the tooltip sits over a panel and the handlers below would otherwise
      // read the click as one on the workspace underneath.
      if (t.id === imgId('reset')) { resetImgToPreset(); return; }
      if (t.id === imgId('copy')) { requestPresetCode(); return; }
      if (t.closest('.cv-tip-details')) {
        if (pinnedTip.panel && pinnedTip.cell != null) {
          openCard(pinnedTip.panel, pinnedTip.cell);
        }
        return;
      }
      if (t.closest('.cv-tip-close')) {
        // Dismisses the tooltip ONLY. The pick stays -- its ring, and on a
        // Trekker data set the niche readout it drives, are the reason the cell
        // was clicked; putting the tooltip away is not a reason to give them up.
        // Clicking the cell again is what drops the pick.
        unpinTip();
        return;
      }
      var singleAction = t.closest('[data-cell-view-action][data-cell-view-id]');
      if (singleAction) {
        e.preventDefault();
        var singleId = singleAction.getAttribute('data-cell-view-id');
        var singleAct = singleAction.getAttribute('data-cell-view-action');
        if (singleAct === 'clear') clearSingleSelection(singleId);
        if (singleAct === 'focus') toggleSelectionFocus(singleId);
        return;
      }
      // per-panel modebar: select mode (box/lasso), zoom in/out, reset, PNG
      var tb = t.closest('.cv-tbtn');
      if (tb) {
        var act = tb.getAttribute('data-act'), key = tb.getAttribute('data-panel');
        if (interactionIsStatic() && act !== 'png' && act !== 'bar') return;
        var pp = null;
        panels.forEach(function (p) { if (p.key === key) pp = p; });
        var toolbar = tb.closest('.cv-panebar');
        if (act === 'bar') {
          var barPane = tb.closest('.cv-pane');
          toolbar = toolbar || (barPane && barPane.querySelector('.cv-panebar'));
          // A drag of the floating button ends in a click: not a tap.
          if (toolbar && toolbar._cvDragged) { toolbar._cvDragged = false; return; }
          if (toolbar) toggleToolbar(toolbar);
          return;
        }
        // The opened tools close once one has been used, except the zoom steps,
        // which are pressed in a row.
        if (act !== 'zin' && act !== 'zout') closeToolbars(null);
        if (act === 'box' || act === 'lasso' || act === 'pan' || act === 'orbit') {
          // Where a finger scrolls by default, the armed tool is a switch:
          // choosing it again puts the page back to scrolling.
          if (isCoarse() && touchDrag && selectMode === act) { setTouchDrag(false); return; }
          selectMode = act;
          if (isCompact() || !touchDrag) setTouchDrag(true); else syncModeButtons();
          return;
        }
        if (act === 'trekker-info') { openTrekkerInsights('qc', true); return; }
        if (act === 'clear') { clearSelection(); return; }
        if (pp) {
          if (act === 'png') {
            window.dispatchEvent(new CustomEvent('cerebro:png-result', {
              detail: { ok: downloadPanelPNG(pp) }
            }));
          }
          else if (act === 'zin') { zoomStep(pp, 0.8); }
          else if (act === 'zout') { zoomStep(pp, 1.25); }
          else if (act === 'focus') { setFocusPanel(pp.key); }
          else if (act === 'zsel') { zoomToSelection(pp); }
          else if (act === 'reset') {
            // rotation is part of "where you are looking" too
            if (pp.rot) { pp.rot = null; pp.miniBg = null; project(pp); }
            if (pp.view) { pp.view = null; project(pp); }
            pp.focusFrom = null; syncFocusButtons();
            drawPanel(pp);
            syncGridView(pp);
          }
        }
        return;
      }
      if (t.closest('#cv-card-x')) {
        closeCard();
        return;
      }
      if (t.closest('#cv-clear')) {
        clearSelection();
        return;
      }
      if (t.closest('#cv-zsel')) {
        toggleSelectionFocus();
        return;
      }
      // clonal-layout segmented toggle: recompute the clone space + reproject
      var seg = t.closest('#cv-clone-layout .cv-seg-btn');
      if (seg) {
        var mode = seg.getAttribute('data-mode');
        if (mode === CLONE_MODE) return;
        setSegOn(mode); applyCloneLayout(mode);
        resetSpaceViews('clone');   // the layout moved every cell in this space
        panels.forEach(function (p) { if (p.spaceId === 'clone') project(p); });
        drawAll();
        return;
      }
    });
    function updateTrekkerTransition(e) {
      var id = e.target && e.target.id;
      if (id !== 'trekker_morph' || singleActive !== 'trekker_projection') return;
      var transition = Math.max(0, Math.min(1, Number(e.target.value) || 0));
      singleSpaceIds.forEach(function (spaceId) {
        var space = spaceById[spaceId], source = space && space._transition;
        if (!source) return;
        space.x = source.fromX.map(function (value, index) {
          return value == null || source.toX[index] == null ? null
            : value + (source.toX[index] - value) * transition;
        });
        space.y = source.fromY.map(function (value, index) {
          return value == null || source.toY[index] == null ? null
            : value + (source.toY[index] - value) * transition;
        });
        space._unit = transitionUnit(source.fromUnit, source.toUnit, transition);
        panels.forEach(function (panel) {
          if (panel.spaceId === spaceId) project(panel);
        });
      });
      drawAll();
    }
    function updateLinkedSlider(target) {
      if (!target || target._cvSyncing) return;
      var id = target.id, value = Number(target.value);
      if (!isFinite(value)) return;
      if (scatterControlFields[id]) publishScatterEdit(scatterControlFields[id], value);
      if (id === 'cv-ps') {
        psSeeded = true;
        pointSizeEdited = true;
        ps = value;
        drawAllSoon();
      } else if (id === 'cv-opacity') {
        pointOpacityEdited = true;
        pointOpacity = value;
        drawAllSoon();
      } else if (id === 'cv-pct') {
        pctShow = value;
        pctEdited = true;
        applyPctSoon();
      } else if (id === 'cv-dissolve') {
        dissolvePct = value;
        rebuildDissolve(); applyActiveChange();
      } else if (id === 'cv-niche') {
        nicheRadius = value;
        rebuildNiche();
        renderSelbar();
        drawAll();
        if (!sel) renderReadout();
      }
    }
    function updateLinkedToggle(target) {
      var id = target && target.id;
      if (id === 'cv-hover') {
        var hoverOn = linkedHoverChosen(target);
        if (hoverOn !== linkedHoverOn) setLinkedHover(hoverOn);
        return true;
      }
      if (id === 'cv-backgrounds') {
        // Both `input` and `change` arrive here for one click.
        if (linkedBackgroundsOn !== !!target.checked) setLinkedBackgrounds(target.checked);
        return true;
      }
      if (id === 'cv-labels') {
        var nextLabels = !!target.checked;
        if (labelsOn === nextLabels) return true;
        labelsOn = nextLabels;
        drawAll();
        return true;
      }
      if (id === 'cv-borders') {
        var nextBorders = !!target.checked;
        if (bordersOn === nextBorders) return true;
        bordersOn = nextBorders;
        drawAll();
        return true;
      }
      if (id === 'cv-picture-outline') {
        var nextOutline = !!target.checked;
        if (pictureOutlineOn === nextOutline) return true;
        pictureOutlineOn = nextOutline;
        drawAll();
        return true;
      }
      if (id === 'cv-square-plots') {
        var nextSquare = !!target.checked;
        if (keepPlotsSquare === nextSquare) return true;
        keepPlotsSquare = nextSquare;
        _layoutKey = null;
        flipLayout(function () { return resizeAll(); });
        return true;
      }
      return false;
    }
    window.jQuery(document)
      .off(
        'input.cvTrekkerTransition change.cvTrekkerTransition',
        '#trekker_morph'
      )
      .on(
        'input.cvTrekkerTransition change.cvTrekkerTransition',
        '#trekker_morph',
        function () {
          updateTrekkerTransition({
            target: { id: this.id, value: this.value }
          });
        }
      );
    window.jQuery(document)
      .off(
        'input.cvLinkedSettings',
        '#cv-ps, #cv-opacity, #cv-pct, #cv-dissolve, #cv-niche'
      )
      .on(
        'input.cvLinkedSettings',
        '#cv-ps, #cv-opacity, #cv-pct, #cv-dissolve, #cv-niche',
        function () { updateLinkedSlider(this); }
      );
    // A background "-number" box mirrors its range slider. While typing only a
    // valid value applies; on commit an invalid one snaps back to the slider.
    function imgNumberEdited(target, commit) {
      var id = target && target.id;
      if (!id || id.slice(-7) !== '-number' || !IMG_ID_PATTERN.test(id)) return false;
      var range = $(id.slice(0, -7));
      var valid = syncImgRangeValue(range, target.value);
      if (!valid && commit) syncImgRangeValue(range, range && range.value);
      if (range && (valid || commit)) { syncImgControls(range.id); drawAll(); }
      return true;
    }
    // Cross-view highlight is a selectize dropdown, whose change reaches
    // jQuery handlers only.
    if (window.jQuery) {
      window.jQuery(document).off('change.cvHover').on('change.cvHover', '#cv-hover',
        function () { updateLinkedToggle(this); });
    }
    document.addEventListener('input', function (e) {
      var id = e.target && e.target.id;
      if (updateLinkedToggle(e.target)) return;
      if (imgNumberEdited(e.target, false)) return;
      if (id && IMG_ID_PATTERN.test(id)) {
        if (e.target.type === 'range') syncImgRangeValue(e.target, e.target.value);
        syncImgControls(id); drawAll();
      }
    });
    document.addEventListener('change', function (e) {
      var id = e.target && e.target.id;
      if (imgNumberEdited(e.target, true)) return;
      if (id && IMG_ID_PATTERN.test(id)) { syncImgControls(id); drawAll(); return; }
      // The gene picker is read by the server directly, so without this the
      // client would not know a request was in flight and would keep drawing the
      // previous gene under the new gene's name until the reply landed.
      if (id === 'coordviews_gene') {
        var g = e.target.value;
        if (g) { requestGene(g); drawAll(); }
        return;
      }
      if (id === 'cv-clip') {
        colorClip = parseFloat(e.target.value) || 0;
        clipRange();               // recompute before anything reads the colours
        renderLegend(); drawAll();
        return;
      }
      if (id === 'cv-evidence') { evidenceOn = e.target.checked; drawAll(); return; }
      if (updateLinkedToggle(e.target)) return;
      // a group-filter level checkbox toggled
      var fwrap = e.target && e.target.closest &&
        e.target.closest('#cv-filters-row .cv-filt');
      if (fwrap && e.target.matches && e.target.matches('.cv-filt-menu input[type=checkbox]')) {
        readFilter(fwrap);
      }
    });
    // Escape closes the detail card. The shared drawer listener handles the
    // drawer and its group-filter menus.
    document.addEventListener('keydown', function (e) {
      if (e.key !== 'Escape') return;
      if (cardOpen()) closeCard();
      else if (pinnedTip.panel) unpinTip();
    });
    // One layout per frame, however many resize events a drag delivers. The
    // rAF callback still runs before that frame is painted.
    var resizeFrame = 0;
    window.addEventListener('resize', function () {
      if (resizeFrame) return;
      resizeFrame = requestAnimationFrame(function () {
        resizeFrame = 0;
        if (D) resizeAll();
        // the grid just changed shape; an open card has to be re-centred on it
        if (cardOpen()) centreCard();
      });
    });
    return true;
  }

  function bootWhenReady() {
    if (!boot()) window.setTimeout(bootWhenReady, 50);
  }
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', bootWhenReady);
  } else { bootWhenReady(); }
})();
