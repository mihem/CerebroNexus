(function () {
  "use strict";

  var state = {
    scene: null,
    generation: -1,
    retiredGeneration: -1,
    resetToken: -1,
    viewKey: null,
    controls: null,
    frame: 0,
    image: null,
    imageKey: null,
    images: {},
    imageUris: {},
    imageCacheMeta: {},
    imageCacheBytes: 0,
    imageCacheClock: 0,
    imageRenderCache: {},
    dragging: false,
    interacting: false,
    activeControlId: null,
    activeTransform: "points",
    releaseGuardId: null,
    controlsHeld: false,
    pendingEventAt: null,
    pendingControlDirty: false,
    pendingControlTimer: 0,
    syntheticFinishTimer: 0,
    pendingAuthoritativeControls: null,
    controlSequence: 0,
    coordinateSequence: 0,
    colorGroups: {},
    screenPoints: [],
    pointRanks: [],
    visiblePointCount: 0,
    roiPanels: [],
    hoverFrame: 0,
    hoverPoint: null,
    hoverNode: null,
    resizeObserver: null,
    observedCanvas: null,
    viewportSignature: null,
    viewportGeometry: null,
    // Region drawing: polygons are kept in the section's raw coordinates, the
    // space points are stored in, so rotating or scaling the points afterwards
    // never moves a shape off its cells.
    regionView: null,
    subsetPreview: false,
    subsetSection: null,
    // Dataset and section of the last scene; unlike `scene` it survives clear().
    shown: null,
    // The last section chosen in the menu, `arrived` once a scene of it is on
    // screen; `subset` when its region is to be shown.
    request: null,
    region: {
      drawing: false,
      current: [],
      polygons: [],
      cursor: null,
      savedSignature: "",
      // Shapes sent to the worker whose cut has not come back yet.
      applied: 0,
      // The worker is cutting (or clearing) a region of this dataset.
    },
    pendingViewportPayload: null,
  };
  window.__builderSpatialCanvasMetrics = window.__builderSpatialCanvasMetrics || {
    sceneMessages: 0, renders: 0, latestCoordinateRotation: 0,
    eventToRenderMs: [], renderTimes: [], longTasks: 0, viewerFrames: [],
    decodedCacheEvictions: 0, imageRenderCacheBuilds: 0,
    visiblePoints: 0,
  };
  var controlMap = {
    "enhance-coordinate_rotation": ["coordinateRotation", 1],
    "enhance-img_dx": ["dx", 1],
    "enhance-img_dy": ["dy", 1],
    "enhance-img_scale": ["scale", 1],
    "enhance-img_rotate": ["rotation", 1],
    "enhance-image_flip_x": ["flip_x", 1],
    "enhance-image_flip_y": ["flip_y", 1],
    "enhance-image_opacity": ["image_opacity", 0.01],
    "enhance-point_opacity": ["point_opacity", 0.01],
    "enhance-point_size": ["point_size", 1],
    "enhance-cell_percentage": ["cell_percentage", 1],
  };
  var POINT_EDGE_PADDING = 18;
  var IMAGE_EDGE_PADDING = POINT_EDGE_PADDING / 2;
  var VIEWER_FRAME_PADDING = 10;
  var VIEWER_POINT_PADDING = POINT_EDGE_PADDING;
  var ROI_PANEL_GAP = 8;
  var LEGACY_ROI_PANEL_GAP = 10;
  var LEGACY_ROI_HEADER = 24;
  var NONPOSITIVE_SCALE_FALLBACK = 0.02;

  document.addEventListener("click", function (event) {
    var button = event.target;
    if (!button || button.id !== "enhance-remove_image_confirm") return;
    // Let Shiny observe the click first, then make the accepted action visible
    // immediately while the server commits and redraws the spatial scene.
    window.requestAnimationFrame(function () {
      button.disabled = true;
      button.textContent = "Removing\u2026";
    });
  });

  function canvas() {
    return document.getElementById("enhance-alignment_spatial_plot");
  }
  function finite(value, fallback) {
    value = Number(value);
    return Number.isFinite(value) ? value : fallback;
  }
  function coordinateScale(controls) {
    var value = finite(controls && controls.coordinateScale, 1);
    return value > 0 ? value : 1;
  }
  function pointIncluded(index, controls) {
    var percentage = Math.max(
      10,
      Math.min(100, finite(controls && controls.cell_percentage, 100))
    );
    if (percentage >= 100) return true;
    var count = state.pointRanks.length;
    var target = Math.min(count, Math.ceil(count * percentage / 100));
    return state.pointRanks[index] < target;
  }
  function buildPointRanks(count) {
    var order = Array.from({length: count}, function (_, index) {
      return index;
    });
    order.sort(function (left, right) {
      var leftHash = Math.imul(left + 1, 2654435761) >>> 0;
      var rightHash = Math.imul(right + 1, 2654435761) >>> 0;
      return leftHash === rightHash ? left - right : leftHash - rightHash;
    });
    var ranks = new Array(count);
    order.forEach(function (index, rank) { ranks[index] = rank; });
    return ranks;
  }
  function schedule() {
    if (!state.frame) state.frame = window.requestAnimationFrame(draw);
  }
  function observeCanvas(node) {
    if (!window.ResizeObserver || state.observedCanvas === node) return;
    if (state.resizeObserver) state.resizeObserver.disconnect();
    state.resizeObserver = new ResizeObserver(schedule);
    state.resizeObserver.observe(node);
    state.observedCanvas = node;
  }
  function pushMetric(name, value) {
    var values = window.__builderSpatialCanvasMetrics[name];
    values.push(value);
    if (values.length > 600) values.splice(0, values.length - 600);
  }
  function groupPointColors(points) {
    var groups = {}, x = points.x || [], colors = points.color || [];
    for (var i = 0; i < x.length; i += 1) {
      var color = colors[i] || "#777";
      if (!groups[color]) groups[color] = [];
      groups[color].push(i);
    }
    return groups;
  }
  function setScene(message) {
    var generation = finite(message.generation, -1);
    if (generation < state.generation || generation <= state.retiredGeneration) return;
    // A scene arriving after clear() is a new activation even though clear()
    // deliberately retired the previous viewKey. Treat null -> view as a view
    // change so the ROI's authoritative point controls are always adopted.
    var previousScene = state.scene;
    var viewChanged = previousScene === null || message.viewKey !== state.viewKey;
    var sameSection = !!state.shown &&
      state.shown.dataset === message.dataset &&
      state.shown.section === message.section;
    state.shown = {dataset: message.dataset, section: message.section};
    if (viewChanged) flushControlCommit();
    state.scene = message;
    state.colorGroups = groupPointColors(message.points || {x: [], color: []});
    state.pointRanks = buildPointRanks((message.points && message.points.x || []).length);
    window.__builderSpatialCanvasMetrics.sceneMessages += 1;
    state.generation = generation;
    state.viewKey = message.viewKey;
    var resetToken = finite(message.resetToken, 0);
    var controlsAdopted = false;
    if (viewChanged || resetToken > state.resetToken || !state.controls) {
      if (state.interacting && !viewChanged) {
        state.pendingAuthoritativeControls = {
          controls: Object.assign({}, message.controls || {}),
          resetToken: resetToken,
          viewKey: message.viewKey,
        };
      } else {
        state.resetToken = resetToken;
        state.controls = Object.assign({}, message.controls || {});
        state.pendingAuthoritativeControls = null;
        controlsAdopted = true;
      }
    }
    // Shapes not yet applied belong to the view they were drawn on; once the
    // stored regions change (applied or cleared) they have become those, unless
    // the user went on drawing while the worker was cutting.
    var region = state.region;
    var savedSignature = JSON.stringify(message.regions || []);
    var regionsChanged = savedSignature !== region.savedSignature;
    var drawingOn = !viewChanged && region.applied > 0 &&
      (region.current.length > 0 || region.polygons.length !== region.applied);
    var regionsAdded = !!previousScene && sameSection && regionsChanged && !drawingOn &&
      Array.isArray(message.regions) && message.regions.length > 0;
    if (viewChanged || (regionsChanged && !drawingOn) ||
        regionElsewhere(message).length) {
      discardRegionDraftOnSceneChange();
    }
    if (regionsChanged) region.applied = 0;
    region.savedSignature = savedSignature;
    if (!sameSection || !sceneIsOverlay(message)) {
      state.subsetPreview = false;
      state.subsetSection = null;
    }
    if (state.request && state.request.dataset !== message.dataset) {
      state.request = null;
    }
    var request = state.request;
    // A region needs all ROIs, and that view can still be on its way.
    var arrived = !!request && request.section === message.section &&
      (!request.subset || sceneIsOverlay(message));
    var showSubset = arrived && request.subset;
    // Kept until the next choice: this can be the scene of an earlier choice of
    // the same section, with another section's still to come.
    if (arrived) request.arrived = true;
    syncSubsetSectionOption(
      message,
      sceneIsOverlay(message) && (regionsAdded || showSubset)
    );
    if (viewChanged) {
      // A drag on the previous view must not publish its viewports later.
      state.pendingViewportPayload = null;
      state.controlsHeld = false;
      state.dragging = false;
      state.interacting = false;
      state.activeControlId = null;
      state.releaseGuardId = null;
      state.activeTransform = "points";
      state.viewportGeometry = null;
    }
    if (controlsAdopted) syncAuthoritativeScaleControl();
    rememberImageUris(message.roiImages || {});
    evictDecodedImages(sceneImageKeys(message));
    loadImage(message.image);
    if (message.layout === "separate") loadImages(message.roiImages || {});
    schedule();
  }
  function clear() {
    flushControlCommit();
    if (state.syntheticFinishTimer) {
      window.clearTimeout(state.syntheticFinishTimer);
      state.syntheticFinishTimer = 0;
    }
    var node = canvas();
    var tip = node && document.getElementById(node.id + "-tooltip");
    if (tip) tip.hidden = true;
    discardRegionDraftOnSceneChange();
    state.scene = null;
    state.image = null;
    state.imageKey = null;
    // Image sources are sent only once per session. Keep decoded images across
    // view clears so Separate ROIs and a single ROI can reuse the same source.
    state.colorGroups = {};
    state.screenPoints = [];
    state.pointRanks = [];
    state.visiblePointCount = 0;
    state.roiPanels = [];
    state.hoverPoint = null;
    state.hoverNode = null;
    state.viewportSignature = null;
    state.viewportGeometry = null;
    state.pendingViewportPayload = null;
    if (state.hoverFrame) window.cancelAnimationFrame(state.hoverFrame);
    state.hoverFrame = 0;
    state.viewKey = null;
    state.controls = null;
    state.controlsHeld = false;
    state.dragging = false;
    state.interacting = false;
    state.activeControlId = null;
    state.releaseGuardId = null;
    state.pendingAuthoritativeControls = null;
    state.pendingControlDirty = false;
    state.activeTransform = "points";
    state.regionView = null;
    state.region.savedSignature = "";
    updateRegionPanel();
  }
  function imageKey(image) {
    return image && (image.sourceKey || image.uri);
  }
  function decodedImageCacheBudget() {
    var gib = window.navigator && Number(window.navigator.deviceMemory);
    if (!Number.isFinite(gib) || gib <= 0) return 256 * 1024 * 1024;
    return Math.max(
      256 * 1024 * 1024,
      Math.min(1024 * 1024 * 1024, gib * 1024 * 1024 * 1024 / 8)
    );
  }
  function decodedImageBytes(image) {
    var width = finite(image && (image.naturalWidth || image.width), 0);
    var height = finite(image && (image.naturalHeight || image.height), 0);
    return width > 0 && height > 0 ? width * height * 4 : 0;
  }
  function touchDecodedImage(key, image) {
    if (!key || !image) return;
    var bytes = decodedImageBytes(image);
    var previous = state.imageCacheMeta[key];
    if (previous) state.imageCacheBytes -= previous.bytes;
    state.imageCacheClock += 1;
    state.imageCacheMeta[key] = {
      bytes: bytes,
      used: state.imageCacheClock,
    };
    state.imageCacheBytes += bytes;
  }
  function forgetDecodedImage(key) {
    var meta = state.imageCacheMeta[key];
    if (meta) state.imageCacheBytes -= meta.bytes;
    delete state.imageCacheMeta[key];
    delete state.images[key];
    delete state.imageRenderCache[key];
  }
  function evictDecodedImages(protectedKeys) {
    var budget = decodedImageCacheBudget();
    protectedKeys = protectedKeys || {};
    while (state.imageCacheBytes > budget) {
      var candidate = null;
      Object.keys(state.imageCacheMeta).forEach(function (key) {
        if (protectedKeys[key]) return;
        if (
          candidate === null ||
          state.imageCacheMeta[key].used < state.imageCacheMeta[candidate].used
        ) candidate = key;
      });
      if (candidate === null) return;
      forgetDecodedImage(candidate);
      window.__builderSpatialCanvasMetrics.decodedCacheEvictions += 1;
    }
  }
  function imageLoadContext(scene) {
    if (!scene) return null;
    return {
      dataset: scene.dataset,
      snapshotIdentity: scene.snapshotIdentity,
      section: scene.section,
      viewKey: scene.viewKey,
      generation: scene.generation,
    };
  }
  function reportImageLoadError(key, context) {
    if (!window.Shiny || !context) return;
    Shiny.setInputValue("builder_spatial_image_load_error", {
      dataset: context.dataset,
      snapshotIdentity: context.snapshotIdentity,
      section: context.section,
      viewKey: context.viewKey,
      generation: context.generation,
      sourceKey: key,
      nonce: Date.now(),
    }, {priority: "event"});
  }
  function loadImageRecord(image, active, allowRetry, context) {
    var key = imageKey(image), uri = image && image.uri;
    context = context || imageLoadContext(state.scene);
    if (key && uri) state.imageUris[key] = uri;
    if (!uri && key) uri = state.imageUris[key];
    if (!key || !uri) return;
    if (state.images[key]) {
      touchDecodedImage(key, state.images[key]);
      if (active && state.imageKey === key) state.image = state.images[key];
      return;
    }
    if (Object.prototype.hasOwnProperty.call(state.images, key)) return;
    state.images[key] = null;
    var next = new Image();
    next.onload = function () {
      if (!sceneImageKeys(state.scene)[key]) {
        forgetDecodedImage(key);
        return;
      }
      state.images[key] = next;
      touchDecodedImage(key, next);
      if (active && state.imageKey === key) state.image = next;
      evictDecodedImages(sceneImageKeys(state.scene));
      schedule();
    };
    next.onerror = function () {
      // A failed local HTTP/decode attempt must not poison this source for the
      // rest of the session. Release the loading marker and retry once; a
      // later scene can try again if the browser was temporarily under load.
      forgetDecodedImage(key);
      if (active && state.imageKey === key) state.image = null;
      schedule();
      if (allowRetry) {
        window.setTimeout(function () {
          if (!sceneImageKeys(state.scene)[key]) return;
          if (active && state.imageKey !== key) return;
          loadImageRecord(
            image,
            active,
            false,
            imageLoadContext(state.scene)
          );
        }, 250);
      } else if (sceneImageKeys(state.scene)[key]) {
        reportImageLoadError(key, context);
      }
    };
    next.src = uri;
  }
  function loadImage(image) {
    var key = imageKey(image);
    if (!key) {
      state.image = null;
      state.imageKey = null;
      return;
    }
    if (state.imageKey !== key) state.image = null;
    state.imageKey = key;
    if (state.images[key]) {
      state.image = state.images[key];
      touchDecodedImage(key, state.image);
      return;
    }
    loadImageRecord(image, true, true, imageLoadContext(state.scene));
  }
  function rememberImageUris(groups) {
    Object.keys(groups || {}).forEach(function (roi) {
      (groups[roi] || []).forEach(function (image) {
        var key = imageKey(image), uri = image && image.uri;
        if (key && uri) state.imageUris[key] = uri;
      });
    });
  }
  function sceneImageKeys(scene) {
    var keys = {}, active = imageKey(scene && scene.image);
    if (active) keys[active] = true;
    Object.keys((scene && scene.roiImages) || {}).forEach(function (roi) {
      (scene.roiImages[roi] || []).forEach(function (image) {
        var key = imageKey(image);
        if (key) keys[key] = true;
      });
    });
    return keys;
  }
  function loadImages(groups) {
    var context = imageLoadContext(state.scene);
    Object.keys(groups).forEach(function (roi) {
      (groups[roi] || []).forEach(function (image) {
        loadImageRecord(image, false, true, context);
      });
    });
  }
  function rotated(point, bounds, degrees, scale) {
    var cx = (bounds.xmin + bounds.xmax) / 2;
    var cy = (bounds.ymin + bounds.ymax) / 2;
    var angle = finite(degrees, 0) * Math.PI / 180;
    var x = point.x - cx, y = point.y - cy;
    scale = finite(scale, 1);
    if (scale <= 0) scale = 1;
    return {x: cx + scale * (x * Math.cos(angle) - y * Math.sin(angle)),
      y: cy + scale * (x * Math.sin(angle) + y * Math.cos(angle))};
  }
  function viewport(bounds, degrees, scale) {
    var cx = (bounds.xmin + bounds.xmax) / 2;
    var cy = (bounds.ymin + bounds.ymax) / 2;
    var frame = corners(bounds, degrees, scale);
    var width = Math.max.apply(null, frame.map(function (p) { return p.x; })) -
      Math.min.apply(null, frame.map(function (p) { return p.x; }));
    var height = Math.max.apply(null, frame.map(function (p) { return p.y; })) -
      Math.min.apply(null, frame.map(function (p) { return p.y; }));
    width = Math.max(width, 1);
    height = Math.max(height, 1);
    return {xmin: cx - width / 2, xmax: cx + width / 2,
      ymin: cy - height / 2, ymax: cy + height / 2};
  }
  function previewLayout(bounds, width, height) {
    var pad = VIEWER_FRAME_PADDING;
    var layout = viewportLayout(bounds, 0, width, height, pad + 8, 0, 1);
    layout.frame = {left: pad, top: pad, right: width - pad, bottom: height - pad};
    return layout;
  }
  // The view holds still while a shape is drawn or the image is dragged, unless
  // the points turn or change size: they would leave the fixed frame.
  function previewBounds(key, calculate) {
    var cached = state.previewBounds;
    var points = finite(state.controls && state.controls.coordinateRotation, 0) +
      "|" + coordinateScale(state.controls);
    if (!cached || cached.viewKey !== state.viewKey || cached.points !== points) {
      cached = state.previewBounds = {
        viewKey: state.viewKey, points: points, areas: new Map()
      };
    }
    if ((state.region.drawing || state.region.current.length || state.region.polygons.length ||
         (state.dragging && state.activeTransform === "image")) &&
        cached.areas.has(key)) {
      return cached.areas.get(key);
    }
    var bounds = calculate();
    cached.areas.set(key, bounds);
    return bounds;
  }
  function viewportLayout(bounds, degrees, width, height, pad, imagePad, scale) {
    var view = viewport(bounds, degrees, scale);
    var viewWidth = view.xmax - view.xmin;
    var viewHeight = view.ymax - view.ymin;
    var plotWidth = Math.max(width - pad * 2, 1);
    var plotHeight = Math.max(height - pad * 2, 1);
    var targetAspect = plotWidth / plotHeight;
    var centerX = (view.xmin + view.xmax) / 2;
    var centerY = (view.ymin + view.ymax) / 2;
    if (viewWidth / viewHeight < targetAspect) {
      viewWidth = viewHeight * targetAspect;
      view.xmin = centerX - viewWidth / 2;
      view.xmax = centerX + viewWidth / 2;
    } else {
      viewHeight = viewWidth / targetAspect;
      view.ymin = centerY - viewHeight / 2;
      view.ymax = centerY + viewHeight / 2;
    }
    var scale = plotWidth / viewWidth;
    var offsetX = (width - plotWidth) / 2;
    var offsetY = (height - plotHeight) / 2;
    imagePad = Math.max(0, Math.min(finite(imagePad, pad), pad));
    var imageExpansion = (pad - imagePad) / scale;
    return {
      view: view,
      imageFitView: {
        xmin: view.xmin - imageExpansion,
        xmax: view.xmax + imageExpansion,
        ymin: view.ymin - imageExpansion,
        ymax: view.ymax + imageExpansion,
      },
      scale: scale,
      offsetX: offsetX,
      offsetY: offsetY,
      screen: function (point) {
        return {
          x: offsetX + (point.x - view.xmin) * scale,
          y: offsetY + plotHeight - (point.y - view.ymin) * scale,
        };
      },
      unscreen: function (at) {
        return {
          x: view.xmin + (at.x - offsetX) / scale,
          y: view.ymin + (offsetY + plotHeight - at.y) / scale,
        };
      },
    };
  }
  function publishViewports(scene, viewports, imageFitViewports) {
    if (!window.Shiny || typeof Shiny.setInputValue !== "function") return;
    var payload = {
      viewKey: scene.viewKey,
      generation: scene.generation,
      viewports: viewports,
      imageFitViewports: imageFitViewports,
    };
    if (state.dragging || state.interacting) {
      state.pendingViewportPayload = payload;
      return;
    }
    state.pendingViewportPayload = null;
    sendViewportPayload(payload);
  }
  function sendViewportPayload(payload) {
    if (!payload || !window.Shiny || typeof Shiny.setInputValue !== "function") return;
    var signature = JSON.stringify(payload);
    if (signature === state.viewportSignature) return;
    state.viewportSignature = signature;
    Shiny.setInputValue("builder_spatial_viewports", payload, {priority: "event"});
  }
  function flushViewportPublish() {
    var payload = state.pendingViewportPayload;
    state.pendingViewportPayload = null;
    sendViewportPayload(payload);
  }
  function clipView(ctx, frame) {
    ctx.beginPath();
    ctx.rect(frame.left, frame.top, frame.right - frame.left, frame.bottom - frame.top);
    ctx.clip();
  }
  function drawViewerFrame(ctx, frame) {
    var left = frame.left, top = frame.top;
    var width = frame.right - left, height = frame.bottom - top;
    if (width < 2 || height < 2) return;
    ctx.save();
    ctx.strokeStyle = "#246f87";
    ctx.lineWidth = 2;
    ctx.setLineDash([]);
    ctx.strokeRect(left + 1, top + 1, width - 2, height - 2);
    var label = "View area";
    ctx.font = "600 11px sans-serif";
    ctx.textAlign = "left";
    ctx.textBaseline = "middle";
    var labelWidth = ctx.measureText(label).width + 10;
    ctx.fillStyle = "rgba(255,255,255,.92)";
    ctx.fillRect(left + 5, top + 5, labelWidth, 18);
    ctx.fillStyle = "#18576b";
    ctx.fillText(label, left + 10, top + 14);
    ctx.restore();
    window.__builderSpatialCanvasMetrics.viewerFrames.push({
      left: left,
      top: top,
      right: left + width,
      bottom: top + height,
    });
  }
  function draw() {
    state.frame = 0;
    var node = canvas(), scene = state.scene;
    if (!node || !scene) return;
    observeCanvas(node);
    setupCanvasHover(node);
    setupRegionDrawing(node);
    window.__builderSpatialCanvasMetrics.renders += 1;
    var now = performance.now();
    pushMetric("renderTimes", now);
    if (state.pendingEventAt !== null) {
      pushMetric("eventToRenderMs", now - state.pendingEventAt);
      state.pendingEventAt = null;
    }
    window.__builderSpatialCanvasMetrics.latestCoordinateRotation = finite(
      state.controls && state.controls.coordinateRotation, 0
    );
    var cssWidth = Math.max(node.clientWidth, 1);
    var cssHeight = Math.max(node.clientHeight, 1);
    if (!state.viewportGeometry) {
      state.viewportGeometry = {width: cssWidth, height: cssHeight};
    }
    var viewportWidth = state.viewportGeometry.width;
    var viewportHeight = state.viewportGeometry.height;
    var dpr = Math.min(window.devicePixelRatio || 1, 2);
    var width = Math.round(cssWidth * dpr), height = Math.round(cssHeight * dpr);
    if (node.width !== width || node.height !== height) {
      node.width = width; node.height = height;
    }
    var ctx = node.getContext("2d");
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    ctx.clearRect(0, 0, cssWidth, cssHeight);
    ctx.fillStyle = "#fafbfa"; ctx.fillRect(0, 0, cssWidth, cssHeight);
    state.screenPoints = [];
    state.visiblePointCount = 0;
    state.regionView = null;
    window.__builderSpatialCanvasMetrics.viewerFrames = [];
    if (!scene.available || !scene.bounds) {
      updateRegionPanel();
      return;
    }
    if (scene.layout === "separate") {
      drawSeparate(
        ctx,
        scene,
        cssWidth,
        cssHeight,
        viewportWidth,
        viewportHeight
      );
      updateSummary(node, scene, " across separate ROI panels.");
      updateRegionPanel();
      return;
    }
    var saved = savedRegions(scene);
    var inSubset = state.subsetPreview && saved.length > 0;
    var draftPreview = state.region.preview && state.region.polygons.length > 0;
    var previewRegions = draftPreview ? state.region.polygons : (inSubset ? saved : null);
    if (inSubset && !scene.regionSelectionConfirmed && scene.section &&
        typeof document.querySelector === "function") {
      var subSel = document.querySelector('select[id$="active_section"]');
      var wantVal = "__subset__:" + String(scene.section);
      if (subSel && subSel.querySelector('option[value="' + wantVal.replace(/"/g, '\\"') + '"]') && subSel.value !== wantVal) {
        subSel.value = wantVal;
      }
    }
    var angle = finite(state.controls && state.controls.coordinateRotation, 0);
    var pointScale = coordinateScale(state.controls);
    var radians = angle * Math.PI / 180;
    var regionView = {
      cx: (scene.bounds.xmin + scene.bounds.xmax) / 2,
      cy: (scene.bounds.ymin + scene.bounds.ymax) / 2,
      cos: Math.cos(radians),
      sin: Math.sin(radians),
      pointScale: pointScale,
    };
    var activeBounds = draftPreview
      ? regionBounds(previewRegions, regionView)
      : previewBounds(inSubset ? "subset" : "section", function () {
        return visibleBounds(scene.points, null, regionView,
          inSubset ? saved : null, scene.image ? [scene.image] : [],
          function () { return state.controls || {}; });
      });
    var persistedLayout = viewportLayout(
      scene.bounds,
      angle,
      viewportWidth,
      viewportHeight,
      VIEWER_POINT_PADDING,
      0,
      pointScale
    );
    var persistedView = persistedLayout.imageFitView;
    // Export fits the transformed points independently of the preview frame.
    var publishedLayout = viewportLayout(
      persistedView,
      0,
      cssWidth,
      cssHeight,
      inSubset ? 18 : VIEWER_FRAME_PADDING,
      IMAGE_EDGE_PADDING,
      1
    );
    var layout = previewLayout(activeBounds, cssWidth, cssHeight);
    var scale = layout.scale, screen = layout.screen;
    regionView.layout = layout;
    state.regionView = regionView;
    window.__builderSpatialCanvasMetrics.latestViewport = {
      centerX: layout.offsetX + (layout.view.xmax - layout.view.xmin) * scale / 2,
      centerY: layout.offsetY + (layout.view.ymax - layout.view.ymin) * scale / 2,
      scale: scale,
    };
    var viewportKey = scene.activeRoi || "__section__";
    var viewports = {};
    var imageFitViewports = {};
    viewports[viewportKey] = persistedView;
    imageFitViewports[viewportKey] = publishedLayout.imageFitView;
    publishViewports(scene, viewports, imageFitViewports);
    drawGrid(ctx, cssWidth, cssHeight, VIEWER_FRAME_PADDING);
    ctx.save();
    clipView(ctx, layout.frame);
    var imageGeometry = null;
    if (previewRegions) {
      ctx.save();
      clipRegions(ctx, previewRegions);
      imageGeometry = drawImage(ctx, scene, screen);
      ctx.restore();
    } else {
      imageGeometry = drawImage(ctx, scene, screen);
    }
    drawPoints(ctx, scene, screen, previewRegions);
    drawRegions(ctx, scene, draftPreview);
    if (!previewRegions && imageGeometry) {
      drawImageFrame(ctx, imageGeometry, state.activeTransform === "image");
    }
    if (!previewRegions) {
      drawCoordinateGuides(ctx, scene.bounds, screen, angle, pointScale);
    }
    ctx.restore();
    drawViewerFrame(ctx, layout.frame);
    updateSummary(node, scene, ".");
    updateRegionPanel();
  }

  // ---- Region subset -------------------------------------------------------
  // Raw section coordinates -> screen, and back, through the same rotation and
  // scale the points get, so a shape drawn on rotated points is stored where
  // the cells really are.
  function regionToWorld(point, v) {
    var x = point.x - v.cx, y = point.y - v.cy;
    return {
      x: v.cx + v.pointScale * (x * v.cos - y * v.sin),
      y: v.cy + v.pointScale * (x * v.sin + y * v.cos),
    };
  }
  function regionBounds(regions, view) {
    var bounds = {xmin: Infinity, xmax: -Infinity, ymin: Infinity, ymax: -Infinity};
    regions.forEach(function (polygon) {
      polygon.forEach(function (vertex) {
        var point = regionToWorld(vertex, view);
        bounds.xmin = Math.min(bounds.xmin, point.x);
        bounds.xmax = Math.max(bounds.xmax, point.x);
        bounds.ymin = Math.min(bounds.ymin, point.y);
        bounds.ymax = Math.max(bounds.ymax, point.y);
      });
    });
    return bounds;
  }
  function visibleBounds(points, indices, view, regions, images, controlsFor) {
    var bounds = {xmin: Infinity, xmax: -Infinity, ymin: Infinity, ymax: -Infinity};
    function include(point) {
      if (!Number.isFinite(point.x) || !Number.isFinite(point.y)) return;
      bounds.xmin = Math.min(bounds.xmin, point.x);
      bounds.xmax = Math.max(bounds.xmax, point.x);
      bounds.ymin = Math.min(bounds.ymin, point.y);
      bounds.ymax = Math.max(bounds.ymax, point.y);
    }
    function includePoint(index) {
      var x = points.x[index], y = points.y[index];
      if (!regions || pointInPolygons(x, y, regions)) {
        include(regionToWorld({x: x, y: y}, view));
      }
    }
    if (indices) indices.forEach(includePoint);
    else for (var i = 0; i < points.x.length; i += 1) includePoint(i);
    images.forEach(function (image) {
      if (!image.baseBounds) return;
      var box = image.baseBounds, controls = controlsFor(image);
      if (finite(controls.image_opacity, .8) <= 0) return;
      var cx = (box.xmin + box.xmax) / 2 + finite(controls.dx, 0);
      var cy = (box.ymin + box.ymax) / 2 + finite(controls.dy, 0);
      var scale = finite(controls.scale, 1);
      if (scale <= 0) scale = NONPOSITIVE_SCALE_FALLBACK;
      var halfWidth = (box.xmax - box.xmin) * scale / 2;
      var halfHeight = (box.ymax - box.ymin) * scale / 2;
      var angle = finite(controls.rotation, 0) * Math.PI / 180;
      var cos = Math.cos(angle), sin = Math.sin(angle);
      function includePixel(p) {
        include({x: cx + p.x * cos - p.y * sin, y: cy + p.x * sin + p.y * cos});
      }
      if (!regions) {
        [-halfWidth, halfWidth].forEach(function (x) {
          [-halfHeight, halfHeight].forEach(function (y) { includePixel({x: x, y: y}); });
        });
        return;
      }
      regions.forEach(function (region) {
        var polygon = region.map(function (vertex) {
          var world = regionToWorld(vertex, view);
          var x = world.x - cx, y = world.y - cy;
          return {x: x * cos + y * sin, y: -x * sin + y * cos};
        });
        clipPolygon(polygon, halfWidth, halfHeight).forEach(includePixel);
      });
    });
    if (!Number.isFinite(bounds.xmin)) {
      if (regions) regions.forEach(function (region) {
        region.forEach(function (point) { include(regionToWorld(point, view)); });
      });
      else include({x: view.cx, y: view.cy});
    }
    return bounds;
  }
  function clipPolygon(polygon, halfWidth, halfHeight) {
    [["x", -halfWidth, -1], ["x", halfWidth, 1],
      ["y", -halfHeight, -1], ["y", halfHeight, 1]].forEach(function (edge) {
      var previous = polygon[polygon.length - 1], output = [];
      var axis = edge[0], limit = edge[1], sign = edge[2];
      polygon.forEach(function (point) {
        var inside = sign * (point[axis] - limit) <= 0;
        var previousInside = sign * (previous[axis] - limit) <= 0;
        if (inside !== previousInside) {
          var fraction = (limit - previous[axis]) / (point[axis] - previous[axis]);
          output.push({
            x: previous.x + (point.x - previous.x) * fraction,
            y: previous.y + (point.y - previous.y) * fraction
          });
        }
        if (inside) output.push(point);
        previous = point;
      });
      polygon = output;
    });
    return polygon;
  }
  function regionToScreen(point) {
    var v = state.regionView;
    return v ? v.layout.screen(regionToWorld(point, v)) : null;
  }
  function regionToRaw(at) {
    var v = state.regionView;
    if (!v) return null;
    var world = v.layout.unscreen(at);
    var x = (world.x - v.cx) / v.pointScale;
    var y = (world.y - v.cy) / v.pointScale;
    return {
      x: v.cx + x * v.cos + y * v.sin,
      y: v.cy - x * v.sin + y * v.cos,
    };
  }
  // The sections whose regions already cut the cells shown here.
  function regionElsewhere(scene) {
    if (!scene || (scene.regions && scene.regions.length)) return [];
    return scene.regionLockedBy || [];
  }
  function regionLockText(sections) {
    return "These cells are already cut in " + sectionNames(sections) + ".";
  }
  function sceneIsOverlay(scene) {
    // Only the overlay of one section has raw coordinates on screen; a single
    // ROI or the separate panels show section-transformed points.
    return scene.layout !== "separate" && !scene.activeRoi;
  }
  function regionSceneDrawable(scene) {
    if (scene && (scene.regionSelectionConfirmed || (scene.regionSummary || {}).excludedSection)) return false;
    return !!scene && scene.available && sceneIsOverlay(scene) &&
      !regionElsewhere(scene).length;
  }
  function paintPolygon(ctx, polygon, style) {
    ctx.beginPath();
    polygon.forEach(function (vertex, index) {
      var at = regionToScreen(vertex);
      if (!at) return;
      if (index) ctx.lineTo(at.x, at.y);
      else ctx.moveTo(at.x, at.y);
    });
    if (style.closed) ctx.closePath();
    if (style.fill) {
      ctx.fillStyle = style.fill;
      ctx.fill();
    }
    ctx.strokeStyle = style.stroke;
    ctx.lineWidth = style.width;
    ctx.setLineDash(style.dash);
    ctx.stroke();
  }
  function savedRegions(scene) {
    return ((scene && scene.regions) || []).map(function (shape) {
      return (shape.x || []).map(function (x, index) {
        return {x: x, y: shape.y[index]};
      });
    });
  }
  function drawRegions(ctx, scene, draftPreview) {
    var saved = draftPreview ? [] : savedRegions(scene);
    var drafts = state.region.polygons;
    var current = draftPreview ? [] : state.region.current;
    if (!saved.length && !drafts.length && !current.length) return;
    var replacing = drafts.length > 0 || current.length > 0;
    ctx.save();
    ctx.lineJoin = "round";
    saved.forEach(function (polygon) {
      paintPolygon(ctx, polygon, {
        closed: true,
        fill: replacing ? "rgba(22,124,120,.05)" : "rgba(22,124,120,.12)",
        stroke: replacing ? "rgba(22,124,120,.45)" : "#167c78",
        width: replacing ? 1.5 : 2,
        dash: replacing ? [4, 4] : [],
      });
    });
    drafts.forEach(function (polygon) {
      paintPolygon(ctx, polygon, {
        closed: true,
        fill: draftPreview ? null : "rgba(201,114,28,.14)",
        stroke: "#c9721c",
        width: 2,
        dash: [6, 4],
      });
    });
    if (current.length) {
      paintPolygon(ctx, current, {
        closed: false,
        stroke: "#c9721c",
        width: 2,
        dash: [],
      });
      if (state.region.drawing && state.region.cursor) {
        var last = regionToScreen(current[current.length - 1]);
        if (last) {
          ctx.beginPath();
          ctx.moveTo(last.x, last.y);
          ctx.lineTo(state.region.cursor.x, state.region.cursor.y);
          ctx.strokeStyle = "rgba(201,114,28,.65)";
          ctx.lineWidth = 1.5;
          ctx.setLineDash([4, 4]);
          ctx.stroke();
        }
      }
      current.forEach(function (vertex, index) {
        var at = regionToScreen(vertex);
        if (!at) return;
        ctx.beginPath();
        ctx.arc(at.x, at.y, index === 0 ? 5 : 3, 0, Math.PI * 2);
        ctx.fillStyle = index === 0 ? "#fff" : "#c9721c";
        ctx.fill();
        ctx.strokeStyle = "#c9721c";
        ctx.lineWidth = 1.5;
        ctx.stroke();
      });
    }
    ctx.restore();
  }
  function plural(count, word) {
    return count + " " + word + (count === 1 ? "" : "s");
  }
  function regionStatusText(scene) {
    var region = state.region;
    if (!scene || !scene.available) return "";
    var summary = scene.regionSummary;
    if (scene.regionSelectionConfirmed) {
      return (scene.regions || []).length
        ? "Selection confirmed."
        : "Source view. The export uses the confirmed selection.";
    }
    var elsewhere = regionElsewhere(scene);
    if (elsewhere.length) {
      return (summary ? "Keeping " + summary.kept.toLocaleString() + " of " +
        summary.total.toLocaleString() + " cells. " : "") +
        regionLockText(elsewhere) +
        " To draw here instead, choose \"Clear\" first.";
    }
    if (!regionSceneDrawable(scene)) {
      return "Choose \"All ROIs\" to draw a region on this section.";
    }
    var hasStored = !!(scene.regions && scene.regions.length);
    if (region.preview) return "Showing the cells kept by this draft in the current section.";
    if (region.drawing && region.current.length) {
      return plural(region.current.length, "point") +
        ". Double-click or click the first point to close the shape.";
    }
    if (region.polygons.length) {
      return "Add more shapes or confirm this draft.";
    }
    if (region.drawing) {
      return "Click on the canvas to place the first point.";
    }
    if (summary) {
      var text = "Keeping " + summary.kept.toLocaleString() + " of " +
        summary.total.toLocaleString() + " cells";
      if (summary.excludedBySection) {
        text += " · " + summary.excludedBySection.toLocaleString() +
          " excluded by section selection · " +
          (summary.total - summary.kept - summary.excludedBySection).toLocaleString() +
          " outside regions";
      }
      if (summary.sectionTotal) {
        text += " (" + summary.sectionKept.toLocaleString() + " of " +
          summary.sectionTotal.toLocaleString() + " in this section)";
      }
      return text + ".";
    }
    return "All cells are kept. Draw a shape around the cells to keep.";
  }
  function updateRegionPanel() {
    var panel = document.getElementById("builder-region-panel");
    if (!panel) return;
    var scene = state.scene, region = state.region;
    var drawable = regionSceneDrawable(scene);
    var savedSections = (scene && scene.regionSections) || [];
    var hasLocalRegion = !!(scene && (scene.regions || []).length);
    var elsewhere = regionElsewhere(scene);
    var savedCount = savedSections.length || (hasLocalRegion ? 1 : elsewhere.length);
    var draft = document.getElementById("builder-region-draft");
    if (draft) draft.textContent = region.polygons.length
      ? "Draft · " + region.polygons.length + " closed"
      : region.drawing ? "Draft" : "";
    var status = document.getElementById("builder-region-status");
    if (status) status.textContent = regionStatusText(scene);
    var canAddShape = drawable && !region.drawing && !region.current.length;
    var canCloseShape = drawable && region.current.length >= 3;
    var enabled = {
      draw: drawable,
      shape: canAddShape || canCloseShape,
      clear_draft: region.polygons.length + region.current.length > 1,
      undo: drawable && (region.current.length > 0 || region.polygons.length > 0),
      confirm_draft: drawable && !region.current.length && region.polygons.length > 0 &&
        !region.confirming,
      preview_draft: drawable && !region.current.length && region.polygons.length > 0 &&
        !region.confirming,
      clear: hasLocalRegion || elsewhere.length > 0 || savedCount === 1 ||
        (!savedCount && (region.polygons.length > 0 || region.current.length > 0)),
      clear_all: !!(scene && scene.regionSelectionConfirmed) || savedCount > 1,
    };
    panel.querySelectorAll("[data-region-action]").forEach(function (button) {
      var action = button.getAttribute("data-region-action");
      button.disabled = enabled[action] === false ||
        ((action === "confirm_draft" || action === "preview_draft") &&
          button.dataset.nonce !== String(region.draftNonce));
      if (action === "preview_draft") {
        button.textContent = region.preview ? "Show all cells" : "Preview";
        button.setAttribute("aria-pressed", String(Boolean(region.preview)));
      }
      if (["shape", "undo", "clear_draft", "clear", "clear_all"].includes(action)) {
        button.hidden = button.disabled;
      }
      if (action === "shape") {
        button.textContent = canAddShape ? "Add shape" : "Close shape";
        button.title = canAddShape ? "Start another shape" : "Close the current shape";
      }
      if (action === "draw" || action === "clear") {
        button.dataset.hint = button.dataset.hint || button.title;
        button.title = !elsewhere.length
          ? (!hasLocalRegion && action === "clear" && savedSections.length === 1
            ? "Remove " + subsetLabel(savedSections[0])
            : button.dataset.hint)
          : action === "draw"
          ? regionLockText(elsewhere)
          : "Remove the subset of " + sectionNames(elsewhere);
      }
      if (action === "draw") {
        button.setAttribute("aria-pressed", region.drawing ? "true" : "false");
        button.classList.toggle("is-active", region.drawing);
        button.classList.toggle("is-locked", elsewhere.length > 0);
      }
    });
    var isDrawingOrDraft = Boolean(region.drawing || region.current.length || region.polygons.length);
    if (typeof panel.setAttribute === "function") {
      panel.setAttribute("data-region-mode", scene && scene.regionSelectionConfirmed
        ? "confirmed"
        : isDrawingOrDraft ? "drawing" : "idle");
    }
    var node = canvas();
    if (node) {
      node.style.cursor = region.drawing && drawable && !region.preview ? "crosshair" : "";
      if (region.drawing && drawable) {
        var tip = document.getElementById(node.id + "-tooltip");
        if (tip) tip.hidden = true;
      }
    }
  }
  function resetRegionDraft() {
    state.region.drawing = false;
    state.region.current = [];
    state.region.polygons = [];
    state.region.cursor = null;
    state.region.applied = 0;
    state.region.draftNonce = null;
    state.region.confirming = false;
    state.region.preview = false;
  }
  function discardRegionDraftOnSceneChange() {
    var region = state.region;
    // Invalidate the server review along with its local polygons. A view key
    // can be reused when the user returns to the same section.
    if (region.polygons.length && !region.confirming) sendRegionEvent("discard_draft");
    resetRegionDraft();
  }
  function closeRegionShape() {
    var region = state.region;
    var closed = region.current.length >= 3;
    if (closed) region.polygons.push(region.current);
    region.current = [];
    region.cursor = null;
    if (closed) requestRegionCounts();
  }
  var regionEventNonce = 0;
  function sendRegionEvent(action, polygons) {
    var scene = state.scene;
    if (!scene || !window.Shiny || typeof Shiny.setInputValue !== "function") return;
    var payload = {
      action: action,
      confirm: action === "apply",
      polygons: polygons || [],
      viewKey: scene.viewKey,
      nonce: ++regionEventNonce,
      draft: action === "apply" || action === "discard_draft",
    };
    var scopeHost = action === "apply" && document.getElementById("builder_section_scope");
    var scope = scopeHost && scopeHost.firstElementChild;
    if (scope && scope.dataset.dataset === scene.dataset) {
      payload.section_selection = Array.from(scope.querySelectorAll("[data-section-choice]:checked"))
        .map(function (choice) { return choice.value; });
    }
    Shiny.setInputValue("builder_region_event", payload, {priority: "event"});
    return payload.nonce;
  }
  function requestRegionCounts() {
    var region = state.region;
    region.confirming = false;
    region.preview = false;
    region.draftNonce = sendRegionEvent(region.polygons.length ? "apply" : "discard_draft",
      region.polygons.map(function (polygon) {
        return {
          x: polygon.map(function (vertex) { return vertex.x; }),
          y: polygon.map(function (vertex) { return vertex.y; }),
        };
      }));
  }
  function handleRegionAction(action, button) {
    var scene = state.scene, region = state.region;
    if (action === "preview_draft") {
      if (button.dataset.nonce !== String(region.draftNonce) || region.current.length) return;
      region.preview = !region.preview;
      if (region.preview) leaveSubsetPreview();
    } else if (action === "draw") {
      if (!regionSceneDrawable(scene)) return;
      region.preview = false;
      if (region.drawing) closeRegionShape();
      else leaveSubsetPreview();
      region.drawing = !region.drawing;
      if (!region.drawing) region.cursor = null;
    } else if (action === "shape") {
      if (!regionSceneDrawable(scene)) return;
      region.preview = false;
      if (region.drawing && region.current.length >= 3) {
        closeRegionShape();
        region.drawing = false;
      } else if (!region.drawing && !region.current.length) {
        region.drawing = true;
      }
    } else if (action === "undo") {
      if (region.current.length) {
        region.current.pop();
        if (!region.current.length && !region.polygons.length) resetRegionDraft();
      } else if (region.polygons.length) {
        region.polygons.pop();
        if (!region.polygons.length) resetRegionDraft();
        else if (region.preview) {
          region.drawing = false;
          region.cursor = null;
        }
        requestRegionCounts();
      }
    } else if (action === "confirm_draft") {
      if (button.dataset.nonce !== String(region.draftNonce) || region.current.length) return;
      region.confirming = true;
      region.applied = region.polygons.length;
      region.drawing = false;
      region.cursor = null;
      Shiny.setInputValue("builder_region_confirm", region.draftNonce, {priority: "event"});
    } else if (action === "clear_draft") {
      resetRegionDraft();
      requestRegionCounts();
    } else if (action === "clear") {
      // Applied shapes whose cut has not come back yet are cleared like stored
      // ones; shapes that were only drawn are the page's own.
      var hadDraft = region.current.length || region.polygons.length;
      var waiting = region.applied > 0;
      resetRegionDraft();
      var hasLocalRegion = scene && (scene.regions || []).length;
      var singleElsewhere = !hasLocalRegion && !regionElsewhere(scene).length &&
        scene && (scene.regionSections || []).length === 1;
      if (singleElsewhere) {
        sendRegionEvent("clear_all");
      } else if (!hadDraft || waiting || hasLocalRegion || regionElsewhere(scene).length) {
        sendRegionEvent("clear");
      } else {
        requestRegionCounts();
      }
    } else if (action === "clear_all") {
      resetRegionDraft();
      sendRegionEvent("clear_all");
    }
    schedule();
    updateRegionPanel();
  }
  function setupRegionDrawing(node) {
    if (node.dataset.builderRegionDrawing === "true") return;
    node.dataset.builderRegionDrawing = "true";
    node.addEventListener("pointermove", function (event) {
      var region = state.region;
      if (!region.drawing || !region.current.length || !regionSceneDrawable(state.scene)) {
        if (region.cursor) {
          region.cursor = null;
          schedule();
        }
        return;
      }
      var rect = node.getBoundingClientRect();
      region.cursor = {x: event.clientX - rect.left, y: event.clientY - rect.top};
      schedule();
    });
    node.addEventListener("pointerleave", function () {
      if (!state.region.cursor) return;
      state.region.cursor = null;
      schedule();
    });
    node.addEventListener("click", function (event) {
      var region = state.region;
      if (region.preview || !region.drawing || !regionSceneDrawable(state.scene)) return;
      var rect = node.getBoundingClientRect();
      var at = {x: event.clientX - rect.left, y: event.clientY - rect.top};
      if (event.detail >= 2) {
        closeRegionShape();
      } else {
        var first = region.current.length ? regionToScreen(region.current[0]) : null;
        var last = region.current.length
          ? regionToScreen(region.current[region.current.length - 1])
          : null;
        if (
          first && region.current.length >= 3 &&
          Math.hypot(first.x - at.x, first.y - at.y) <= 8
        ) {
          closeRegionShape();
        } else if (last && Math.hypot(last.x - at.x, last.y - at.y) <= 2) {
          // Ignore a duplicate click on the previous vertex (for example,
          // the first click of a double-click that closes the shape).
          return;
        } else {
          var raw = regionToRaw(at);
          if (raw) region.current.push(raw);
        }
      }
      schedule();
      updateRegionPanel();
    });
  }
  function refreshRegionScope(scope) {
    if (scope && state.scene && scope.dataset.dataset === state.scene.dataset &&
        state.region.polygons.length && !state.region.confirming) {
      requestRegionCounts();
      updateRegionPanel();
    }
  }
  document.addEventListener("change", function (event) {
    var choice = event.target.closest && event.target.closest("[data-section-choice]");
    if (choice) refreshRegionScope(choice.closest(".builder-section-scope"));
  });
  document.addEventListener("click", function (event) {
    var bulk = event.target.closest && event.target.closest("[data-section-bulk]");
    if (bulk) {
      // Read the checkboxes after the sidebar has updated them.
      queueMicrotask(function () { refreshRegionScope(bulk.closest(".builder-section-scope")); });
    }
    var button = event.target.closest && event.target.closest("[data-region-action]");
    if (!button || button.disabled || button.hidden) return;
    handleRegionAction(button.getAttribute("data-region-action"), button);
  });
  document.addEventListener("keydown", function (event) {
    if (
      !state.region.drawing &&
      !state.region.polygons.length &&
      !state.region.current.length
    ) return;
    var tag = event.target && event.target.tagName;
    if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT") return;
    if (event.key === "Escape") {
      if (state.region.preview) {
        state.region.preview = false;
      } else if (state.region.current.length) {
        state.region.current = [];
        state.region.cursor = null;
      } else {
        var hadClosedShapes = state.region.polygons.length > 0;
        resetRegionDraft();
        if (hadClosedShapes) requestRegionCounts();
      }
    } else if (event.key === "Enter" && state.region.drawing) {
      closeRegionShape();
    } else {
      return;
    }
    schedule();
    updateRegionPanel();
  });
  function updateSummary(node, scene, suffix) {
    window.__builderSpatialCanvasMetrics.visiblePoints = state.visiblePointCount;
    var summary = document.getElementById(node.id + "-summary");
    if (summary) summary.textContent = "Spatial alignment preview with " +
      state.visiblePointCount + " displayed sampled points" +
      (scene.capped ? " from a bounded sample" : "") + suffix;
  }
  function drawSeparate(
    ctx,
    scene,
    width,
    height,
    viewportWidth,
    viewportHeight
  ) {
    var p = scene.points, groups = [];
    var roiMembership = p.roi;
    if (!Array.isArray(roiMembership) || roiMembership.length !== p.x.length) {
      roiMembership = p.group || [];
    }
    roiMembership.forEach(function (group) {
      if (group && groups.indexOf(group) < 0) groups.push(group);
    });
    if (!groups.length) {
      state.screenPoints = [];
      state.roiPanels = [];
      publishViewports(scene, {}, {});
      return;
    }
    var columns = Math.ceil(Math.sqrt(groups.length));
    var rows = Math.ceil(groups.length / columns);
    var gap = ROI_PANEL_GAP;
    var panelWidth = (width - gap * (columns + 1)) / columns;
    var panelHeight = (height - gap * (rows + 1)) / rows;
    var legacyPanelWidth = (
      viewportWidth - LEGACY_ROI_PANEL_GAP * (columns + 1)
    ) / columns;
    var legacyPanelHeight = (
      viewportHeight - LEGACY_ROI_PANEL_GAP * (rows + 1)
    ) / rows;
    var legacyPlotHeight = Math.max(legacyPanelHeight - LEGACY_ROI_HEADER, 1);
    var controls = state.controls || {};
    state.screenPoints = new Array(p.x.length);
    state.roiPanels = [];
    var viewports = {};
    var imageFitViewports = {};
    groups.forEach(function (group, panelIndex) {
      var indices = [];
      for (var i = 0; i < roiMembership.length; i += 1) {
        if (roiMembership[i] === group) indices.push(i);
      }
      var column = panelIndex % columns, row = Math.floor(panelIndex / columns);
      var left = gap + column * (panelWidth + gap);
      var top = gap + row * (panelHeight + gap);
      var active = group === scene.activeRoi;
      var roiControls = Object.assign({},
        (scene.roiPointAppearance || {})[group] || {},
        (scene.roiCoordinateTransforms || {})[group] || {});
      if (active) roiControls = Object.assign(roiControls, controls);
      var angle = finite(roiControls.coordinateRotation, 0);
      var pointScale = coordinateScale(roiControls);
      var xs = indices.map(function (index) { return p.x[index]; });
      var ys = indices.map(function (index) { return p.y[index]; });
      var bounds = (scene.roiBounds || {})[group] || {
        xmin: Math.min.apply(null, xs), xmax: Math.max.apply(null, xs),
        ymin: Math.min.apply(null, ys), ymax: Math.max.apply(null, ys),
      };
      if (bounds.xmin === bounds.xmax) { bounds.xmin -= .5; bounds.xmax += .5; }
      if (bounds.ymin === bounds.ymax) { bounds.ymin -= .5; bounds.ymax += .5; }
      var persisted = viewportLayout(
        bounds,
        angle,
        legacyPanelWidth,
        legacyPlotHeight,
        VIEWER_POINT_PADDING,
        0,
        pointScale
      );
      var persistedView = persisted.imageFitView;
      var published = viewportLayout(
        persistedView,
        0,
        panelWidth,
        panelHeight,
        VIEWER_FRAME_PADDING,
        IMAGE_EDGE_PADDING,
        1
      );
      var roiImages = (scene.roiImages || {})[group] || [];
      function imageControlsFor(image) {
        return active && image.active ? Object.assign({}, image.controls, controls) : image.controls || {};
      }
      var roiView = {
        cx: (bounds.xmin + bounds.xmax) / 2,
        cy: (bounds.ymin + bounds.ymax) / 2,
        cos: Math.cos(angle * Math.PI / 180),
        sin: Math.sin(angle * Math.PI / 180),
        pointScale: pointScale
      };
      var activeBounds = previewBounds("roi:" + group, function () {
        return visibleBounds(p, indices, roiView, null, roiImages, imageControlsFor);
      });
      var local = previewLayout(activeBounds, panelWidth, panelHeight);
      viewports[group] = persistedView;
      imageFitViewports[group] = published.imageFitView;
      var screen = function (point) {
        var at = local.screen(point);
        return {x: left + at.x, y: top + at.y};
      };
      var frame = {
        left: left + local.frame.left, top: top + local.frame.top,
        right: left + local.frame.right, bottom: top + local.frame.bottom
      };
      ctx.fillStyle = "#fafbfa";
      ctx.fillRect(left, top, panelWidth, panelHeight);
      ctx.save();
      clipView(ctx, frame);
      var activeImageGeometry = null;
      roiImages.forEach(function (roiImage) {
        var geometry = drawImage(ctx, scene, screen, roiImage, imageControlsFor(roiImage));
        if (active && roiImage.active) activeImageGeometry = geometry;
      });
      ctx.globalAlpha = finite(roiControls.point_opacity, .85);
      var radius = Math.max(1, finite(roiControls.point_size, 4) / 2);
      // One fill per point: measured faster than one path per colour for the
      // at most 5,000 points of a panel, and overlapping points keep their
      // individual opacity.
      indices.forEach(function (index) {
        if (!pointIncluded(index, controls)) return;
        var at = screen(regionToWorld({x: p.x[index], y: p.y[index]}, roiView));
        state.screenPoints[index] = at;
        state.visiblePointCount += 1;
        ctx.beginPath();
        ctx.fillStyle = p.color[index] || "#777";
        ctx.arc(at.x, at.y, radius, 0, Math.PI * 2);
        ctx.fill();
      });
      ctx.globalAlpha = 1;
      if (activeImageGeometry) {
        drawImageFrame(ctx, activeImageGeometry, state.activeTransform === "image");
      }
      if (active) {
        drawCoordinateGuides(ctx, bounds, screen, angle, pointScale);
      }
      ctx.restore();
      drawViewerFrame(ctx, frame);
      ctx.strokeStyle = active ? "#d45500" : "#9a958d";
      ctx.lineWidth = active ? 3 : 1;
      ctx.strokeRect(left, top, panelWidth, panelHeight);
      state.roiPanels.push({roi: group, left: left, top: top,
        right: left + panelWidth, bottom: top + panelHeight});
    });
    publishViewports(scene, viewports, imageFitViewports);
  }
  function drawGrid(ctx, width, height, pad) {
    ctx.strokeStyle = "rgba(0,0,0,.08)"; ctx.lineWidth = 1;
    for (var i = 0; i <= 5; i += 1) {
      var x = pad + (width - pad * 2) * i / 5;
      var y = pad + (height - pad * 2) * i / 5;
      ctx.beginPath(); ctx.moveTo(x, pad); ctx.lineTo(x, height - pad); ctx.stroke();
      ctx.beginPath(); ctx.moveTo(pad, y); ctx.lineTo(width - pad, y); ctx.stroke();
    }
  }
  function displayImage(key, loaded, ctx) {
    var naturalWidth = finite(loaded && (loaded.naturalWidth || loaded.width), 0);
    var naturalHeight = finite(loaded && (loaded.naturalHeight || loaded.height), 0);
    var output = ctx && ctx.canvas;
    var outputWidth = finite(output && output.width, 0);
    var outputHeight = finite(output && output.height, 0);
    if (
      !key || !loaded || !naturalWidth || !naturalHeight ||
      !outputWidth || !outputHeight ||
      typeof document.createElement !== "function"
    ) return loaded;

    // The persisted image and its registered URL remain byte-for-byte
    // untouched. This browser-memory raster is only sized for the physical
    // Canvas, avoiding a fresh 20-40 MP resample on every slider frame.
    var longestOutput = Math.ceil(Math.hypot(outputWidth, outputHeight));
    var longestSource = Math.max(naturalWidth, naturalHeight);
    if (longestSource <= longestOutput * 1.25) return loaded;
    var ratio = longestOutput / longestSource;
    var width = Math.max(1, Math.ceil(naturalWidth * ratio));
    var height = Math.max(1, Math.ceil(naturalHeight * ratio));
    var cached = state.imageRenderCache[key];
    if (
      cached && cached.source === loaded &&
      cached.width >= width && cached.height >= height
    ) return cached.canvas;

    var raster, rasterContext;
    try {
      raster = document.createElement("canvas");
      if (!raster || typeof raster.getContext !== "function") return loaded;
      raster.width = width;
      raster.height = height;
      rasterContext = raster.getContext("2d", {alpha: true});
      if (!rasterContext) return loaded;
      rasterContext.drawImage(loaded, 0, 0, width, height);
    } catch (error) {
      return loaded;
    }
    state.imageRenderCache[key] = {
      source: loaded,
      canvas: raster,
      width: width,
      height: height,
    };
    window.__builderSpatialCanvasMetrics.imageRenderCacheBuilds += 1;
    return raster;
  }

  function drawImage(ctx, scene, screen, image, controls) {
    image = image || scene.image;
    var loaded = image === scene.image ? state.image : state.images[imageKey(image)];
    if (!loaded || !image || !image.baseBounds) return null;
    touchDecodedImage(imageKey(image), loaded);
    var b = image.baseBounds, c = controls || state.controls || {};
    var cx = (b.xmin + b.xmax) / 2, cy = (b.ymin + b.ymax) / 2;
    var center = screen({x: cx + finite(c.dx, 0),
      y: cy + finite(c.dy, 0)});
    var left = screen({x: b.xmin, y: cy});
    var right = screen({x: b.xmax, y: cy});
    var bottom = screen({x: cx, y: b.ymin});
    var top = screen({x: cx, y: b.ymax});
    var imageScale = finite(c.scale, 1);
    if (imageScale <= 0) imageScale = NONPOSITIVE_SCALE_FALLBACK;
    var width = Math.hypot(right.x - left.x, right.y - left.y) * imageScale;
    var height = Math.hypot(top.x - bottom.x, top.y - bottom.y) * imageScale;
    ctx.save(); ctx.globalAlpha = finite(c.image_opacity, .8);
    ctx.translate(center.x, center.y);
    ctx.rotate(-finite(c.rotation, 0) * Math.PI / 180);
    ctx.scale(c.flip_x ? -1 : 1, c.flip_y ? -1 : 1);
    ctx.drawImage(
      displayImage(imageKey(image), loaded, ctx),
      -width / 2,
      -height / 2,
      width,
      height
    );
    ctx.restore();
    return {
      center: center,
      width: width,
      height: height,
      degrees: finite(c.rotation, 0),
    };
  }
  function pointInPolygon(x, y, poly) {
    if (!Array.isArray(poly) || poly.length < 3) return false;
    var inside = false;
    for (var i = 0, j = poly.length - 1; i < poly.length; j = i++) {
      var xi = Number(poly[i].x), yi = Number(poly[i].y);
      var xj = Number(poly[j].x), yj = Number(poly[j].y);
      if (((yi > y) !== (yj > y)) && (x < (xj - xi) * (y - yi) / (yj - yi) + xi)) {
        inside = !inside;
      }
    }
    return inside;
  }
  function pointInPolygons(x, y, regions) {
    if (!Array.isArray(regions) || !regions.length) return true;
    for (var i = 0; i < regions.length; i++) {
      if (pointInPolygon(x, y, regions[i])) return true;
    }
    return false;
  }
  function clipRegions(ctx, regions) {
    ctx.beginPath();
    (regions || []).forEach(function (polygon) {
      if (!Array.isArray(polygon) || polygon.length < 3) return;
      polygon.forEach(function (vertex, index) {
        var at = regionToScreen(vertex);
        if (!at) return;
        if (index) ctx.lineTo(at.x, at.y);
        else ctx.moveTo(at.x, at.y);
      });
      ctx.closePath();
    });
    ctx.clip();
  }
  if (!window.__cnxSubsetSelectInterceptBound) {
    window.__cnxSubsetSelectInterceptBound = true;
    document.addEventListener("change", function (event) {
      var sel = event.target;
      if (!sel || sel.tagName !== "SELECT") return;
      if (/active_roi$/.test(sel.id || "")) {
        // Another view, or all cells again after the region was on screen.
        if (state.request && (sel.value !== "" || (state.request.arrived &&
            !(state.scene && sceneIsOverlay(state.scene))))) {
          state.request.subset = false;
        }
        // The menu's own input also repeats each update from the server, which
        // would undo a newer choice, and so on without end.
        sendChoice("builder_spatial_roi_view", String(sel.value || ""));
        return;
      }
      if (!/active_section$/.test(sel.id || "")) return;
      var val = String(sel.value || "");
      var subset = val.indexOf("__subset__:") === 0;
      var section = subset ? val.slice("__subset__:".length) : val;
      // An earlier choice can still be on its way. The server refuses one that
      // the current dataset does not have.
      var waiting = state.request && !state.request.arrived &&
        sectionOption(sel, state.request.section);
      var current = waiting ? state.request : state.shown;
      var open = !current || current.section === section;
      var ready = open && !!state.scene && state.scene.section === section;
      var roi = roiMenu();
      state.subsetPreview = subset && ready && sceneIsOverlay(state.scene) &&
        (!roi || roi.value === "");
      state.subsetSection = state.subsetPreview ? section : null;
      state.request = current && !(ready && (!subset || state.subsetPreview))
        ? {dataset: current.dataset, section: section, subset: subset}
        : null;
      if (subset) {
        if (!state.subsetPreview) sel.value = section;
        if (open) event.stopImmediatePropagation();
        if (open && !state.subsetPreview) showAllRois();
      }
      // A section with several ROIs opens separately, which cannot show a region.
      sendChoice("builder_region_open", subset ? section : "");
      schedule();
      if (state.scene) syncSubsetSectionOption(state.scene, false);
    }, true);
  }
  // Back to all cells of the section, for example to draw a larger shape.
  function leaveSubsetPreview() {
    if (state.request) state.request.subset = false;
    if (!state.subsetPreview) return;
    var section = state.subsetSection;
    state.subsetPreview = false;
    state.subsetSection = null;
    var sel = typeof document.querySelector === "function" &&
      document.querySelector('select[id$="active_section"]');
    if (sel && section) sel.value = section;
    if (state.scene) syncSubsetSectionOption(state.scene, false);
  }
  function sendChoice(id, value) {
    if (window.Shiny && window.Shiny.setInputValue) {
      window.Shiny.setInputValue(id, value, {priority: "event"});
    }
  }
  function roiMenu() {
    return document.querySelector('select[id$="active_roi"]');
  }
  function showAllRois() {
    var roi = roiMenu();
    if (!roi) return;
    roi.value = "";
    roi.dispatchEvent(new Event("change", {bubbles: true}));
  }
  function sectionOption(sel, section) {
    return Array.from(sel.options).find(function (item) {
      return item.value === section;
    });
  }
  // As the menu names it: "trekker" is there as "Trekker physical space".
  function sectionName(section) {
    var sel = typeof document.querySelector === "function" &&
      document.querySelector('select[id$="active_section"]');
    var option = sel && sectionOption(sel, section);
    var label = option ? String(option.textContent || "") : "";
    return !label || label.indexOf(section) === 0
      ? section
      : label.split(" \u00b7 ")[0];
  }
  function sectionNames(sections) {
    return sections.map(sectionName).join(" and ");
  }
  function subsetLabel(section) {
    return "Subset of " + sectionName(section);
  }
  function syncSubsetSectionOption(scene, autoSelect) {
    if (typeof document.querySelector !== "function") return;
    var sel = document.querySelector('select[id$="active_section"]');
    if (!sel || !scene || !scene.section) return;
    // The server replaces the options on every switch or save; add the subsets again.
    if (window.MutationObserver && !sel.dataset.builderSubsetOptions) {
      sel.dataset.builderSubsetOptions = "true";
      new window.MutationObserver(function () {
        if (sel.isConnected && state.scene) syncSubsetSectionOption(state.scene, false);
      }).observe(sel, {childList: true});
    }
    var sec = String(scene.section);
    var subVal = "__subset__:" + sec;
    var hasRegions = Array.isArray(scene.regions) && scene.regions.length > 0;
    var sections = scene.regionSections || (hasRegions ? [sec] : []);
    if (scene.regionSelectionConfirmed) {
      var draftOptions = sel.querySelectorAll('option[data-builder-subset="true"]');
      Array.from(draftOptions).forEach(function (option) { option.remove(); });
      state.subsetPreview = hasRegions && sceneIsOverlay(scene);
      state.subsetSection = state.subsetPreview ? sec : null;
      return;
    }
    var nativeSections = Array.from(sel.options).filter(function (option) {
      return option.getAttribute("data-builder-subset") !== "true";
    });
    var available = nativeSections.map(function (option) { return option.value; });
    Array.from(sel.querySelectorAll('option[data-builder-subset="true"]')).forEach(function (option) {
      var source = option.value.slice("__subset__:".length);
      if (!sections.includes(source) || !available.includes(source)) option.remove();
    });
    function ensureSubsetOption(source) {
      var value = "__subset__:" + source;
      var home = nativeSections[available.indexOf(source)];
      if (!home || Array.from(sel.options).some(function (option) { return option.value === value; })) return;
      var option = document.createElement("option");
      option.value = value;
      option.textContent = "\u21b3 " + subsetLabel(source);
      option.setAttribute("data-builder-subset", "true");
      // Right below its section, so it does not look like a section of its own.
      home.after(option);
    }
    sections.forEach(ensureSubsetOption);
    if (!hasRegions) {
      if (state.subsetPreview && state.subsetSection === sec) {
        state.subsetPreview = false;
        state.subsetSection = null;
        if (sel.value !== sec) sel.value = sec;
      }
      return;
    }
    var ensureOption = function (selectIt) {
      ensureSubsetOption(sec);
      if (selectIt) {
        sel.value = subVal;
        state.subsetPreview = true;
        state.subsetSection = sec;
        schedule();
      }
    };
    var shouldSelect = available.includes(sec) &&
      (autoSelect || (state.subsetPreview && state.subsetSection === sec));
    ensureOption(shouldSelect);
    // The menu names what is on screen.
    if (!shouldSelect && sel.value === subVal) sel.value = sec;
    if (shouldSelect) {
      window.setTimeout(function () {
        if (state.subsetPreview && state.subsetSection === sec) {
          ensureOption(true);
        }
      }, 60);
    }
  }
  function drawPoints(ctx, scene, screen, subsetFilter) {
    var p = scene.points, c = state.controls || {};
    ctx.globalAlpha = finite(c.point_opacity, .85);
    var radius = Math.max(1, finite(c.point_size, 4) / 2);
    var bounds = scene.bounds;
    var cx = (bounds.xmin + bounds.xmax) / 2;
    var cy = (bounds.ymin + bounds.ymax) / 2;
    var angle = finite(c.coordinateRotation, 0) * Math.PI / 180;
    var pointScale = coordinateScale(c);
    var cosine = Math.cos(angle), sine = Math.sin(angle);
    state.screenPoints = new Array(p.x.length);
    Object.keys(state.colorGroups).forEach(function (color) {
      ctx.beginPath(); ctx.fillStyle = color;
      state.colorGroups[color].forEach(function (index) {
        if (!pointIncluded(index, c)) return;
        if (subsetFilter && !pointInPolygons(p.x[index], p.y[index], subsetFilter)) return;
        var x = p.x[index] - cx, y = p.y[index] - cy;
        var at = screen({x: cx + pointScale * (x * cosine - y * sine),
          y: cy + pointScale * (x * sine + y * cosine)});
        state.screenPoints[index] = at;
        state.visiblePointCount += 1;
        ctx.moveTo(at.x + radius, at.y);
        ctx.arc(at.x, at.y, radius, 0, Math.PI * 2);
      });
      ctx.fill();
    });
    ctx.globalAlpha = 1;
  }
  function corners(bounds, degrees, scale) {
    return [{x: bounds.xmin, y: bounds.ymin}, {x: bounds.xmax, y: bounds.ymin},
      {x: bounds.xmax, y: bounds.ymax}, {x: bounds.xmin, y: bounds.ymax}]
      .map(function (p) { return rotated(p, bounds, degrees, scale); });
  }
  function drawCoordinateGuides(ctx, bounds, screen, degrees, scale) {
    var reference = corners(bounds, degrees, scale).map(screen);
    ctx.save();
    ctx.strokeStyle = "#9a958d";
    ctx.lineWidth = 1;
    ctx.setLineDash([4, 4]);
    ctx.beginPath();
    ctx.moveTo(reference[1].x, reference[1].y);
    [reference[2], reference[3], reference[0]].forEach(function (point) {
      ctx.lineTo(point.x, point.y);
    });
    ctx.stroke();
    ctx.restore();

    // The first two corners are the same local bottom edge at every angle.
    drawAngleReference(ctx, reference.slice(0, 2), degrees, "Points", "#246f87");
  }
  function drawAngleReference(ctx, edge, degrees, label, color = "#167c78") {
    var centerX = (edge[0].x + edge[1].x) / 2;
    var centerY = (edge[0].y + edge[1].y) / 2 - 11;
    var text = label + " " + finite(degrees, 0).toFixed(1) + "°";
    ctx.save();
    ctx.strokeStyle = color;
    ctx.fillStyle = color;
    ctx.lineWidth = 3;
    ctx.beginPath();
    ctx.moveTo(edge[0].x, edge[0].y);
    ctx.lineTo(edge[1].x, edge[1].y);
    ctx.stroke();
    edge.forEach(function (point) {
      ctx.beginPath();
      ctx.arc(point.x, point.y, 4, 0, Math.PI * 2);
      ctx.fill();
    });
    ctx.font = "600 12px sans-serif";
    ctx.textAlign = "center";
    ctx.textBaseline = "middle";
    var labelWidth = ctx.measureText(text).width + 12;
    ctx.fillStyle = "rgba(255,255,255,.96)";
    ctx.fillRect(centerX - labelWidth / 2, centerY - 9, labelWidth, 18);
    ctx.strokeStyle = "#c8ceca";
    ctx.lineWidth = 1;
    ctx.strokeRect(centerX - labelWidth / 2, centerY - 9, labelWidth, 18);
    ctx.fillStyle = "#3f4542";
    ctx.fillText(text, centerX, centerY);
    ctx.restore();
  }
  function drawImageFrame(ctx, geometry, active) {
    var angle = -geometry.degrees * Math.PI / 180;
    var cosine = Math.cos(angle), sine = Math.sin(angle);
    var point = function (x, y) {
      return {
        x: geometry.center.x + x * cosine - y * sine,
        y: geometry.center.y + x * sine + y * cosine,
      };
    };
    ctx.save();
    ctx.translate(geometry.center.x, geometry.center.y);
    ctx.rotate(angle);
    ctx.strokeStyle = active ? "#5f5a54" : "#9a958d";
    ctx.lineWidth = active ? 1.5 : 1;
    ctx.setLineDash(active ? [] : [4, 4]);
    ctx.strokeRect(
      -geometry.width / 2,
      -geometry.height / 2,
      geometry.width,
      geometry.height
    );
    ctx.restore();
    if (active) {
      drawAngleReference(ctx, [
        point(-geometry.width / 2, geometry.height / 2),
        point(geometry.width / 2, geometry.height / 2),
      ], geometry.degrees, "Image");
    }
  }
  function controlValue(target, factor) {
    if (target.type === "checkbox") return target.checked;
    return finite(target.value, 0) * factor;
  }
  function pairedSlider(target) {
    if (!target || !target.id) return null;
    if (controlMap[target.id]) return target;
    if (!/_number$/.test(target.id)) return null;
    var slider = document.getElementById(target.id.replace(/_number$/, ""));
    return slider && controlMap[slider.id] ? slider : null;
  }
  function scaleControlStep(value) {
    var defaultStep = NONPOSITIVE_SCALE_FALLBACK;
    if (!Number.isFinite(value) || value <= 0) return defaultStep;
    var ratio = value / defaultStep;
    if (
      Math.abs(ratio - Math.round(ratio)) <=
        1e-12 * Math.max(1, Math.abs(ratio))
    ) return defaultStep;
    var parts = String(value).toLowerCase().split("e");
    var fraction = (parts[0].split(".")[1] || "").length;
    var exponent = parts.length > 1 ? Number(parts[1]) : 0;
    var digits = Math.max(0, fraction - (Number.isFinite(exponent) ? exponent : 0));
    return Math.min(defaultStep, Math.pow(10, -digits));
  }
  // A number box reads "" while it holds a partial entry such as "-".
  function typedValue(node) {
    var raw = String(node.value).trim();
    return raw === "" ? NaN : Number(raw);
  }
  // While typing, the box keeps what was typed: a partial entry ("-", "1.",
  // a scale of 0 on the way to 0.8) changes nothing and a valid one moves the
  // slider. On blur or Enter the box is rewritten with the value in use.
  function syncSliderControl(number, slider, typing) {
    var value = typedValue(number);
    if (typing && !Number.isFinite(value)) return false;
    if (!Number.isFinite(value)) value = finite(slider.value, 0);
    var minimum = number.min === "" ? NaN : Number(number.min);
    var maximum = number.max === "" ? NaN : Number(number.max);
    if (Number.isFinite(minimum)) value = Math.max(minimum, value);
    if (Number.isFinite(maximum)) value = Math.min(maximum, value);
    var isScale = controlMap[slider.id][0] === "scale";
    if (isScale && value <= 0) {
      if (typing) return false;
      value = NONPOSITIVE_SCALE_FALLBACK;
    }
    slider.value = value;
    var range = window.jQuery && window.jQuery(slider).data("ionRangeSlider");
    if (isScale) {
      var step = scaleControlStep(value);
      number.step = step;
      slider.step = step;
      if (range) range.update({from: value, step: step});
    } else if (range) {
      range.update({from: value});
    }
    // the slider rounds to its step ("12.5" to 13 for rotation): show that
    if (!typing) number.value = finite(slider.value, value);
    return true;
  }
  function syncNumberControl(target) {
    var number = document.getElementById(target.id + "_number");
    if (!number || document.activeElement === number) return;
    if (number.value !== target.value) number.value = target.value;
  }
  function resetControl(id, value) {
    var input = document.getElementById(id);
    if (!input) return;
    if (input.type === "checkbox") {
      input.checked = value;
      return;
    }
    input.value = value;
    var number = document.getElementById(id + "_number");
    if (number) number.value = value;
    var slider = window.jQuery && window.jQuery(input).data("ionRangeSlider");
    var update = {from: value};
    if (controlMap[id] && controlMap[id][0] === "scale") {
      var step = scaleControlStep(finite(value, NONPOSITIVE_SCALE_FALLBACK));
      input.step = step;
      if (typeof input.setAttribute === "function") {
        input.setAttribute("data-step", step);
      }
      if (number) number.step = step;
      update.step = step;
    }
    if (slider) slider.update(update);
  }
  function syncAuthoritativeScaleControl() {
    if (!state.controls || state.controls.scale === undefined) return;
    var heldViewKey = state.viewKey;
    state.controlsHeld = true;
    resetControl("enhance-img_scale", state.controls.scale);
    window.setTimeout(function () {
      if (state.viewKey === heldViewKey && !state.interacting) {
        state.controlsHeld = false;
      }
    }, 0);
  }
  function controlPayload() {
    var scene = state.scene;
    if (!scene || !scene.dataset || !scene.snapshotIdentity || !scene.section) return null;
    state.controlSequence += 1;
    return {
      dataset: scene.dataset,
      snapshotIdentity: scene.snapshotIdentity,
      section: scene.section,
      roi: scene.activeRoi || "",
      image: scene.activeImage || "",
      viewKey: scene.viewKey,
      generation: scene.generation,
      resetToken: state.resetToken,
      sequence: state.controlSequence,
      controls: Object.assign({}, state.controls || {}),
    };
  }
  function flushControlCommit() {
    if (state.pendingControlTimer) {
      window.clearTimeout(state.pendingControlTimer);
      state.pendingControlTimer = 0;
    }
    if (!state.pendingControlDirty || !window.Shiny || typeof Shiny.setInputValue !== "function") {
      return;
    }
    var payload = controlPayload();
    state.pendingControlDirty = false;
    if (payload) {
      Shiny.setInputValue("builder_spatial_alignment_controls", payload,
        {priority: "event"});
    }
  }
  function queueControlCommit() {
    // Canvas controls are authoritative while the pointer is down. Sending a
    // server mutation for intermediate slider values invalidates unrelated
    // Shiny outputs and leaves a visible repaint backlog after a long drag.
    // finishInteraction() and view switches provide the commit barrier.
    state.pendingControlDirty = true;
  }
  function sendInteractionState(active) {
    if (!window.Shiny || typeof Shiny.setInputValue !== "function") return;
    var scene = state.scene;
    if (!scene || !scene.dataset || !scene.section) return;
    Shiny.setInputValue("builder_spatial_interaction_state", {
      active: active,
      dataset: scene.dataset,
      snapshotIdentity: scene.snapshotIdentity,
      section: scene.section,
      roi: scene.activeRoi || "",
      image: scene.activeImage || "",
      viewKey: scene.viewKey,
      generation: scene.generation,
      nonce: Date.now(),
    }, {priority: "event"});
  }
  function beginInteraction() {
    if (state.interacting) return;
    state.interacting = true;
    sendInteractionState(true);
  }
  function applyPendingAuthoritativeControls() {
    var pending = state.pendingAuthoritativeControls;
    if (!pending || pending.viewKey !== state.viewKey) return;
    state.resetToken = pending.resetToken;
    state.controls = Object.assign({}, pending.controls);
    state.pendingAuthoritativeControls = null;
    state.controlsHeld = true;
    Object.keys(controlMap).forEach(function (id) {
      var spec = controlMap[id], value = state.controls[spec[0]];
      if (value === undefined) return;
      if (spec[0] === "image_opacity" || spec[0] === "point_opacity") value *= 100;
      resetControl(id, value);
    });
    window.setTimeout(function () { state.controlsHeld = false; }, 0);
  }
  function consumeControl(target, typing) {
    var spec = controlMap[target.id];
    if (!spec || !state.controls) return false;
    if (state.controlsHeld) return false;
    var value;
    if (spec[0] === "dx" || spec[0] === "dy") {
      value = typedValue(target);
      value = Math.round(
        Number.isFinite(value) ? value : finite(state.controls[spec[0]], 0)
      );
      if (!typing) target.value = value;
    }
    if (spec[0] === "scale" && finite(target.value, 0) <= 0) {
      target.value = NONPOSITIVE_SCALE_FALLBACK;
      resetControl(target.id, NONPOSITIVE_SCALE_FALLBACK);
    }
    if (value === undefined) value = controlValue(target, spec[1]);
    state.activeTransform = spec[0] === "coordinateRotation" ||
      spec[0] === "point_opacity" || spec[0] === "point_size" ||
      spec[0] === "cell_percentage" ?
      "points" : "image";
    syncNumberControl(target);
    state.activeControlId = target.id;
    if (Object.is(state.controls[spec[0]], value)) return true;
    state.controls[spec[0]] = value;
    state.pendingEventAt = performance.now();
    queueControlCommit();
    schedule();
    if (spec[0] === "coordinateRotation") {
      window.__builderSpatialCanvasMetrics.latestCoordinateRotation = state.controls[spec[0]];
    }
    return true;
  }
  function sendCoordinateDraft(value) {
    var scene = state.scene;
    if (!scene || !scene.dataset || !scene.snapshotIdentity || !scene.section) return;
    state.coordinateSequence += 1;
    Shiny.setInputValue("builder_spatial_coordinate_draft", {
      dataset: scene.dataset,
      snapshotIdentity: scene.snapshotIdentity,
      section: scene.section,
      roi: scene.activeRoi || "",
      rotationDegrees: value,
      sequence: state.coordinateSequence,
      generation: scene.generation,
    }, {priority: "event"});
  }
  function finishInteraction() {
    if (!state.dragging && !state.interacting) return;
    state.dragging = false;
    state.interacting = false;
    schedule();
    if (state.syntheticFinishTimer) {
      window.clearTimeout(state.syntheticFinishTimer);
      state.syntheticFinishTimer = 0;
    }
    var id = state.activeControlId;
    state.activeControlId = null;
    flushControlCommit();
    flushViewportPublish();
    sendInteractionState(false);
    applyPendingAuthoritativeControls();
    if (!id || !window.Shiny || typeof Shiny.setInputValue !== "function") return;
    var target = document.getElementById(id);
    if (!target) return;
    var value = target.type === "checkbox" ? target.checked : Number(target.value);
    if (target.type !== "checkbox" && !Number.isFinite(value)) return;
    state.releaseGuardId = id;
    window.setTimeout(function () { state.releaseGuardId = null; }, 0);
    if (id === "enhance-coordinate_rotation") {
      sendCoordinateDraft(value);
    }
  }
  document.addEventListener("pointerdown", function (event) {
    if (pairedSlider(event.target) && event.target.type !== "checkbox") {
      state.dragging = true;
      beginInteraction();
    }
  }, true);
  document.addEventListener("mousedown", function (event) {
    if (event.target.closest && event.target.closest(".irs")) {
      state.dragging = true;
      beginInteraction();
    }
  }, true);
  document.addEventListener("input", function (event) {
    var target = pairedSlider(event.target);
    if (!target) return;
    if (target.id === state.releaseGuardId) {
      event.stopImmediatePropagation();
      return;
    }
    if (state.controlsHeld) {
      event.stopImmediatePropagation();
      return;
    }
    // Typing in a number box is committed on blur or Enter (change), so it
    // does not hold an interaction open that keeps Finish Checking off.
    var typing = event.target.type === "number";
    if (typing) {
      var valid = target !== event.target ?
        syncSliderControl(event.target, target, true) :
        Number.isFinite(typedValue(target));
      if (!valid) {
        event.stopImmediatePropagation();
        return;
      }
    } else {
      beginInteraction();
    }
    if (!consumeControl(target, typing)) return;
    event.stopImmediatePropagation();
  }, true);
  // Ion turns keyboard focus on a slider into a click at the handle's pixel,
  // which moves the value (Tab from a box set a scale of 1.1 to 0). The
  // number box beside each alignment slider is the keyboard route.
  function stopIonFocusClick(event) {
    var line = event.target && event.target.closest &&
      event.target.closest(".irs-line");
    // the outer Ion element sits right before its input
    var root = line && line.closest("[class*='js-irs-']");
    var input = root && root.nextElementSibling;
    if (input && controlMap[input.id]) event.stopPropagation();
  }
  document.addEventListener("focus", stopIonFocusClick, true);
  document.addEventListener("focusin", stopIonFocusClick, true);
  // Enter commits a typed value like leaving the box does.
  document.addEventListener("keydown", function (event) {
    if (
      event.key !== "Enter" || event.target.type !== "number" ||
      !pairedSlider(event.target)
    ) return;
    event.target.dispatchEvent(new Event("change", {bubbles: true}));
  }, true);
  document.addEventListener("focusin", function (event) {
    var target = pairedSlider(event.target);
    var spec = target && controlMap[target.id];
    if (!spec) return;
    state.activeTransform = spec[0] === "coordinateRotation" ||
      spec[0] === "point_opacity" || spec[0] === "point_size" ||
      spec[0] === "cell_percentage" ?
      "points" : "image";
    schedule();
  }, true);
  document.addEventListener("change", function (event) {
    if (
      event.target.id === "enhance-active_image" ||
      event.target.id === "enhance-active_section" ||
      event.target.id === "enhance-active_roi"
    ) {
      flushControlCommit();
      finishInteraction();
      state.controlsHeld = true;
      var heldViewKey = state.viewKey;
      window.setTimeout(function () {
        if (state.viewKey === heldViewKey) state.controlsHeld = false;
      }, 1000);
    }
    if (event.target.id === "enhance-active_image") {
      state.activeTransform = "image";
      schedule();
    }
    var target = pairedSlider(event.target);
    if (!target) return;
    if (target.id === state.releaseGuardId) {
      event.stopImmediatePropagation();
      return;
    }
    if (state.controlsHeld) {
      event.stopImmediatePropagation();
      return;
    }
    if (target !== event.target) syncSliderControl(event.target, target);
    beginInteraction();
    if (!consumeControl(target)) return;
    event.stopImmediatePropagation();
    if (!state.dragging) finishInteraction();
  }, true);
  document.addEventListener("click", function (event) {
    if (
      !event.target.closest ||
      !event.target.closest(".spatial-coordinate-control, .spatial-image-nudge")
    ) {
      if (state.interacting || state.dragging) finishInteraction();
      else flushControlCommit();
    }
    if (event.target.closest && event.target.closest("#enhance-reset_align")) {
      flushControlCommit();
      finishInteraction();
      return;
    }
    if (
      event.target.closest &&
      event.target.closest("#enhance-reset_coordinate_transform")
    ) {
      flushControlCommit();
      finishInteraction();
      return;
    }
    var button = event.target.closest &&
      event.target.closest(".spatial-image-nudge button[data-target]");
    if (!button) return;
    beginInteraction();
    var target = document.getElementById(button.dataset.target);
    if (!target) return;
    target.value = finite(target.value, 0) +
      finite(button.dataset.delta, 0) * finite(target.step, 1);
    target.dispatchEvent(new Event("input", {bubbles: true}));
    target.dispatchEvent(new Event("change", {bubbles: true}));
    finishInteraction();
  }, true);
  document.addEventListener("pointerup", finishInteraction, true);
  document.addEventListener("pointercancel", finishInteraction, true);
  document.addEventListener("touchcancel", finishInteraction, true);
  document.addEventListener("mouseup", finishInteraction, true);
  document.addEventListener("focusout", function (event) {
    if (!pairedSlider(event.target)) return;
    window.setTimeout(function () {
      if (!pairedSlider(document.activeElement)) finishInteraction();
    }, 0);
  }, true);
  window.addEventListener("blur", finishInteraction);
  document.addEventListener("toggle", function (event) {
    if (
      event.target.matches &&
      event.target.matches(".builder-viewer-spatial-alignment[open]")
    ) {
      schedule();
    }
  }, true);
  function updateHover() {
    state.hoverFrame = 0;
    var node = canvas(), scene = state.scene, point = state.hoverPoint;
    if (
      !node ||
      node !== state.hoverNode ||
      !scene ||
      !scene.available ||
      !point
    ) return;
    var tip = document.getElementById(node.id + "-tooltip");
    if (!tip) return;
    if (state.region.drawing) {
      tip.hidden = true;
      return;
    }
    var rect = node.getBoundingClientRect(), best = -1, bestDistance = 64;
    var pointerX = point.clientX - rect.left;
    var pointerY = point.clientY - rect.top;
    for (var i = 0; i < state.screenPoints.length; i += 1) {
      var at = state.screenPoints[i];
      if (!at) continue;
      var distance = Math.pow(at.x - pointerX, 2) +
        Math.pow(at.y - pointerY, 2);
      if (distance < bestDistance) { bestDistance = distance; best = i; }
    }
    if (best < 0) { tip.hidden = true; return; }
    tip.textContent = scene.points.barcode[best] + " · " + scene.points.group[best] +
      " · " + scene.points.count[best] + " sampled cells";
    tip.style.left = pointerX + "px";
    tip.style.top = pointerY + "px";
    tip.hidden = false;
  }
  function setupCanvasHover(node) {
    if (node.dataset.builderSpatialHover === "true") return;
    node.dataset.builderSpatialHover = "true";
    node.addEventListener("click", function (event) {
      if (!state.scene || state.scene.layout !== "separate") return;
      var rect = node.getBoundingClientRect();
      var x = event.clientX - rect.left, y = event.clientY - rect.top;
      var panel = state.roiPanels.find(function (candidate) {
        return x >= candidate.left && x <= candidate.right &&
          y >= candidate.top && y <= candidate.bottom;
      });
      if (panel && window.Shiny) {
        Shiny.setInputValue("builder_spatial_roi_select", {
          roi: panel.roi,
          dataset: state.scene.dataset,
          snapshotIdentity: state.scene.snapshotIdentity,
          section: state.scene.section,
          viewKey: state.scene.viewKey,
          generation: state.scene.generation,
          nonce: Date.now(),
        }, {priority: "event"});
      }
    });
    node.addEventListener("pointermove", function (event) {
      state.hoverNode = node;
      state.hoverPoint = {clientX: event.clientX, clientY: event.clientY};
      if (!state.hoverFrame) {
        state.hoverFrame = window.requestAnimationFrame(updateHover);
      }
    });
    node.addEventListener("pointerleave", function () {
      if (state.hoverNode !== node) return;
      state.hoverNode = null;
      state.hoverPoint = null;
      if (state.hoverFrame) window.cancelAnimationFrame(state.hoverFrame);
      state.hoverFrame = 0;
      var tip = document.getElementById(node.id + "-tooltip");
      if (tip) tip.hidden = true;
    });
  }
  window.addEventListener("resize", schedule);
  if (window.jQuery) {
    window.jQuery(document).on(
      "change.builderSpatialCanvas input.builderSpatialCanvas",
      Object.keys(controlMap).map(function (id) { return "#" + id; }).join(","),
      function (event) {
        if (event.originalEvent) return;
        var target = event.currentTarget;
        if (window.jQuery(target).data("immediate") || state.controlsHeld) return;
        beginInteraction();
        if (!consumeControl(target)) return;
        event.stopImmediatePropagation();
        if (state.dragging) return;
        if (state.syntheticFinishTimer) {
          window.clearTimeout(state.syntheticFinishTimer);
          state.syntheticFinishTimer = 0;
        }
        if (event.type === "change") {
          state.syntheticFinishTimer = window.setTimeout(function () {
            state.syntheticFinishTimer = 0;
            finishInteraction();
          }, 0);
        } else {
          finishInteraction();
        }
      }
    );
  }
  if (window.Shiny) {
    Shiny.addCustomMessageHandler("builder_spatial_canvas_scene", setScene);
    Shiny.addCustomMessageHandler("builder_region_draft_confirmed", function (nonce) {
      if (state.region.draftNonce === nonce) {
        resetRegionDraft();
        schedule();
        updateRegionPanel();
      }
    });
    if (window.jQuery) {
      window.jQuery(document).on("shiny:value", function (event) {
        if (event.name === "builder_region_review") schedule();
      });
    }
    Shiny.addCustomMessageHandler("builder_spatial_canvas_clear", function (message) {
      // Another data set is open, so the section chosen here never arrives.
      if (state.request && message && message.dataset &&
          message.dataset !== state.request.dataset) {
        state.request = null;
      }
      var generation = finite(message && message.generation, -1);
      if (generation < state.generation) return;
      if (
        message && message.viewKey && state.viewKey &&
        message.viewKey !== state.viewKey && generation <= state.generation
      ) return;
      state.retiredGeneration = Math.max(state.retiredGeneration, generation);
      state.generation = Math.max(state.generation, generation);
      clear();
    });
  }
  if (window.PerformanceObserver) {
    try {
      new PerformanceObserver(function (list) {
        window.__builderSpatialCanvasMetrics.longTasks += list.getEntries().length;
      }).observe({entryTypes: ["longtask"]});
    } catch (error) { /* long-task observation is optional */ }
  }
}());
