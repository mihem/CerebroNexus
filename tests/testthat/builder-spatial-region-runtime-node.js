"use strict";

// Drives the region drawing of builder-spatial-canvas.js against a minimal DOM:
// a shape is clicked on the screen positions of known points, and the polygon
// sent to Shiny must come back in those points' raw coordinates, whatever
// rotation and scale the canvas applies to the points.

const fs = require("fs");
const path = require("path");
const vm = require("vm");

const inputs = [];
const custom = {};
const frames = [];
const arcs = [];
const nativeHandlers = {};
const canvasHandlers = {};

const context = new Proxy(
  {
    measureText: function (value) {
      return {width: String(value).length * 6};
    },
    arc: function (x, y) { arcs.push({x: x, y: y}); },
  },
  {
    get: function (target, key) {
      if (!(key in target)) target[key] = function () {};
      return target[key];
    },
    set: function (target, key, value) {
      target[key] = value;
      return true;
    },
  }
);
const canvas = {
  id: "enhance-alignment_spatial_plot",
  clientWidth: 500,
  clientHeight: 400,
  width: 0,
  height: 0,
  dataset: {},
  style: {},
  getContext: function () { return context; },
  addEventListener: function (type, handler) {
    canvasHandlers[type] = canvasHandlers[type] || [];
    canvasHandlers[type].push(handler);
  },
  getBoundingClientRect: function () { return {left: 0, top: 0}; },
};
context.canvas = canvas;

function button(action) {
  const attributes = {"data-region-action": action};
  return {
    disabled: false,
    dataset: {},
    title: "Draw a region",
    classList: {toggle: function () {}},
    getAttribute: function (name) { return attributes[name]; },
    setAttribute: function (name, value) { attributes[name] = value; },
  };
}
const buttons = {};
["draw", "undo", "apply", "clear", "clear_all"].forEach(function (action) {
  buttons[action] = button(action);
});
const status = {textContent: ""};
const tooltip = {hidden: false, textContent: "", style: {}};
const panel = {
  querySelectorAll: function () {
    return Object.keys(buttons).map(function (key) { return buttons[key]; });
  },
};
const elements = {
  "enhance-alignment_spatial_plot": canvas,
  "enhance-alignment_spatial_plot-tooltip": tooltip,
  "builder-region-panel": panel,
  "builder-region-status": status,
};

global.document = {
  activeElement: null,
  getElementById: function (id) { return elements[id] || null; },
  addEventListener: function (type, handler) {
    nativeHandlers[type] = nativeHandlers[type] || [];
    nativeHandlers[type].push(handler);
  },
  createElement: function () { return {}; },
};
global.performance = {now: function () { return 10; }};
global.window = {
  devicePixelRatio: 1,
  addEventListener: function () {},
  requestAnimationFrame: function (callback) {
    frames.push(callback);
    return frames.length;
  },
  cancelAnimationFrame: function () {},
  setTimeout: function () { return 1; },
  clearTimeout: function () {},
};
global.Shiny = {
  setInputValue: function (id, value) { inputs.push({id: id, value: value}); },
  addCustomMessageHandler: function (id, handler) { custom[id] = handler; },
};
window.Shiny = global.Shiny;

const canvasSource = process.argv[2];
vm.runInThisContext(fs.readFileSync(canvasSource, "utf8"), {
  filename: canvasSource,
});

function render() {
  arcs.length = 0;
  while (frames.length) frames.shift()();
}
function press(action) {
  const target = {
    closest: function (selector) {
      return selector === "[data-region-action]" ? buttons[action] : null;
    },
  };
  nativeHandlers.click.forEach(function (handler) {
    handler({target: target});
  });
}
function clickCanvas(point, detail) {
  canvasHandlers.click.forEach(function (handler) {
    handler({clientX: point.x, clientY: point.y, detail: detail || 1});
  });
}
function regionEvents() {
  return inputs.filter(function (entry) {
    return entry.id === "builder_region_event";
  }).map(function (entry) { return entry.value; });
}

const rawPoints = [
  {x: 10, y: 10},
  {x: 90, y: 20},
  {x: 70, y: 80},
  {x: 20, y: 60},
];
function scene(overrides) {
  return Object.assign({
    available: true,
    viewKey: "view-a",
    dataset: "dataset-a",
    snapshotIdentity: "snapshot-a",
    section: "slice1",
    generation: 1,
    resetToken: 0,
    layout: "overlay",
    activeRoi: "",
    bounds: {xmin: 0, xmax: 100, ymin: 0, ymax: 100},
    regions: [],
    regionSummary: null,
    roiImages: {},
    points: {
      x: rawPoints.map(function (p) { return p.x; }),
      y: rawPoints.map(function (p) { return p.y; }),
      group: ["A", "A", "A", "A"],
      color: ["#111", "#111", "#111", "#111"],
      count: [1, 1, 1, 1],
    },
    controls: {
      coordinateRotation: 30,
      coordinateScale: 1.5,
      point_opacity: 0.85,
      point_size: 5,
      cell_percentage: 100,
    },
  }, overrides || {});
}

const out = {};

// 1. Draw on rotated, scaled points: the shape comes back in raw coordinates.
custom.builder_spatial_canvas_scene(scene());
render();
const screenPoints = arcs.slice(0, rawPoints.length).map(function (p) {
  return {x: p.x, y: p.y};
});
out.statusBefore = status.textContent;
press("draw");
out.drawingPressed = buttons.draw.getAttribute("aria-pressed");
screenPoints.forEach(function (point) { clickCanvas(point, 1); });
out.statusWhileDrawing = status.textContent;
// A click on the first point closes the shape.
clickCanvas(screenPoints[0], 1);
out.statusAfterClose = status.textContent;
press("apply");
const applied = regionEvents();
out.applied = applied.length ? applied[applied.length - 1] : null;
out.rawPoints = rawPoints;

// 2. Undo removes the last point of the shape being drawn.
custom.builder_spatial_canvas_scene(scene({generation: 2, viewKey: "view-b"}));
render();
const eventsBefore = regionEvents().length;
press("draw");
clickCanvas(screenPoints[0], 1);
clickCanvas(screenPoints[1], 1);
press("undo");
out.statusAfterUndo = status.textContent;
// Fewer than three points: applying sends nothing.
press("apply");
out.eventsAfterShortApply = regionEvents().length - eventsBefore;

// 3. Stored regions are shown with their summary and can be cleared.
custom.builder_spatial_canvas_scene(scene({
  generation: 3,
  viewKey: "view-b",
  regions: [{
    x: rawPoints.map(function (p) { return p.x; }),
    y: rawPoints.map(function (p) { return p.y; }),
  }],
  regionSummary: {kept: 1250, total: 5020, sectionKept: 1250, sectionTotal: 5020},
}));
render();
out.statusStored = status.textContent;
out.clearEnabled = !buttons.clear.disabled;
press("clear");
const afterClear = regionEvents();
out.clearEvent = afterClear[afterClear.length - 1];
press("clear_all");
const afterClearAll = regionEvents();
out.clearAllEvent = afterClearAll[afterClearAll.length - 1];

// 4. Separate ROI panels and single ROIs have no raw coordinates to draw on.
custom.builder_spatial_canvas_scene(scene({
  generation: 4,
  viewKey: "view-c",
  layout: "separate",
}));
render();
const separateBefore = regionEvents().length;
press("draw");
out.drawingInSeparate = buttons.draw.getAttribute("aria-pressed");
out.statusSeparate = status.textContent;
out.drawDisabledInSeparate = buttons.draw.disabled;
custom.builder_spatial_canvas_scene(scene({
  generation: 5,
  viewKey: "view-d",
  activeRoi: "A",
}));
render();
out.drawDisabledInRoi = buttons.draw.disabled;
out.separateEvents = regionEvents().length - separateBefore;

// 5. Drawing hides the hover tooltip, ignores duplicate double-click vertices,
//    clarifies replacing a stored region, and Escape discards drafts only.
custom.builder_spatial_canvas_scene(scene({
  generation: 6,
  viewKey: "view-e",
  regions: [{
    x: rawPoints.map(function (p) { return p.x; }),
    y: rawPoints.map(function (p) { return p.y; }),
  }],
  regionSummary: {kept: 1250, total: 5020, sectionKept: 1250, sectionTotal: 5020},
}));
render();
tooltip.hidden = false;
press("draw");
out.tooltipHiddenWhileDrawing = tooltip.hidden;
clickCanvas(screenPoints[0], 1);
clickCanvas(screenPoints[1], 1);
clickCanvas(screenPoints[2], 1);
// Double-click at the third vertex: detail=1 repeats the vertex and is ignored,
// then detail=2 closes a 3-vertex polygon.
clickCanvas(screenPoints[2], 1);
clickCanvas(screenPoints[2], 2);
out.statusReplacingStored = status.textContent;
const beforeEscape = regionEvents().length;
nativeHandlers.keydown.forEach(function (handler) {
  handler({key: "Escape", target: {tagName: "BODY"}});
});
out.statusAfterEscape = status.textContent;
out.eventsAfterEscape = regionEvents().length - beforeEscape;
press("draw");
clickCanvas(screenPoints[0], 1);
clickCanvas(screenPoints[1], 1);
clickCanvas(screenPoints[2], 1);
clickCanvas(screenPoints[2], 1);
clickCanvas(screenPoints[2], 2);
press("apply");
const dblApplied = regionEvents();
out.doubleClickVertexCount = dblApplied[dblApplied.length - 1].polygons[0].x.length;

// 6. Undoing a closed shape after leaving draw mode resumes drawing so the
//    status text and Escape stay in sync with the reopened vertices.
custom.builder_spatial_canvas_scene(scene({
  generation: 7,
  viewKey: "view-f",
}));
render();
press("draw");
clickCanvas(screenPoints[0], 1);
clickCanvas(screenPoints[1], 1);
clickCanvas(screenPoints[2], 1);
clickCanvas(screenPoints[2], 2);
press("draw");
out.drawingBeforeUndo = buttons.draw.getAttribute("aria-pressed");
press("undo");
out.drawingAfterUndo = buttons.draw.getAttribute("aria-pressed");
out.statusAfterReopenUndo = status.textContent;
nativeHandlers.keydown.forEach(function (handler) {
  handler({key: "Escape", target: {tagName: "BODY"}});
});
out.applyDisabledAfterUndoEscape = buttons.apply.disabled;

// 7. "Clear" straight after "Create subset", before the cut has come back,
//    must reach the server; a shape that was only drawn must not.
function drawTriangle(from) {
  press("draw");
  [0, 1, 2].forEach(function (step) {
    clickCanvas(screenPoints[(from + step) % screenPoints.length], 1);
  });
  clickCanvas(screenPoints[(from + 2) % screenPoints.length], 2);
}
custom.builder_spatial_canvas_scene(scene({generation: 8, viewKey: "view-g"}));
render();
let mark = regionEvents().length;
drawTriangle(0);
press("clear");
out.clearOfDraft = regionEvents().slice(mark).map(function (e) { return e.action; });
drawTriangle(0);
press("apply");
press("clear");
out.clearWhileWaiting = regionEvents().slice(mark).map(function (e) { return e.action; });

// 8. A shape started while the worker cuts the applied one stays when the cut
//    comes back.
function storedTriangle(generation) {
  return scene({
    generation: generation,
    viewKey: "view-g",
    regions: [{
      x: rawPoints.slice(0, 3).map(function (p) { return p.x; }),
      y: rawPoints.slice(0, 3).map(function (p) { return p.y; }),
    }],
    regionSummary: {kept: 3, total: 4, sectionKept: 3, sectionTotal: 4},
  });
}
drawTriangle(0);
press("apply");
press("draw");
clickCanvas(screenPoints[3], 1);
clickCanvas(screenPoints[0], 1);
custom.builder_spatial_canvas_scene(storedTriangle(9));
render();
out.statusDrawingOn = status.textContent;
press("clear");
custom.builder_spatial_canvas_scene(scene({generation: 10, viewKey: "view-g"}));
render();
drawTriangle(0);
press("apply");
custom.builder_region_waiting({waiting: true});
out.statusWhileCutting = status.textContent;
press("draw");
out.statusDrawingWhileCutting = status.textContent;
press("draw");
custom.builder_region_waiting({waiting: false});
out.statusAfterFailedCut = status.textContent;
custom.builder_spatial_canvas_scene(storedTriangle(11));
render();
out.statusAppliedBack = status.textContent;

// 9. The subset preview shows every kept cell however the points are turned and
//    scaled, and drawing again goes back to all cells.
function option(value) {
  const attributes = {};
  return {
    value: value,
    setAttribute: function (name, value) { attributes[name] = value; },
    getAttribute: function (name) { return attributes[name]; },
    remove: function () { options.splice(options.indexOf(this), 1); },
    after: function (added) {
      added.subset = true;
      options.splice(options.indexOf(this) + 1, 0, added);
    },
  };
}
const options = [option("slice1"), option("spatial")];
const select = {
  id: "enhance-active_section",
  tagName: "SELECT",
  value: "slice1",
  dataset: {},
  options: options,
  querySelectorAll: function () {
    return options.filter(function (option) { return option.subset; });
  },
  querySelector: function (query) {
    return options.find(function (option) {
      return query.indexOf("data-builder-subset") >= 0
        ? option.subset
        : query.indexOf(option.value) >= 0;
    }) || null;
  },
};
// "Separate ROIs" is a view of the whole section; the choice goes to the server.
const roiMenu = {
  id: "enhance-active_roi",
  tagName: "SELECT",
  value: "",
  changes: 0,
  dispatchEvent: function () { this.changes += 1; },
};
document.querySelector = function (query) {
  return /active_roi/.test(query) ? roiMenu : select;
};
document.createElement = function () {
  const parts = [];
  return Object.assign(option(""), {
    parts: parts,
    addEventListener: function () {},
    appendChild: function (part) { parts.push(part.textContent); },
  });
};
const kept = [{x: 84, y: 8}, {x: 92, y: 9}, {x: 88, y: 17}];
const shown = rawPoints.concat(kept);
out.previewInside = [[0, 1], [30, 1], [90, 1], [180, 1], [0, 2], [90, 2]].map(function (turn, index) {
  custom.builder_spatial_canvas_scene(scene({
    generation: 12 + index,
    viewKey: "turn-" + index,
    regions: [{x: [80, 95, 95, 80], y: [5, 5, 20, 20]}],
    regionSummary: {kept: 3, total: 7, sectionKept: 3, sectionTotal: 7},
    points: {
      x: shown.map(function (p) { return p.x; }),
      y: shown.map(function (p) { return p.y; }),
      group: shown.map(function () { return "A"; }),
      color: shown.map(function () { return "#111"; }),
      count: shown.map(function () { return 1; }),
    },
    controls: {
      coordinateRotation: turn[0],
      coordinateScale: turn[1],
      point_opacity: 0.85,
      point_size: 5,
      cell_percentage: 100,
    },
  }));
  render();
  select.value = "__subset__:slice1";
  nativeHandlers.change.forEach(function (handler) {
    handler({target: select, stopImmediatePropagation: function () {}});
  });
  render();
  return arcs.filter(function (p) {
    return p.x >= 0 && p.x <= canvas.clientWidth && p.y >= 0 && p.y <= canvas.clientHeight;
  }).length;
});
press("draw");
render();
out.pointsWhileDrawingAgain = window.__builderSpatialCanvasMetrics.visiblePoints;
out.sectionWhileDrawingAgain = select.value;

// 10. A page built after the scene arrived shows the stored subset as well.
const rows = [];
elements["builder-region-subset-list"] = {
  dataset: {},
  innerHTML: "",
  appendChild: function (row) { rows.push(row); },
};
custom.builder_region_waiting({waiting: false});
custom.builder_region_waiting({waiting: false});
out.rowsInNewList = rows.length;

// 11. A stored subset stays in the menu while another section is shown, and
//     choosing it there asks for its section and then opens the subset.
function choose(value) {
  let stopped = false;
  select.value = value;
  nativeHandlers.change.forEach(function (handler) {
    handler({
      target: select,
      stopImmediatePropagation: function () { stopped = true; },
    });
  });
  return {value: select.value, reachesShiny: !stopped};
}
const values = function () {
  return options.map(function (entry) { return entry.value; });
};
function otherSection(generation, more) {
  return scene(Object.assign({
    generation: generation,
    viewKey: "spatial",
    section: "spatial",
    regionSections: ["slice1"],
  }, more));
}
choose("spatial");
custom.builder_spatial_canvas_scene(otherSection(18));
render();
out.menuInOtherSection = values();
out.subsetLabel = options[1].textContent;
// A section with cells of its own can have its own region.
out.drawEnabledInOtherSection = !buttons.draw.disabled;
// One that shows the same cells cannot, but the region can be cleared there.
const elsewhereBefore = regionEvents().length;
rows.length = 0;
custom.builder_spatial_canvas_scene(otherSection(18, {
  regionSummary: {kept: 3, total: 7},
  regionLockedBy: ["slice1", "slice9"],
}));
render();
out.statusElsewhere = status.textContent;
// Each region has its row, and only its own section can delete it alone.
out.rowsElsewhere = rows.map(function (row) { return row.parts; });
out.drawDisabledElsewhere = buttons.draw.disabled;
out.drawTitleElsewhere = buttons.draw.title;
press("draw");
clickCanvas({x: 250, y: 200}, 1);
out.drawingElsewhere = buttons.draw.getAttribute("aria-pressed");
out.clearEnabledElsewhere = !buttons.clear.disabled;
press("clear");
out.eventsElsewhere = regionEvents().slice(elsewhereBefore)
  .map(function (e) { return e.action; });
out.choosingFromOtherSection = choose("__subset__:slice1");
custom.builder_spatial_canvas_clear({generation: 18});
custom.builder_spatial_canvas_scene(scene({
  generation: 19,
  viewKey: "view-g",
  regions: [{x: [80, 95, 95, 80], y: [10, 10, 30, 30]}],
  regionSections: ["slice1"],
}));
render();
out.shownAfterSwitchingBack = select.value;
out.pointsAfterSwitchingBack = window.__builderSpatialCanvasMetrics.visiblePoints;

// A section without a preview keeps the entry, a removed region does not.
choose("spatial");
custom.builder_spatial_canvas_scene({
  available: false,
  generation: 20,
  viewKey: "spatial",
  dataset: "dataset-a",
  section: "spatial",
  regionSections: ["slice1"],
});
render();
out.menuWithoutPreview = values();
custom.builder_spatial_canvas_scene(otherSection(21, {regionSections: []}));
render();
out.menuAfterClearing = values();
out.drawEnabledAfterClearing = !buttons.draw.disabled;
out.drawTitleAfterClearing = buttons.draw.title;

// While another data set comes in, the menu can lack the section on screen.
options.splice(0, options.length, option("elsewhere"));
select.value = "elsewhere";
custom.builder_spatial_canvas_scene(storedTriangle(22));
custom.builder_spatial_canvas_scene(Object.assign(storedTriangle(23), {
  regions: [{x: [80, 95, 95, 80], y: [10, 10, 30, 30]}],
}));
render();
out.menuWithoutItsSection = {values: values(), selected: select.value};

// 12. The menu names what is on screen, whatever was chosen in between.
function stored(generation, more) {
  return Object.assign(storedTriangle(generation), {
    regions: [{x: [80, 95, 95, 80], y: [10, 10, 30, 30]}],
    regionSections: ["slice1"],
  }, more);
}
function onScreen() {
  render();
  return [select.value, window.__builderSpatialCanvasMetrics.visiblePoints];
}
const asked = function () {
  const sent = inputs.filter(function (entry) {
    return entry.id === "builder_region_open";
  });
  return sent.length ? sent[sent.length - 1].value : null;
};
const physical = option("trekker");
physical.textContent = "Trekker physical space \u00b7 sample: S1";
options.splice(0, options.length, option("slice1"), option("spatial"), physical);
select.value = "slice1";
custom.builder_spatial_canvas_scene(stored(30));
render();
// A second choice while the first one is still on its way.
choose("spatial");
out.askedForSection = asked();
choose("__subset__:slice1");
out.askedForRegion = asked();
custom.builder_spatial_canvas_clear({generation: 30});
custom.builder_spatial_canvas_scene(otherSection(31));
custom.builder_spatial_canvas_clear({generation: 31});
custom.builder_spatial_canvas_scene(stored(32));
out.secondChoiceWins = onScreen();
// Separate ROIs cannot show the region, so the menu names the section.
custom.builder_spatial_canvas_clear({generation: 32});
custom.builder_spatial_canvas_scene(stored(33, {layout: "separate", viewKey: "s"}));
render();
out.menuInSeparateRois = select.value;
roiMenu.value = "__separate__";
out.subsetFromSeparateRois = choose("__subset__:slice1").reachesShiny;
out.switchesToAllRois = [roiMenu.value, roiMenu.changes];
custom.builder_spatial_canvas_clear({generation: 33});
custom.builder_spatial_canvas_scene(stored(34));
out.afterAllRois = onScreen();
// All cells of the section stay on screen when the view comes back.
choose("slice1");
custom.builder_spatial_canvas_clear({generation: 34});
custom.builder_spatial_canvas_scene(stored(35));
out.plainSectionStays = onScreen();
// Another sample: nothing chosen before may open there.
choose("__subset__:slice1");
choose("spatial");
choose("__subset__:slice1");
nativeHandlers.change.forEach(function (handler) {
  handler({target: {tagName: "SELECT", id: "enhance-active_sample", value: "S2"}});
});
custom.builder_spatial_canvas_clear({generation: 35});
custom.builder_spatial_canvas_scene(stored(36));
out.afterSampleSwitch = onScreen();
// The region is chosen while its section still loads in "Separate ROIs".
function chooseRoi(value) {
  roiMenu.value = value;
  nativeHandlers.change.forEach(function (handler) {
    handler({target: roiMenu, stopImmediatePropagation: function () {}});
  });
}
const separate = {layout: "separate", viewKey: "s"};
const sentRois = function () {
  return inputs.filter(function (entry) {
    return entry.id === "builder_spatial_roi_view";
  }).map(function (entry) { return entry.value; });
};
custom.builder_spatial_canvas_scene(otherSection(40));
render();
choose("slice1");
roiMenu.changes = 0;
choose("__subset__:slice1");
out.asksForAllRoisAtOnce = roiMenu.changes;
custom.builder_spatial_canvas_scene(stored(41, separate));
out.regionStillComing = onScreen()[0];
custom.builder_spatial_canvas_clear({generation: 41});
custom.builder_spatial_canvas_scene(stored(42));
out.regionAfterLoading = onScreen();
// The same with "Separate ROIs" chosen just before.
chooseRoi("__separate__");
choose("__subset__:slice1");
custom.builder_spatial_canvas_scene(stored(43, separate));
custom.builder_spatial_canvas_scene(stored(44));
out.regionAfterSeparateRois = onScreen();
// A single ROI chosen last wins over a region that is still coming.
choose("slice1");
chooseRoi("__separate__");
choose("__subset__:slice1");
chooseRoi("R1");
custom.builder_spatial_canvas_scene(stored(45, {activeRoi: "R1", viewKey: "r"}));
chooseRoi("");
custom.builder_spatial_canvas_scene(stored(46));
out.sectionAfterSingleRoi = onScreen();
out.sentRois = sentRois();
// The first of three quick choices comes in when the third one is made.
choose("spatial");
custom.builder_spatial_canvas_scene(otherSection(47));
render();
choose("slice1");
choose("spatial");
choose("__subset__:slice1");
custom.builder_spatial_canvas_scene(stored(48));
custom.builder_spatial_canvas_scene(otherSection(49));
custom.builder_spatial_canvas_scene(stored(50));
out.thirdChoiceWins = onScreen();
// Once all cells are wanted again, a new scene does not bring the region back.
press("draw");
press("draw");
custom.builder_spatial_canvas_scene(stored(51));
out.allCellsStay = onScreen();
// The server opens the section anew, for example from a Project: a region chosen
// before does not come back with "All ROIs".
choose("spatial");
custom.builder_spatial_canvas_scene(otherSection(52));
choose("__subset__:slice1");
custom.builder_spatial_canvas_scene(stored(53));
custom.builder_spatial_canvas_scene(stored(54, separate));
chooseRoi("");
custom.builder_spatial_canvas_scene(stored(55));
out.sectionOpenedAnew = onScreen();
// Slow connection: the region is chosen twice before the first scene comes.
choose("spatial");
custom.builder_spatial_canvas_scene(otherSection(56));
render();
choose("__subset__:slice1");
chooseRoi("__separate__");
choose("__subset__:slice1");
custom.builder_spatial_canvas_scene(stored(57));
custom.builder_spatial_canvas_scene(stored(58, separate));
custom.builder_spatial_canvas_scene(stored(59));
out.regionChosenTwice = onScreen();
// A section chosen just before another data set is opened never arrives.
choose("spatial");
custom.builder_spatial_canvas_clear({generation: 59, dataset: "dataset-b"});
custom.builder_spatial_canvas_scene(stored(60));
render();
choose("__subset__:slice1");
out.regionAfterOtherDataset = onScreen();
// A section that the next sample does not have is refused without an answer.
choose("trekker");
custom.builder_spatial_canvas_scene(stored(61));
render();
options.splice(options.indexOf(physical), 1);
choose("__subset__:slice1");
out.regionAfterRefusal = onScreen();
options.push(physical);
// The Trekker section has another name in the menu than in the data.
custom.builder_spatial_canvas_scene(otherSection(62, {
  regionSections: ["trekker"],
  regionLockedBy: ["trekker"],
}));
render();
out.trekkerNames = [
  options[options.length - 1].textContent,
  buttons.draw.title,
  buttons.clear.title,
];
custom.builder_spatial_canvas_scene(otherSection(63));
render();
out.clearTitleAgain = buttons.clear.title;

console.log(JSON.stringify(out));
