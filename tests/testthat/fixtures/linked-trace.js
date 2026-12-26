// Exercise the shipped functions with deterministic animation frames and time slices.
const assert = require('assert/strict');
const src = require('fs').readFileSync(process.argv[2], 'utf8');
function section(a, b) {
  const start = src.indexOf(a), end = src.indexOf(b, start);
  assert.ok(start >= 0 && end > start);
  return src.slice(start, end);
}
const rank = eval('(' + section('  function rankedClones(', '  // Keep the plot stationary.') + ')');
for (const size of [0, 1, 8, 9, 10000]) {
  const counts = Object.create(null);
  for (let i = size; i > 0; --i) counts[i * 3] = 1 + i % 17;
  const expected = Object.entries(counts).map(([id, n]) => [Number(id), n])
    .sort((a, b) => b[1] - a[1] || a[0] - b[0]).slice(0, 8);
  assert.deepStrictEqual(rank(counts), { rows: expected, distinct: size });
}
const tasks = [], frames = [], profile = {}, stats = {};
eval(section('  function selectionRowBits(', '  // ---- single-view selection summary'));
const cohort = new Set(Array.from({length: 10000}, (_, j) => j * 7));
assert.equal(selectionRowBits(cohort, 'all', 1306127), selectionRowBits(cohort, 'all'));
assert.equal(selectionRowBits(cohort, 'all', 5000), null);
assert.equal(selectionRowBits(new Set([0,2]), [2,3,7]), 'hA==');
let time = 0, singleActive = null, colorBy = 'gene', linkedHoverOn = true;
const GENE_MODE = 'gene', fmt = String, fmtVal = String;
const $ = id => id === 'cv-selprofile' ? profile : stats;
const setTimeout = fn => tasks.push(fn);
const performance = {now: () => time += 6};
const catOf = () => null, compGroupName = () => '', fieldForMode = () => null;
const D = {n: 10000, gene: {v: new Uint8Array(10000), max: 2, gene: 'X'}};
D.gene.v[0] = 255;
let sel = new Set(D.gene.v.keys());
eval(section('  var statsJob =', '  // How many of the selected cells'));
selectionStats();
assert.ok(tasks.length && stats.hidden);
sel = new Set([0, 1]);
selectionStats();
while (tasks.length) tasks.shift()();
assert.match(stats.textContent, /X mean ≈ 1.*1\/2/);
D.gene = {v: new Uint8Array(10000), max: 3, gene: 'Y'};
selectionStats();
assert.match(stats.textContent, /Y mean ≈ 0.*0\/2/);
const window = {innerWidth: 800, innerHeight: 600, addEventListener() {},
  requestAnimationFrame(fn) { return frames.push(fn); }};
let svg = null;
const document = {body: {appendChild(el) { svg = el; el.isConnected = true; }},
  querySelectorAll(selector) {
    assert.equal(selector, 'body > svg.cv-cell-trace');
    return svg ? [svg] : [];
  },
  createElementNS() { return {children: [], appendChild(el) { this.children.push(el); },
    setAttribute(k,v) {this[k] = v;}, remove() {svg = null;}}; }};
const spaceById = {a:{}, b:{}, c:{}};
const panels = Object.keys(spaceById).map((spaceId,j) => ({
  spaceId, W:100, H:100, ok:[j !== 2], canvas:{isConnected:true,
    getBoundingClientRect: () => ({width:100, height:100, left:j*200, top:10})}
}));
let hoverPanel = panels[0], hoverCell = 0, pinnedTip = {cell:null};
const pointScreenX = () => 10, pointScreenY = () => 20;
eval(section('  var paneRanks =', '  function wirePaneMove('));
let orphanRemoved = false;
svg = {remove() { orphanRemoved = true; }};
eval(section('  var traceSvg =', '  function drawHoverAll()'));
scheduleCellTrace(); scheduleCellTrace();
assert.equal(frames.length,1);
frames.shift()();
assert.equal(svg.children[1].d,'M10 30C110 30 110 30 210 30');
assert.ok(orphanRemoved);
const firstTrace = svg;
paintCellTrace();
assert.equal(svg, firstTrace);
paneRanks = new Map([['b', 1], ['a', 2]]);
assert.deepEqual(visualPanels(panels).map(p => p.spaceId), ['b', 'a', 'c']);
assert.equal(panels[0].spaceId, 'a');
paneRanks = null;
linkedHoverOn = false;
scheduleCellTrace(); frames.shift()();
assert.equal(svg,null);
// The selection overlay has its own switch and never iterates a large cohort.
const host = {addEventListener() {}, removeEventListener() {}, classList: {contains: () => false},
  getBoundingClientRect: () => ({left: 0, top: 10}), appendChild(el) {el.parentElement = this;}};
let filtered = false;
function shown(i, panel) { return !filtered || panel !== panels[1]; }
panels.forEach((p, index) => {
  p.pane = {parentElement: host, style: {}};
  p.ok = Array(100).fill(index !== 2);
});
sel = new Set(Array.from({length: 100}, (_, i) => i));
scheduleSelectionLinks(); scheduleSelectionLinks();
assert.equal(frames.length, 1);
frames.shift()();
assert.equal(linkLayer.children.length, 100);
assert.equal(linkLayer.children[0].d, 'M10 20C110 20 110 20 210 20');
// A narrow hit wins at crossings; disabled highlighting never picks a line.
linkLayer.getBoundingClientRect = host.getBoundingClientRect;
linkHits = [2, 0.25, 3].map(distance => ({
  left: 0, right: 220, top: 0, bottom: 40, curve: distance
}));
linkContext = { isPointInStroke(distance) { return distance <= this.lineWidth / 2; } };
assert.equal(nearestLink(110, 30), null);
linkedHoverOn = true;
assert.equal(nearestLink(110, 30), linkHits[1]);
assert.equal(nearestLink(300, 30), null);
// A partially visible curve must still highlight, without reconnecting a filtered lens.
window.innerWidth = 160;
hoveredLink = {cell: 0};
paintCellTrace();
assert.equal(svg.children[1].d, 'M10 30C110 30 110 30 210 30');
filtered = true;
paintCellTrace();
assert.equal(svg, null);
filtered = false;
hoveredLink = null;
window.innerWidth = 800;
// A missing or partial Path2D implementation only disables line picking.
window.Path2D = class { constructor() { throw Error('unsupported path string'); } };
paintSelectionLinks();
assert.equal(linkLayer.children.length, 100);
assert.equal(linkHits.length, 0);
delete window.Path2D;
paintSelectionLinks();
assert.equal(linkLayer.children.length, 100);
assert.equal(linkHits.length, 0);
linkContext = null;
sel = {size: 101, forEach() { throw Error('large cohort scanned'); }};
scheduleSelectionLinks(); frames.shift()();
assert.equal(linkLayer, null);
scheduleSelectionLinks();
assert.equal(frames.length, 0);
sel = new Set([0]);
filtered = true;
scheduleSelectionLinks(); frames.shift()();
assert.equal(linkLayer.children.length, 0);
selectionLinksOn = false;
scheduleSelectionLinks(); frames.shift()();
assert.equal(linkLayer, null);
console.log('PASS linked tracing and selection statistics');
