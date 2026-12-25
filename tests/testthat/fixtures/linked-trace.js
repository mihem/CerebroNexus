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
const document = {body: {appendChild(el) { svg = el; }},
  createElementNS() { return {children: [], appendChild(el) { this.children.push(el); },
    setAttribute(k,v) {this[k] = v;}, remove() {svg = null;}}; }};
const spaceById = {a:{}, b:{}, c:{}};
const panels = Object.keys(spaceById).map((spaceId,j) => ({
  spaceId, W:100, H:100, ok:[j !== 2], canvas:{isConnected:true,
    getBoundingClientRect: () => ({width:100, height:100, left:j*200, top:10})}
}));
let hoverPanel = panels[0], hoverCell = 0, pinnedTip = {cell:null};
const pointScreenX = () => 10, pointScreenY = () => 20;
eval(section('  var traceSvg =', '  function drawHoverAll()'));
scheduleCellTrace(); scheduleCellTrace();
assert.equal(frames.length,1);
frames.shift()();
assert.equal(svg.children[1].d,'M10 30C110 30 110 30 210 30');
linkedHoverOn = false;
scheduleCellTrace(); frames.shift()();
assert.equal(svg,null);
console.log('PASS linked tracing and selection statistics');
