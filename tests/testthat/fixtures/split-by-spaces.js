const assert = require('assert'), fs = require('fs');
const source = fs.readFileSync(process.argv[2], 'utf8');
const start = source.indexOf('  function finiteRange(');
const end = source.indexOf('  function stashSingleState(');
assert(start > 0 && end > start, 'split builder not found');
var D = { n: 6 }, spaceById = {}, cap = 0, singleActive = null;
const document = { getElementById: () => null, querySelectorAll: () => [] };
function $() { return null; }
function panelCap() { return cap; }
function keysArePositional() { return true; }
function alignedRows() { return null; }
eval(source.slice(start, end));

function space(id) {
  const s = {
    id, label: id, x: Float32Array.from([0, 1, 2, 3, 4, 5]),
    y: Float32Array.from([5, 4, 3, 2, 1, 0]), xRange: [], yRange: []
  };
  spaceById[id] = s;
  return s;
}
function built(ids) {
  return { spaces: ids.slice(), modes: Object.fromEntries(ids.map(i => [i, 'mode:' + i])) };
}
const data = { split: { column: 'grp', levels: ['a', 'b'], codes: [1, 0, -1, 1, 0, 1], max_panels: 12 } };

var out = (space('s'), applySplitSpaces(data, built(['s'])));
// A reference panel (every cell, coloured by the split column) comes first,
// then the whole projection, then one panel per level.
assert.deepStrictEqual(out.spaces,
  ['s::split:ref', 's::split:all', 's::split:0', 's::split:1', 's::split:2']);
const ref = spaceById['s::split:ref'];
assert.strictEqual(ref._splitRef, true);
assert.strictEqual(ref._cells, null);
assert.strictEqual(ref.label, 'grp \u00b7 6 cells');
assert.strictEqual(out.modes['s::split:ref'], '__split_ref__');
assert.deepStrictEqual(Array.from(D.cat_extra.__split_ref__.values), [1, 0, -1, 1, 0, 1]);
assert.deepStrictEqual(D.cat_extra.__split_ref__.levels, ['a', 'b']);
assert.strictEqual(spaceById['s'], undefined);
assert.strictEqual(spaceById['s::split:all']._cells, null);
assert.strictEqual(spaceById['s::split:all'].label, 'All cells \u00b7 6 cells');
assert.strictEqual(out.modes['s::split:all'], 'mode:s');
assert.strictEqual(spaceById['s::split:all']._unitArrays, spaceById['s::split:0']._unitArrays);
assert.strictEqual(spaceById['s::split:all'].x, spaceById['s::split:0'].x);
assert.deepStrictEqual(Array.from(spaceById['s::split:0']._cells), [1, 4]);
assert.deepStrictEqual(Array.from(spaceById['s::split:1']._cells), [0, 3, 5]);
assert.deepStrictEqual(Array.from(spaceById['s::split:2']._cells), [2]);
assert.strictEqual(spaceById['s::split:2'].label, 'N/A \u00b7 1 cells');
assert.strictEqual(out.modes['s::split:1'], 'mode:s');
// One shared axis range and one shared pair of unit arrays.
assert.deepStrictEqual(spaceById['s::split:0'].xRange, [0, 5]);
assert.strictEqual(spaceById['s::split:0']._unitArrays, spaceById['s::split:1']._unitArrays);
assert.strictEqual(spaceById['s::split:0'].x, spaceById['s::split:1'].x);

// Several spaces (separate gene panels): (whole + levels) x spaces, capped.
spaceById = {}; space('g1'); space('g2');
out = applySplitSpaces(data, built(['g1', 'g2']));
assert.strictEqual(out.spaces.length, 9);
assert.strictEqual(spaceById['g1::split:all'].label, 'g1 \u00b7 All cells \u00b7 6 cells');
assert.strictEqual(spaceById['g1::split:0'].label, 'g1 \u00b7 a \u00b7 2 cells');
spaceById = {}; space('g1'); space('g2');
cap = 2;
out = applySplitSpaces(data, built(['g1', 'g2']));
assert.deepStrictEqual(out.spaces, ['g1::split:ref', 'g1::split:all', 'g1::split:0', 'g2::split:all', 'g2::split:0']);
cap = 4;
spaceById = {}; space('s');
out = applySplitSpaces(data, built(['s']));
assert.deepStrictEqual(out.spaces, ['s::split:ref', 's::split:all', 's::split:0', 's::split:1']);
cap = 0;
// A page that already colours by the split column needs no reference panel.
spaceById = {}; space('s');
out = applySplitSpaces(data, built(['s']), { color_type: 'categorical', color_variable: 'grp' });
assert.deepStrictEqual(out.spaces, ['s::split:all', 's::split:0', 's::split:1', 's::split:2']);

// A 3-D space, missing codes or a code vector of another length: unchanged.
spaceById = {}; space('s').z = new Float32Array(6);
let plain = built(['s']);
assert.strictEqual(applySplitSpaces(data, plain), plain);
spaceById = {}; space('s');
assert.strictEqual(applySplitSpaces({}, plain), plain);
assert.strictEqual(applySplitSpaces({ split: { levels: ['a'], codes: [0] } }, plain), plain);
console.log('PASS split builder: cells by level, shared range and arrays, cap, fallbacks');

// Above the limit the first groups are drawn and the Groups field says so;
// picking one group draws just that one, and All groups draws them again.
cap = 0;
var wide = { split: { column: 'g2', levels: ['a', 'b', 'c', 'd', 'e'],
  codes: [0, 1, 2, 3, 4, 4], max_panels: 3 } };
spaceById = {}; space('s');
out = applySplitSpaces(wide, built(['s']));
assert.deepStrictEqual(out.spaces, ['s::split:ref', 's::split:all', 's::split:0', 's::split:1', 's::split:2']);
assert.strictEqual(splitGroupsSpec.total, 5);
assert.deepStrictEqual(splitGroupsSpec.shown, [0, 1, 2]);
assert.strictEqual(splitLimitNote(3, 5),
  'Showing the first 3 of 5 groups. Choose one in Groups to see it.');
setSplitPick('g2', 'e');
spaceById = {}; space('s');
out = applySplitSpaces(wide, built(['s']));
assert.deepStrictEqual(out.spaces, ['s::split:ref', 's::split:all', 's::split:4']);
// The pick belongs to its page: another page splitting by the same column
// still starts at All groups, and keeps the first page's pick for its return.
singleActive = 'other_page';
spaceById = {}; space('s');
out = applySplitSpaces(wide, built(['s']));
assert.strictEqual(out.spaces.length, 5);
assert.strictEqual(splitPick('g2'), null);
singleActive = null;
assert.strictEqual(splitPick('g2'), 'e');
// A group that is gone from the frame falls back to all.
setSplitPick('g2', 'zzz');
spaceById = {}; space('s');
out = applySplitSpaces(wide, built(['s']));
assert.strictEqual(out.spaces.length, 5);
resetSplitPick();
// Another Split by column starts again at All groups, and so does the same one
// after Split by was set to None.
setSplitPick('g2', 'e');
var other = { split: { column: 'g3', levels: ['a', 'b', 'c', 'd', 'e'],
  codes: [0, 1, 2, 3, 4, 4], max_panels: 3 } };
spaceById = {}; space('s');
out = applySplitSpaces(other, built(['s']));
assert.strictEqual(out.spaces.length, 5);
assert.strictEqual(splitPick('g2'), null);
setSplitPick('g3', 'e');
spaceById = {}; space('s');
applySplitSpaces({}, built(['s']));
spaceById = {}; space('s');
out = applySplitSpaces(other, built(['s']));
assert.strictEqual(out.spaces.length, 5);
// Within the limit the field is still described, with every group shown.
wide.split.max_panels = 100;
spaceById = {}; space('s');
out = applySplitSpaces(wide, built(['s']));
assert.strictEqual(splitGroupsSpec.total, 5);
assert.deepStrictEqual(splitGroupsSpec.shown, [0, 1, 2, 3, 4]);
// No split, no field.
spaceById = {}; space('s');
applySplitSpaces({}, built(['s']));
assert.strictEqual(splitGroupsSpec, null);
// The limits come from the bundle, with one fallback.
assert.deepStrictEqual(splitLimits(), { panels: 100, levels: 500 });
D.split_limits = { max_panels: 150, max_levels: 800 };
assert.deepStrictEqual(splitLimits(), { panels: 150, levels: 800 });
