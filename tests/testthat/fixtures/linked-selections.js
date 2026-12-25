const assert = require('assert/strict');
const src = require('fs').readFileSync(process.argv[2], 'utf8');
const window = {};
eval(src.replace('  window.CBSelections = {',
  '  window.test = {encode,decode,combine,materialize,idKey}; window.CBSelections = {'));
const {encode,decode,combine,materialize,idKey} = window.test;
const a = new Uint8Array([5,1]), b = new Uint8Array([3,0]);
assert.deepEqual(decode(encode(a),9),a);
assert.throws(() => decode(encode(a),8));
assert.throws(() => decode(encode(new Uint8Array([1,2])),9));
assert.deepEqual([...combine(a,b,'Union',9)],[7,1]);
assert.deepEqual([...combine(a,b,'Intersection',9)],[1,0]);
assert.deepEqual([...combine(a,b,'Complement',9)],[250,0]);
assert.deepEqual([...combine(a,b,'Difference',9)],[4,1]);
assert.throws(() => combine(a,b,'Unknown',9));
assert.notEqual(idKey({cells:'a',order:'x'}),idKey({cells:'a',order:'y'}));
(async () => {
  assert.deepEqual([...await materialize(a,()=>{})],[0,2,8]);
  const big = new Uint8Array(Math.ceil(1306127/8));
  big[big.length-1] = 64;
  assert.deepEqual([...await materialize(decode(encode(big),1306127),()=>{})],[1306126]);
  console.log('PASS saved selections');
})().catch(err => {console.error(err); process.exitCode = 1;});
