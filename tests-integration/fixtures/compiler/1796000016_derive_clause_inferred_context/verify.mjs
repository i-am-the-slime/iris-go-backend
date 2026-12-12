import assert from 'node:assert/strict';
import { totals, sums, sameSums, wrapped, pairs } from './output/Main/index.js';

assert.equal(totals, '42 3.5');
assert.equal(sums, '6 0 "a"');
assert.equal(sameSums, true);
assert.deepEqual(wrapped, [2, 3]);
assert.equal(pairs, '(Tuple 1 "2") true');
