import assert from 'node:assert/strict';
import { total, product, wrapped, summed, users, sameUser } from './output/Main/index.js';

assert.equal(total, '3');
assert.equal(product, '12');
assert.deepEqual(wrapped, [2, 3]);
assert.equal(summed, 42);
assert.equal(users, '42');
assert.equal(sameUser, true);
