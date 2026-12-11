import assert from 'node:assert/strict';
import { ticked, tocked } from './output/Main/index.js';

assert.equal(ticked, 7);
assert.equal(tocked, 25);
