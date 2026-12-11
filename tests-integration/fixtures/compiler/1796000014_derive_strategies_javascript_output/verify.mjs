import assert from 'node:assert/strict';

import { report as lines } from './output/Main/index.js';

assert.deepEqual(lines, [
  '-- derive newtype: user ids as hash map keys',
  '[1,2,3]',
  '(Just 5)',
  '2',
  '-- derive via: monoids from wrappers',
  '10',
  '42',
  '9',
  '(Tuple true 0)',
  '-- derive newtype on a parameterised newtype',
  '["ada!","grace!"]',
  '3',
  '-- derive newtype for a monad with a functional dependency',
  '13',
  '-- standalone derive via with a constraint',
  '42',
  '3.5',
]);
