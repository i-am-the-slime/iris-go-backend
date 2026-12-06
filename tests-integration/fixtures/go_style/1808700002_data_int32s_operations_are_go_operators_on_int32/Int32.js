export const fromIntImpl = (int) => int | 0;

export const toIntImpl = (int32) => int32;

export const toNumberImpl = (int32) => int32;

export const toUnsignedNumberImpl = (int32) => int32 >>> 0;

export const equalImpl = (left, right) => left === right;

export const topImpl = 2147483647;

export const bottomImpl = -2147483648;

export const addImpl = (left, right) => (left + right) | 0;

export const multiplyImpl = (left, right) => Math.imul(left, right);

export const subtractImpl = (left, right) => (left - right) | 0;

export const degreeImpl = (int32) => Math.min(Math.abs(int32), 2147483647);

export const divideImpl = (dividend, divisor) => {
  if (divisor === 0) return 0;
  const quotient = divisor > 0 ? Math.floor(dividend / divisor) : -Math.floor(dividend / -divisor);
  return quotient | 0;
};

export const moduloImpl = (dividend, divisor) => {
  if (divisor === 0) return 0;
  const size = Math.abs(divisor);
  return (((dividend % size) + size) % size) | 0;
};

export const andImpl = (left, right) => left & right;

export const orImpl = (left, right) => left | right;

export const xorImpl = (left, right) => left ^ right;

export const shiftLeftImpl = (int32, count) => int32 << count;

export const shiftRightImpl = (int32, count) => int32 >> count;

export const zeroFillShiftRightImpl = (int32, count) => (int32 >>> count) | 0;

export const rotateLeftImpl = (int32, count) => (int32 << count) | (int32 >>> (32 - count));

export const complementImpl = (int32) => ~int32;

export const popCountImpl = (int32) => {
  const pairs = int32 - ((int32 >>> 1) & 0x55555555);
  const nibbles = (pairs & 0x33333333) + ((pairs >>> 2) & 0x33333333);
  return (Math.imul((nibbles + (nibbles >>> 4)) & 0x0f0f0f0f, 0x01010101) >>> 24);
};
