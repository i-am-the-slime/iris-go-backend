export const parseDigitImpl = (left, right, text) =>
  /^[0-9]$/.test(text) ? right(text.charCodeAt(0) - 48) : left("not a digit: " + text);

export const lookupImpl = (nothing, just, index, items) =>
  index < 0 || index >= items.length ? nothing : just(items[index]);

export const firstOfImpl = (first, second, pairs) => (pairs.length === 0 ? "" : first(pairs[0]));
