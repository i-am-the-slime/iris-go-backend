export const describe = (color) => `rgba(${color.r},${color.g},${color.b},${color.a})`;
export const brighter = (color) => ({ r: color.r + 10, g: color.g + 10, b: color.b + 10, a: color.a });
export const totalJoins = (strokes) => strokes.reduce((total, stroke) => total + stroke.join, 0);
export const scaled = (count) => (factor) => Math.trunc(Math.fround(count * Math.fround(factor)));
let kept = 0;
export const remember = (count) => () => { kept = count; };
export const remembered = () => kept;
