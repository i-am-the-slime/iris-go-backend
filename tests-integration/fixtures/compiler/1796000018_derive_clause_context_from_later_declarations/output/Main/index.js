import * as Data_Monoid from "../Data.Monoid/index.js";
import * as Data_Monoid_Additive from "../Data.Monoid.Additive/index.js";
import * as Data_Semigroup from "../Data.Semigroup/index.js";
import * as Data_Semiring from "../Data.Semiring/index.js";
import * as Data_Show from "../Data.Show/index.js";
export const Label = ($value0) => ($value1) => ({
  tag: "Label",
  _1: $value0,
  _2: $value1
});
export function showOuter(showADict) {
  return /* @__PURE__ */ showInner(showADict);
}
export function showInner(showADict) {
  return showADict;
}
export function semigroupScore(semiringADict) {
  return /* @__PURE__ */ semigroupSum(semiringADict);
}
export function monoidScore(semiringADict) {
  return /* @__PURE__ */ monoidSum(semiringADict);
}
export function showScore(showADict) {
  return /* @__PURE__ */ showSum(showADict);
}
export function semigroupSum(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.semigroupAdditive(semiringADict);
}
export function monoidSum(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.monoidAdditive(semiringADict);
}
export function showSum(showADict) {
  return showADict;
}
export function showLabelled(showADict) {
  return /* @__PURE__ */ showLabel(showADict);
}
export function showLabel(showADict) {
  return { show: ($label) => {
    if ($label.tag === "Label") {
      const { _1: name, _2: value } = $label;
      return name + ("=" + /* @__PURE__ */ Data_Show.show(showADict)(value));
    } else {
      throw new Error("Pattern match failure");
    }
  } };
}
const semigroupScoreIntDict = /* @__PURE__ */ semigroupScore(Data_Semiring.semiringInt);
const semigroupScoreIntDictAppend = /* @__PURE__ */ Data_Semigroup.append(semigroupScoreIntDict);
export const shown = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showOuter(Data_Show.showInt))(1 | 0) + (" " + (/* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showScore(Data_Show.showInt))(/* @__PURE__ */ semigroupScoreIntDictAppend(1 | 0)(/* @__PURE__ */ semigroupScoreIntDictAppend(2 | 0)(/* @__PURE__ */ Data_Monoid.mempty(/* @__PURE__ */ monoidScore(Data_Semiring.semiringInt))))) + (" " + /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showLabelled(Data_Show.showInt))({
  tag: "Label",
  _1: "x",
  _2: 2 | 0
}))));
