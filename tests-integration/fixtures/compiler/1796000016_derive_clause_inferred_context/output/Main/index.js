import * as Data_Eq from "../Data.Eq/index.js";
import * as Data_Foldable from "../Data.Foldable/index.js";
import * as Data_Functor from "../Data.Functor/index.js";
import * as Data_Monoid from "../Data.Monoid/index.js";
import * as Data_Monoid_Additive from "../Data.Monoid.Additive/index.js";
import * as Data_Semigroup from "../Data.Semigroup/index.js";
import * as Data_Semiring from "../Data.Semiring/index.js";
import * as Data_Show from "../Data.Show/index.js";
import * as Data_Tuple from "../Data.Tuple/index.js";
export function semigroupTotal(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.semigroupAdditive(semiringADict);
}
export function showTotal(showADict) {
  return showADict;
}
export function semigroupSum(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.semigroupAdditive(semiringADict);
}
export function monoidSum(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.monoidAdditive(semiringADict);
}
export function eqSum(eqADict) {
  return eqADict;
}
export function showSum(showADict) {
  return showADict;
}
export function functorWrapType(functorFDict) {
  return functorFDict;
}
export function eqPair(eqADict) {
  return (eqBDict) => {
    return /* @__PURE__ */ Data_Tuple.eqTuple(eqADict)(eqBDict);
  };
}
export function showPair(showADict) {
  return (showBDict) => {
    return /* @__PURE__ */ Data_Tuple.showTuple(showADict)(showBDict);
  };
}
export function sumAll(semiringADict) {
  return (values) => {
    const $scrutinee = /* @__PURE__ */ Data_Foldable.fold(Data_Foldable.foldableArray)(/* @__PURE__ */ monoidSum(semiringADict))(/* @__PURE__ */ Data_Functor.map(Data_Functor.functorArray)((value) => value)(values));
    const total = $scrutinee;
    return total;
  };
}
const showIntDictShow = /* @__PURE__ */ Data_Show.show(Data_Show.showInt);
export const functorPair = Data_Tuple.functorTuple;
export const totals = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showTotal(Data_Show.showInt))(/* @__PURE__ */ Data_Semigroup.append(/* @__PURE__ */ semigroupTotal(Data_Semiring.semiringInt))(20 | 0)(22 | 0)) + (" " + /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showTotal(Data_Show.showNumber))(/* @__PURE__ */ Data_Semigroup.append(/* @__PURE__ */ semigroupTotal(Data_Semiring.semiringNumber))(1.5)(2)));
export const sums = /* @__PURE__ */ showIntDictShow(/* @__PURE__ */ sumAll(Data_Semiring.semiringInt)([
  1 | 0,
  2 | 0,
  3 | 0
])) + (" " + (/* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showSum(Data_Show.showInt))(/* @__PURE__ */ Data_Monoid.mempty(/* @__PURE__ */ monoidSum(Data_Semiring.semiringInt))) + (" " + /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showSum(Data_Show.showString))("a"))));
export const sameSums = /* @__PURE__ */ Data_Eq.eq(/* @__PURE__ */ eqSum(Data_Eq.eqInt))(/* @__PURE__ */ Data_Semigroup.append(/* @__PURE__ */ semigroupSum(Data_Semiring.semiringInt))(1 | 0)(2 | 0))(3 | 0);
export const wrapped = /* @__PURE__ */ (() => {
  const $scrutinee = /* @__PURE__ */ Data_Functor.map(/* @__PURE__ */ functorWrapType(Data_Functor.functorArray))((section245) => section245 + (1 | 0) | 0)([1 | 0, 2 | 0]);
  const values = $scrutinee;
  return values;
})();
export const pairs = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showPair(Data_Show.showInt)(Data_Show.showString))(/* @__PURE__ */ Data_Functor.map(functorPair)(showIntDictShow)({
  tag: "Tuple",
  _1: 1 | 0,
  _2: 2 | 0
})) + (" " + /* @__PURE__ */ Data_Show.show(Data_Show.showBoolean)(/* @__PURE__ */ Data_Eq.eq(/* @__PURE__ */ eqPair(Data_Eq.eqInt)(Data_Eq.eqString))({
  tag: "Tuple",
  _1: 1 | 0,
  _2: "a"
})({
  tag: "Tuple",
  _1: 1 | 0,
  _2: "a"
})));
