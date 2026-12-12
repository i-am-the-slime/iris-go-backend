import * as Data_Foldable from "../Data.Foldable/index.js";
import * as Data_Monoid from "../Data.Monoid/index.js";
import * as Data_Monoid_Additive from "../Data.Monoid.Additive/index.js";
import * as Data_Semiring from "../Data.Semiring/index.js";
import * as Data_Show from "../Data.Show/index.js";
export function monoidSum(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.monoidAdditive(semiringADict);
}
export function semigroupSum(semiringADict) {
  return /* @__PURE__ */ Data_Monoid_Additive.semigroupAdditive(semiringADict);
}
export function showSum(showADict) {
  return showADict;
}
export const total = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showSum(Data_Show.showInt))(/* @__PURE__ */ Data_Foldable.fold(Data_Foldable.foldableArray)(/* @__PURE__ */ monoidSum(Data_Semiring.semiringInt))([
  1 | 0,
  2 | 0,
  3 | 0
])) + (" " + /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showSum(Data_Show.showNumber))(/* @__PURE__ */ Data_Monoid.mempty(/* @__PURE__ */ monoidSum(Data_Semiring.semiringNumber))));
