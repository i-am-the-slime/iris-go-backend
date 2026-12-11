import * as Control_Apply from "../Control.Apply/index.js";
import * as Control_Bind from "../Control.Bind/index.js";
import * as Control_Category from "../Control.Category/index.js";
import * as Control_Monad_State from "../Control.Monad.State/index.js";
import * as Control_Monad_State_Class from "../Control.Monad.State.Class/index.js";
import * as Control_Monad_State_Trans from "../Control.Monad.State.Trans/index.js";
import * as Data_Array from "../Data.Array/index.js";
import * as Data_Eq from "../Data.Eq/index.js";
import * as Data_Foldable from "../Data.Foldable/index.js";
import * as Data_Function from "../Data.Function/index.js";
import * as Data_Functor from "../Data.Functor/index.js";
import * as Data_HashMap from "../Data.HashMap/index.js";
import * as Data_HashSet from "../Data.HashSet/index.js";
import * as Data_Hashable from "../Data.Hashable/index.js";
import * as Data_Identity from "../Data.Identity/index.js";
import * as Data_Maybe from "../Data.Maybe/index.js";
import * as Data_Monoid from "../Data.Monoid/index.js";
import * as Data_Monoid_Additive from "../Data.Monoid.Additive/index.js";
import * as Data_Monoid_Multiplicative from "../Data.Monoid.Multiplicative/index.js";
import * as Data_Newtype from "../Data.Newtype/index.js";
import * as Data_Ord from "../Data.Ord/index.js";
import * as Data_Ord_Max from "../Data.Ord.Max/index.js";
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
const semiringIntDictAdd = /* @__PURE__ */ Data_Semiring.add(Data_Semiring.semiringInt);
const showIntDictShow = /* @__PURE__ */ Data_Show.show(Data_Show.showInt);
export const semigroupHighest = /* @__PURE__ */ Data_Ord_Max.semigroupMax(Data_Ord.ordInt);
const semigroupHighestDictAppend = /* @__PURE__ */ Data_Semigroup.append(semigroupHighest);
export const semigroupNames = Data_Semigroup.semigroupArray;
const semigroupNamesStringDictAppend = /* @__PURE__ */ Data_Semigroup.append(semigroupNames);
export const eqUserId = Data_Eq.eqInt;
export const ordUserId = Data_Ord.ordInt;
export const showUserId = Data_Show.showInt;
export const hashableUserId = Data_Hashable.hashableInt;
export const semiringUserId = Data_Semiring.semiringInt;
export const semigroupScore = /* @__PURE__ */ Data_Monoid_Additive.semigroupAdditive(Data_Semiring.semiringInt);
export const monoidScore = /* @__PURE__ */ Data_Monoid_Additive.monoidAdditive(Data_Semiring.semiringInt);
export const eqScore = Data_Eq.eqInt;
export const ordScore = Data_Ord.ordInt;
export const showScore = Data_Show.showInt;
export const semigroupFactor = /* @__PURE__ */ Data_Monoid_Multiplicative.semigroupMultiplicative(Data_Semiring.semiringInt);
export const monoidFactor = /* @__PURE__ */ Data_Monoid_Multiplicative.monoidMultiplicative(Data_Semiring.semiringInt);
export const showFactor = Data_Show.showInt;
export const showHighest = Data_Show.showInt;
export const monoidNames = Data_Monoid.monoidArray;
export const functorNames = Data_Functor.functorArray;
export const foldableNames = Data_Foldable.foldableArray;
export const newtypeNamesArray = { Coercible0: () => ({}) };
export const functorCounter = /* @__PURE__ */ Control_Monad_State_Trans.functorStateT(Data_Identity.functorIdentity);
export const applyCounter = /* @__PURE__ */ Control_Monad_State_Trans.applyStateT(Data_Identity.monadIdentity);
export const applicativeCounter = /* @__PURE__ */ Control_Monad_State_Trans.applicativeStateT(Data_Identity.monadIdentity);
export const bindCounter = /* @__PURE__ */ Control_Monad_State_Trans.bindStateT(Data_Identity.monadIdentity);
export const monadCounter = /* @__PURE__ */ Control_Monad_State_Trans.monadStateT(Data_Identity.monadIdentity);
export const monadStateIntCounter = /* @__PURE__ */ Control_Monad_State_Trans.monadStateStateT(Data_Identity.monadIdentity);
export const report = /* @__PURE__ */ (() => {
  const visits = /* @__PURE__ */ Data_HashMap.fromArrayBy(hashableUserId)(/* @__PURE__ */ Control_Category.identity(Control_Category.categoryFn))(Data_Function.const(1 | 0))([
    3 | 0,
    1 | 0,
    2 | 0
  ]);
  const count = /* @__PURE__ */ Control_Bind.bind(bindCounter)(/* @__PURE__ */ Control_Monad_State_Class.get(monadStateIntCounter))((n) => /* @__PURE__ */ Control_Monad_State_Class.put(monadStateIntCounter)(n + (1 | 0) | 0));
  const $element = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ Data_Show.showArray(showUserId))(/* @__PURE__ */ Data_Array.sort(ordUserId)(Data_HashMap.keys(/* @__PURE__ */ Data_HashMap.insertWith(hashableUserId)(semiringIntDictAdd)(1 | 0)(4 | 0)(visits))));
  const $element$1 = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ Data_Maybe.showMaybe(Data_Show.showInt))(/* @__PURE__ */ Data_HashMap.lookup(hashableUserId)(1 | 0)(/* @__PURE__ */ Data_HashMap.insertWith(hashableUserId)(semiringIntDictAdd)(1 | 0)(4 | 0)(visits)));
  const $element$2 = /* @__PURE__ */ showIntDictShow(Data_HashSet.size(/* @__PURE__ */ Data_HashSet.fromArray(hashableUserId)([
    1 | 0,
    1 | 0,
    /* @__PURE__ */ Data_Semiring.add(semiringUserId)(2 | 0)(/* @__PURE__ */ Data_Semiring.one(semiringUserId))
  ])));
  const $element$3 = /* @__PURE__ */ Data_Show.show(showScore)(/* @__PURE__ */ Data_Foldable.foldMap(Data_Foldable.foldableArray)(monoidScore)((value) => value)([
    1 | 0,
    2 | 0,
    3 | 0,
    4 | 0
  ]));
  const $element$4 = /* @__PURE__ */ Data_Show.show(showFactor)(/* @__PURE__ */ Data_Foldable.fold(Data_Foldable.foldableArray)(monoidFactor)([
    2 | 0,
    3 | 0,
    7 | 0
  ]));
  const $element$5 = /* @__PURE__ */ Data_Show.show(showHighest)(/* @__PURE__ */ semigroupHighestDictAppend(3 | 0)(/* @__PURE__ */ semigroupHighestDictAppend(9 | 0)(4 | 0)));
  const $element$6 = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ Data_Tuple.showTuple(Data_Show.showBoolean)(showScore))({
    tag: "Tuple",
    _1: /* @__PURE__ */ Data_Ord.greaterThan(ordScore)(5 | 0)(4 | 0),
    _2: /* @__PURE__ */ Data_Monoid.mempty(monoidScore)
  });
  const $element$7 = /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ Data_Show.showArray(Data_Show.showString))(/* @__PURE__ */ Data_Newtype.unwrap(newtypeNamesArray)(/* @__PURE__ */ Data_Functor.map(functorNames)((section383) => section383 + "!")(/* @__PURE__ */ semigroupNamesStringDictAppend(["ada"])(/* @__PURE__ */ semigroupNamesStringDictAppend(/* @__PURE__ */ Data_Monoid.mempty(monoidNames))(["grace"])))));
  const $element$8 = /* @__PURE__ */ showIntDictShow((/* @__PURE__ */ Data_Array.fromFoldable(foldableNames)([
    1 | 0,
    2 | 0,
    3 | 0
  ])).length);
  const $function = Control_Monad_State.execState;
  let $result;
  const $scrutinee = /* @__PURE__ */ Control_Apply.applySecond(applyCounter)(/* @__PURE__ */ Control_Apply.applySecond(applyCounter)(count)(count))(count);
  $case: {
    const state = $scrutinee;
    $result = state;
    break $case;
  }
  return [
    "-- derive newtype: user ids as hash map keys",
    $element,
    $element$1,
    $element$2,
    "-- derive via: monoids from wrappers",
    $element$3,
    $element$4,
    $element$5,
    $element$6,
    "-- derive newtype on a parameterised newtype",
    $element$7,
    $element$8,
    "-- derive newtype for a monad with a functional dependency",
    /* @__PURE__ */ showIntDictShow($function($result)(10 | 0)),
    "-- standalone derive via with a constraint",
    /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showTotal(Data_Show.showInt))(/* @__PURE__ */ Data_Semigroup.append(/* @__PURE__ */ semigroupTotal(Data_Semiring.semiringInt))(20 | 0)(22 | 0)),
    /* @__PURE__ */ Data_Show.show(/* @__PURE__ */ showTotal(Data_Show.showNumber))(/* @__PURE__ */ Data_Semigroup.append(/* @__PURE__ */ semigroupTotal(Data_Semiring.semiringNumber))(1.5)(2))
  ];
})();
