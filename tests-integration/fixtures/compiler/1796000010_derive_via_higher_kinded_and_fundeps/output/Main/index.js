import * as Control_Applicative from "../Control.Applicative/index.js";
import * as Control_Apply from "../Control.Apply/index.js";
import * as Control_Bind from "../Control.Bind/index.js";
import * as Control_Monad_State_Class from "../Control.Monad.State.Class/index.js";
import * as Control_Monad_State_Trans from "../Control.Monad.State.Trans/index.js";
import * as Data_Identity from "../Data.Identity/index.js";
import * as Data_Newtype from "../Data.Newtype/index.js";
const functorStateTIntIdentityDict = /* @__PURE__ */ Control_Monad_State_Trans.functorStateT(Data_Identity.functorIdentity);
const applyStateTIntIdentityDict = /* @__PURE__ */ Control_Monad_State_Trans.applyStateT(Data_Identity.monadIdentity);
const applicativeStateTIntIdentityDict = /* @__PURE__ */ Control_Monad_State_Trans.applicativeStateT(Data_Identity.monadIdentity);
const bindStateTIntIdentityDict = /* @__PURE__ */ Control_Monad_State_Trans.bindStateT(Data_Identity.monadIdentity);
const monadStateTIntIdentityDict = /* @__PURE__ */ Control_Monad_State_Trans.monadStateT(Data_Identity.monadIdentity);
const monadStateIntStateTIntIdentityDict = /* @__PURE__ */ Control_Monad_State_Trans.monadStateStateT(Data_Identity.monadIdentity);
const discardUnitDictDiscard = /* @__PURE__ */ Control_Bind.discard(Control_Bind.discardUnit);
export const functorCounter = functorStateTIntIdentityDict;
export const applyCounter = applyStateTIntIdentityDict;
export const applicativeCounter = applicativeStateTIntIdentityDict;
export const bindCounter = bindStateTIntIdentityDict;
export const monadCounter = monadStateTIntIdentityDict;
export const monadStateIntCounter = monadStateIntStateTIntIdentityDict;
export const functorTally = functorStateTIntIdentityDict;
export const applyTally = applyStateTIntIdentityDict;
export const applicativeTally = applicativeStateTIntIdentityDict;
export const bindTally = bindStateTIntIdentityDict;
export const monadTally = monadStateTIntIdentityDict;
export const monadStateIntTally = monadStateIntStateTIntIdentityDict;
export const tick = /* @__PURE__ */ Control_Bind.bind(bindCounter)(/* @__PURE__ */ Control_Monad_State_Class.get(monadStateIntCounter))((count) => /* @__PURE__ */ discardUnitDictDiscard(bindCounter)(/* @__PURE__ */ Control_Monad_State_Class.put(monadStateIntCounter)(count + (1 | 0) | 0))(($unit) => /* @__PURE__ */ Control_Applicative.pure(applicativeCounter)(count)));
export const tock = /* @__PURE__ */ Control_Bind.bind(bindTally)(/* @__PURE__ */ Control_Monad_State_Class.get(monadStateIntTally))((count) => /* @__PURE__ */ discardUnitDictDiscard(bindTally)(/* @__PURE__ */ Control_Monad_State_Class.put(monadStateIntTally)(count + (10 | 0) | 0))(($unit) => /* @__PURE__ */ Control_Applicative.pure(applicativeTally)(count)));
export const ticked = (() => {
  const $function = Data_Newtype.unwrap(Data_Identity.newtypeIdentity);
  const $function$1 = Control_Monad_State_Trans.runStateT;
  let $result;
  const $scrutinee = /* @__PURE__ */ Control_Apply.applySecond(applyCounter)(tick)(tick);
  $case: {
    const state = $scrutinee;
    $result = state;
    break $case;
  }
  const $scrutinee$1 = /* @__PURE__ */ $function($function$1($result)(5 | 0));
  if ($scrutinee$1.tag === "Tuple") {
    const { _2: count } = $scrutinee$1;
    return count;
  }
  throw new Error("Pattern match failure");
})();
export const tocked = (() => {
  const $function = Data_Newtype.unwrap(Data_Identity.newtypeIdentity);
  const $function$1 = Control_Monad_State_Trans.runStateT;
  let $result;
  const $scrutinee = /* @__PURE__ */ Control_Apply.applySecond(applyTally)(tock)(tock);
  $case: {
    const state = $scrutinee;
    $result = state;
    break $case;
  }
  const $scrutinee$1 = /* @__PURE__ */ $function($function$1($result)(5 | 0));
  if ($scrutinee$1.tag === "Tuple") {
    const { _2: count } = $scrutinee$1;
    return count;
  }
  throw new Error("Pattern match failure");
})();
