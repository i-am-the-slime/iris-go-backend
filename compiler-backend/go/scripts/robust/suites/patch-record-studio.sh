# record-studio's Test.Main discovers its specs with spec-discovery and runs them on spec-node,
# both Node-only. The replacement runs them with spec's own runner. Its test dependencies are
# listed here.
cat >Main.purs <<'PURS'
module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import KeysSpec as KeysSpec
import MapRecordKindSpec as MapRecordKindSpec
import MapRecordSpec as MapRecordSpec
import MapUniformRecordSpec as MapUniformRecordSpec
import MergeFlippedSpec as MergeFlippedSpec
import SameKeysSpec as SameKeysSpec
import SequenceRecordSpec as SequenceRecordSpec
import ShrinkSpec as ShrinkSpec
import SingletonRecordSpec as SingletonRecordSpec
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner (runSpec)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  KeysSpec.spec
  MapRecordKindSpec.spec
  MapRecordSpec.spec
  MapUniformRecordSpec.spec
  MergeFlippedSpec.spec
  SameKeysSpec.spec
  SequenceRecordSpec.spec
  ShrinkSpec.spec
  SingletonRecordSpec.spec
PURS
printf '%s\n' aff either foreign-object maybe spec >>../deps
