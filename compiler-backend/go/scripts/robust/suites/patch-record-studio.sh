# record-studio's Test.Main discovers its specs with spec-discovery and runs them on spec-node,
# both Node-only. The replacement runs them with spec's own runner. ShrinkSpec reads a record as
# a Foreign.Object with unsafeCoerce, which the Go backend rejects as a coercion between unrelated
# types (documentation/go-output.md), and goes, as does SingletonRecordSpec: the foreigns of
# Shrink and SingletonRecord, which read a record by its JavaScript fields, have no Go
# implementation. Its test dependencies are listed here.
rm -f ShrinkSpec.purs SingletonRecordSpec.purs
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
PURS
printf '%s\n' aff either foreign-object maybe spec >>../deps
