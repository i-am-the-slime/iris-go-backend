# yoga-json's Test.Main discovers its specs with spec-discovery and runs them with spec-node,
# both Node-only. The replacement runs the same four specs with spec's own runner and console
# reporter. It has no bower.json, so its test dependencies are listed here.
cat >Main.purs <<'PURS'
module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.BasicsSpec as BasicsSpec
import Test.ErrorsSpec as ErrorsSpec
import Test.GenericsSpec as GenericsSpec
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner (runSpec)
import Test.WriteViaSpec as WriteViaSpec

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  BasicsSpec.spec
  ErrorsSpec.spec
  GenericsSpec.spec
  WriteViaSpec.spec
PURS
printf '%s\n' aff arrays bifunctors datetime either foldable-traversable foreign foreign-object js-bigints js-date lists maybe newtype nullable ordered-collections partial spec strings strings-extra transformers tuples variant >>../deps
# js-date's foreigns have no Go implementation, and yoga-json reads and writes JSDate and
# DateTime through them: the JSDate and DateTime specs go.
sed -i '' '/^  describe "works with JSDate" do$/,/^  describe "works with Durations" do$/{/^  describe "works with Durations" do$/!d;}' BasicsSpec.purs
sed -i '' '/^import Data.JSDate as JSDate$/d; /^import Effect.Now (nowDateTime)$/d' BasicsSpec.purs
! grep -q 'JSDate\|nowDateTime' BasicsSpec.purs
