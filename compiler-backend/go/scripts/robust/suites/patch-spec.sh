# spec's Test.Main reads its options with spec-node and runs integration specs that spawn Node
# processes. The replacement runs the pure specs (runner, assertions, hooks, hoisting, parallel,
# TeamCity) with spec's own runner and console reporter. It has no bower.json, so its
# dependencies are listed here.
rm -f Integration.purs
cat >Main.purs <<'PURS'
module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.Spec.AssertionSpec (assertionSpec)
import Test.Spec.HoistSpec (hoistSpecSpec)
import Test.Spec.HookSpec (hookSpec)
import Test.Spec.ParallelSpec (parallelSpec)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Reporter.TeamCitySpec (teamcitySpec)
import Test.Spec.Runner (runSpec)
import Test.Spec.RunnerSpec (runnerSpec)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  runnerSpec
  assertionSpec
  hookSpec
  hoistSpecSpec
  parallelSpec
  teamcitySpec
PURS
printf '%s\n' aff ansi arrays avar bifunctors control datetime either exceptions foldable-traversable fork identity integers lists maybe newtype now ordered-collections parallel pipes refs strings tailrec transformers tuples >>../deps
# AnyShow shows any value with JSON.stringify, a foreign that only JavaScript's representation of
# values gives a meaning to; its one spec goes.
sed -i '' '/^          describe "AnyShow" do$/,/^                (AnyShow \$ MyInt 3) `A.shouldEqual` (AnyShow \$ MyInt 3)$/d; /^import Test.Spec.Assertions (AnyShow(..))$/d' Test/Spec/AssertionSpec.purs
! grep -q AnyShow Test/Spec/AssertionSpec.purs
