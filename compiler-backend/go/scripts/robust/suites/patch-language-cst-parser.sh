# language-cst-parser's tests exit with node-process's exit on a failed assertion; the
# replacement throws, which ends the program with a failure on both backends. It has no
# bower.json, so its dependencies (spago.dhall's) are listed here.
sed -i '' 's/^import Node.Process as Process$/import Effect.Exception (throw)/; s/^    Process.exit 1$/    throw "assertion failed"/' Main.purs
! grep -q 'Process' Main.purs
printf '%s\n' arrays const control either enums foldable-traversable free functions functors identity integers lazy lists maybe newtype numbers ordered-collections partial st strings transformers tuples typelevel-prelude unfoldable unsafe-coerce exceptions >>../deps
