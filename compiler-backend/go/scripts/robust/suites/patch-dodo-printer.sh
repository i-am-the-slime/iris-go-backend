# dodo-printer's Test.Main runs each program in test/snapshots with Node's child_process and
# compares its output with the .output file next to it. The replacement runs every snapshot's
# main in turn, so both backends print all of them; Bench and the Node runner go. It has no
# bower.json, so its dependencies are listed here.
rm -f Main.purs Snapshot.purs Bench.purs
modules=$(sed -n 's/^module \([A-Za-z]*\) where$/\1/p' snapshots/*.purs | sort)
{
  printf 'module Test.Main where\n\nimport Prelude\n\nimport Effect (Effect)\nimport Effect.Console (log)\n'
  for module in $modules; do printf 'import %s as %s\n' "$module" "$module"; done
  printf '\nmain :: Effect Unit\nmain = do\n'
  for module in $modules; do printf '  log "== %s"\n  %s.main\n' "$module" "$module"; done
} >Main.purs
printf '%s\n' ansi arrays either foldable-traversable integers lists maybe newtype partial safe-coerce strings tuples >>../deps
