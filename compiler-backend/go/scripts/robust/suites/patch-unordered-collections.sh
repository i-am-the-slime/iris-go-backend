# unordered-collections' tests compare HashMap structure with debugShow, which the Go backend
# does not support (documentation/go-output.md). The replacement shows the entries in order,
# which still has to agree with JavaScript.
sed -i '' 's/HM\.debugShow/(show <<< HM.toArrayBy Tuple)/g' Main.purs
! grep -q 'debugShow' Main.purs
# traverse over a HashMap is not supported either: its three checks (traverse, traverseWithIndex
# and sequence) go, from the first to the line before "isEmpty".
sed -i '' '/^  if Nothing == traverse /,/^  log "isEmpty"$/{/^  log "isEmpty"$/!d;}' Main.purs
sed -i '' '/^import Data.Traversable (sequence, traverse)$/d; /^import Data.TraversableWithIndex (traverseWithIndex)$/d' Main.purs
! grep -q 'traverse\|sequence' Main.purs
