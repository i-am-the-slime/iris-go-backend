# bigints' foreign module imports the npm package big-integer, which the JavaScript run needs
# installed next to the project's output. Go implements Data.BigInt in iris-go.
(cd .. && bun add --silent big-integer@1.6.52 >/dev/null 2>&1)
test -d ../node_modules/big-integer
# toInt of a BigInt past 32 bits is a Just on Go, whose Int is 64 bits wide
# (documentation/go-output.md): those two assertions go.
sed -i '' '/^  assert \$ (fromString "2147483648" >>= toInt) == Nothing$/d; /^  assert \$ (fromString "-2147483649" >>= toInt) == Nothing$/d' Main.purs
! grep -q '"2147483648" >>= toInt' Main.purs
