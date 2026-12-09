# integers' tests check JavaScript's 32-bit Int where Go's is 64 bits, as
# documentation/go-output.md lists: round, ceil and floor of an infinity are top or bottom, not
# 0, and fromString reads numbers past 32 bits. Those assertions go, so the rest still runs.
sed -i '' '/^        assert \$ f infinity == 0$/d; /^        assert \$ f (-infinity) == 0$/d' Test/Data/Int.purs
sed -i '' '/^  assert \$ fromString "2147483648" == Nothing$/d; /^  assert \$ fromString "-2147483649" == Nothing$/d' Test/Data/Int.purs
! grep -q 'f infinity == 0\|"2147483648" == Nothing' Test/Data/Int.purs
