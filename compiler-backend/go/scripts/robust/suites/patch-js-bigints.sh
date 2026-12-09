# js-bigints has no bower.json: its test dependencies are listed here. Its tests trace two
# values with debug's spy, which has no Go foreign; spy returns its value, so it goes.
printf '%s\n' arrays assert foldable-traversable integers maybe newtype quickcheck quickcheck-laws >>../deps
sed -i '' '/^import Debug (spy)$/d; s/(spy "[a-z0-9]*" \$ \([^)]*\))/(\1)/g; s/(spy "[a-z0-9]*" \([a-z]*\))/(\1)/g' Main.purs
! grep -q 'spy' Main.purs
# The EuclideanRing laws compare biDegree, an Int, of BigInts up to 100 digits long: JavaScript
# hands back the BigInt itself as the Int, which no 64-bit Int can hold. The test values have up
# to 9 digits instead, so that their products' degrees fit an Int.
sed -i '' 's/resize 100 \$ arrayOf digits/resize 9 $ arrayOf digits/' Main.purs
grep -q 'resize 9 \$ arrayOf digits' Main.purs
