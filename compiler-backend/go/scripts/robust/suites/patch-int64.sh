# int64's bower.json has no devDependencies: its test dependencies are listed here.
printf '%s\n' aff arrays assert numbers orders quickcheck quickcheck-laws spec tailrec >>../deps
# FFISpec checks Data.Int64.Internal's foreigns at a Long whose signedness its definitions leave
# open, which the Go backend, giving Int64 and UInt64 Go's own int64 and uint64, cannot compile;
# it goes, and InternalSpec and the examples stay.
rm -f Data/Long/FFISpec.purs
sed -i '' '/^import Data.Long.FFISpec (ffiSpec)$/d; /^  ffiSpec$/d' Main.purs
! grep -q ffiSpec Main.purs
# The EuclideanRing laws draw Longs between the Int bottom and top, which are 64 bits on Go, where
# the degree, floor (toNumber (abs l)), rounds past 2^53 and the remainder law cannot hold. They
# draw between JavaScript's 32-bit bounds instead.
sed -i '' 's/chooseInt64 (Int64.fromInt bottom) (Int64.fromInt top)/chooseInt64 (Int64.fromInt (-2147483648)) (Int64.fromInt 2147483647)/; s/chooseUInt64 zero (UInt64.unsafeFromInt top)/chooseUInt64 zero (UInt64.unsafeFromInt 2147483647)/' Data/Long/InternalSpec.purs
! grep -q 'fromInt top' Data/Long/InternalSpec.purs
