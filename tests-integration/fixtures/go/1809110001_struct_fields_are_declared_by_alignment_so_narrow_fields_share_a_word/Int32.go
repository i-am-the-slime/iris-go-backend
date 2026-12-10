// Data.Int32's foreign imports: an Int32 is Go's own int32, so every operation is Go's
// wrapping two's-complement arithmetic. Only division and shifts need care, to match
// PureScript's Euclidean division and JavaScript's shift counts, which are taken mod 32.
//
// Signatures say Int32, not int32: googoo reads a foreign that takes or returns a bare int32
// as one that holds an Int, and converts its result to int.
package ffi

import (
	"math"
	"math/bits"
)

type Int32 = int32

func FromIntImpl(value int) Int32 { return Int32(value) }

func ToIntImpl(value Int32) int { return int(value) }

func ToNumberImpl(value Int32) float64 { return float64(value) }

func ToUnsignedNumberImpl(value Int32) float64 { return float64(uint32(value)) }

func EqualImpl(left, right Int32) bool { return left == right }

const TopImpl Int32 = math.MaxInt32

const BottomImpl Int32 = math.MinInt32

func AddImpl(left, right Int32) Int32 { return left + right }

func MultiplyImpl(left, right Int32) Int32 { return left * right }

func SubtractImpl(left, right Int32) Int32 { return left - right }

func DegreeImpl(value Int32) int { return min(abs(int(value)), math.MaxInt32) }

func abs(value int) int {
	if value < 0 {
		return -value
	}
	return value
}

// DivideImpl rounds the quotient so that the remainder is never negative; dividing by zero is
// zero. math.MinInt32 / -1 wraps to math.MinInt32, as Go's / does.
func DivideImpl(dividend, divisor Int32) Int32 {
	if divisor == 0 {
		return 0
	}
	quotient := dividend / divisor
	if dividend%divisor < 0 {
		if divisor > 0 {
			return quotient - 1
		}
		return quotient + 1
	}
	return quotient
}

// ModuloImpl is never negative; modulo zero is zero.
func ModuloImpl(dividend, divisor Int32) Int32 {
	if divisor == 0 {
		return 0
	}
	remainder := dividend % divisor
	if remainder < 0 {
		if divisor > 0 {
			return remainder + divisor
		}
		return remainder - divisor
	}
	return remainder
}

func AndImpl(left, right Int32) Int32 { return left & right }

func OrImpl(left, right Int32) Int32 { return left | right }

func XorImpl(left, right Int32) Int32 { return left ^ right }

func ShiftLeftImpl(value Int32, count int) Int32 { return value << (count & 31) }

func ShiftRightImpl(value Int32, count int) Int32 { return value >> (count & 31) }

func ZeroFillShiftRightImpl(value Int32, count int) Int32 {
	return Int32(uint32(value) >> (count & 31))
}

func RotateLeftImpl(value Int32, count int) Int32 {
	return Int32(bits.RotateLeft32(uint32(value), count&31))
}

func ComplementImpl(value Int32) Int32 { return ^value }

func PopCountImpl(value Int32) int { return bits.OnesCount32(uint32(value)) }
