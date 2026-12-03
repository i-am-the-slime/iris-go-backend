package ffi

import "fmt"

type Color struct{ R, G, B, A int32 }

type Stroke struct {
	Color Color
	Width float64
	Join  int32
}

func Describe(color Color) string {
	return fmt.Sprintf("rgba(%d,%d,%d,%d)", color.R, color.G, color.B, color.A)
}

func Brighter(color Color) Color {
	return Color{R: color.R + 10, G: color.G + 10, B: color.B + 10, A: color.A}
}

func TotalJoins(strokes []Stroke) int {
	total := 0
	for _, stroke := range strokes {
		total += int(stroke.Join)
	}
	return total
}

func Scaled(count int32, factor float32) int32 { return int32(float32(count) * factor) }

var kept int32

func Remember(count int32) { kept = count }

func Remembered() int32 { return kept }
