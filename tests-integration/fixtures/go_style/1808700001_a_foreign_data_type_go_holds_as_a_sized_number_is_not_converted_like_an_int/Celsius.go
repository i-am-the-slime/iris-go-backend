package ffi

type Celsius = int32

func FromInt(degrees int) int32 { return int32(degrees) }

func ToInt(degrees int32) int { return int(degrees) }

func Warmer(degrees int32, by int32) int32 { return degrees + by }

func Tenths(degrees int32) int32 { return degrees * 10 }

const Freezing int32 = 0
