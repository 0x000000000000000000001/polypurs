package Data_Float32

import "math"

func FromNumber(x float64) float32 { return float32(x) }
func ToNumber(x float32) float64   { return float64(x) }
func FromInt(n int) float32        { return float32(int32(n)) }

func Add(a float32, b float32) float32 { return a + b }
func Sub(a float32, b float32) float32 { return a - b }
func Mul(a float32, b float32) float32 { return a * b }
func Div(a float32, b float32) float32 { return a / b }
func Negate(x float32) float32         { return -x }

func Eq(a float32, b float32) bool    { return a == b }
func NotEq(a float32, b float32) bool { return a != b }
func Lt(a float32, b float32) bool    { return a < b }
func Lte(a float32, b float32) bool   { return a <= b }
func Gt(a float32, b float32) bool    { return a > b }
func Gte(a float32, b float32) bool   { return a >= b }

func Sqrt(x float32) float32  { return float32(math.Sqrt(float64(x))) }
func Abs(x float32) float32   { return float32(math.Abs(float64(x))) }
func Min(a, b float32) float32 { return float32(math.Min(float64(a), float64(b))) }
func Max(a, b float32) float32 { return float32(math.Max(float64(a), float64(b))) }
func Clamp(x, lo, hi float32) float32 {
	if x < lo {
		return lo
	}
	if x > hi {
		return hi
	}
	return x
}
func Floor(x float32) float32  { return float32(math.Floor(float64(x))) }
func Ceil(x float32) float32   { return float32(math.Ceil(float64(x))) }
func Round(x float32) float32  { return float32(math.Round(float64(x))) }
func Sin(x float32) float32    { return float32(math.Sin(float64(x))) }
func Cos(x float32) float32    { return float32(math.Cos(float64(x))) }
func FloorToInt(x float32) int { return int(int32(math.Floor(float64(x)))) }
