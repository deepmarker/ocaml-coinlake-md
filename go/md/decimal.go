package md

import (
	"errors"
	"fmt"
	"math"
	"math/big"
	"math/bits"
	"strconv"
	"strings"
)

// ErrQuantity identifies deterministic failures that must not be retried.
var ErrQuantity = errors.New("quantity cannot be encoded losslessly")

// Decimal is Mantissa x 10^Exponent, as a message carries a number.
type Decimal struct {
	Mantissa int64
	Exponent int8
}

// digitsOf is a number as whole digits, which are not checked, x 10^exponent, its
// trailing zeros removed.
func digitsOf(s string) (digits string, exponent int, ok bool) {
	digits = s
	if i := strings.IndexAny(digits, "eE"); i >= 0 {
		e, err := strconv.Atoi(digits[i+1:])
		if err != nil {
			return "", 0, false
		}
		digits, exponent = digits[:i], e
	}
	if whole, fraction, ok := strings.Cut(digits, "."); ok {
		fraction = strings.TrimRight(fraction, "0")
		digits, exponent = whole+fraction, exponent-len(fraction)
	}
	if n := len(strings.TrimRight(digits, "0")); n < len(digits) && n > 0 && digits[n-1] != '-' {
		digits, exponent = digits[:n], exponent+len(digits)-n
	}
	return digits, exponent, true
}

// ParseDecimal reads a decimal exactly, its trailing zeros removed. A number of more
// digits than a mantissa holds is an error: nothing is rounded.
func ParseDecimal(s string) (Decimal, error) {
	digits, exponent, ok := digitsOf(s)
	m, err := strconv.ParseInt(digits, 10, 64)
	if !ok || err != nil || m != 0 && (exponent < math.MinInt8 || exponent > math.MaxInt8) {
		return Decimal{}, fmt.Errorf("%w: %q", ErrQuantity, s)
	}
	if m == 0 {
		return Decimal{}, nil
	}
	return Decimal{m, int8(exponent)}, nil
}

// ParseReal is ParseDecimal for a computed number, a rate or an index, of which the
// digits past the eighteenth are rounded off.
func ParseReal(s string) (Decimal, error) {
	if d, err := ParseDecimal(s); err == nil {
		return d, nil
	}
	digits, exponent, ok := digitsOf(s)
	n, isNumber := new(big.Int).SetString(digits, 10)
	if !ok || !isNumber {
		return Decimal{}, fmt.Errorf("%w: %q", ErrQuantity, s)
	}
	drop := len(new(big.Int).Abs(n).String()) - 18
	if drop <= 0 {
		return Decimal{}, fmt.Errorf("%w: %q", ErrQuantity, s)
	}
	unit := new(big.Int).Exp(big.NewInt(10), big.NewInt(int64(drop)), nil)
	half := new(big.Int).Rsh(unit, 1)
	if n.Sign() < 0 {
		half.Neg(half)
	}
	n.Quo(n.Add(n, half), unit)
	return ParseDecimal(fmt.Sprintf("%de%d", n, exponent+drop))
}

// Align brings numbers to one exponent, the smallest of theirs, which it returns: what a
// message has for all its prices, and for all its quantities.
func Align(ds []Decimal) (int8, error) {
	least, any := int8(0), false
	for _, d := range ds {
		if d.Mantissa != 0 && (!any || d.Exponent < least) {
			least, any = d.Exponent, true
		}
	}
	for i := range ds {
		d := &ds[i]
		for ; d.Mantissa != 0 && d.Exponent > least; d.Exponent-- {
			if d.Mantissa > math.MaxInt64/10 || d.Mantissa < math.MinInt64/10 {
				return 0, fmt.Errorf("%w: %de%d beside 1e%d", ErrQuantity, d.Mantissa, d.Exponent, least)
			}
			d.Mantissa *= 10
		}
		d.Exponent = least
	}
	return least, nil
}

// Round is what to do with the decimals a scale has no room for.
type Round int

const (
	Exact    Round = iota // refuse them
	HalfUp                // to the nearest unit, a half away from zero
	HalfEven              // to the nearest unit, a half to the even one
)

// pow10 are the powers of ten a uint64 holds.
var pow10 = func() (p [20]uint64) {
	p[0] = 1
	for i := 1; i < len(p); i++ {
		p[i] = p[i-1] * 10
	}
	return p
}()

// Units128 is the magnitude of d in units of 10^-scale, as the two halves of 128 bits.
func (d Decimal) Units128(scale int, round Round) (hi, lo uint64, err error) {
	fail := func() (uint64, uint64, error) {
		return 0, 0, fmt.Errorf("%w: %de%d at scale %d", ErrQuantity, d.Mantissa, d.Exponent, scale)
	}
	n := uint64(d.Mantissa)
	if d.Mantissa < 0 {
		n = -n
	}
	shift := scale + int(d.Exponent)
	switch {
	case n == 0:
		return 0, 0, nil
	case shift >= len(pow10):
		return fail()
	case shift >= 0:
		hi, lo = bits.Mul64(n, pow10[shift])
		return hi, lo, nil
	case round == Exact && (-shift >= len(pow10) || n%pow10[-shift] != 0):
		return fail()
	case -shift >= len(pow10): // under a tenth of a unit
		return 0, 0, nil
	}
	unit := pow10[-shift]
	q, r := n/unit, n%unit
	// r >= unit - r is 2r >= unit without the overflow.
	switch {
	case r > unit-r, r == unit-r && (round == HalfUp || q&1 == 1):
		q++
	}
	return 0, q, nil
}

// Uint128 is a whole number of up to 128 bits.
type Uint128 struct{ Hi, Lo uint64 }

func (u Uint128) big() *big.Int {
	n := new(big.Int).SetUint64(u.Hi)
	return n.Lsh(n, 64).Or(n, new(big.Int).SetUint64(u.Lo))
}

func uint128(n *big.Int) (Uint128, bool) {
	return Uint128{Hi: new(big.Int).Rsh(n, 64).Uint64(), Lo: new(big.Int).And(n, maxUint64).Uint64()}, n.Sign() >= 0 && n.BitLen() <= 128
}

var maxUint64 = new(big.Int).SetUint64(math.MaxUint64)

// Append appends the decimal digits of u.
func (u Uint128) Append(b []byte) []byte {
	if u.Hi == 0 {
		return strconv.AppendUint(b, u.Lo, 10)
	}
	return u.big().Append(b, 10)
}

func (u Uint128) String() string { return string(u.Append(nil)) }

// Size is d in units of 10^-scale, refused below zero.
func (d Decimal) Size(scale int, round Round) (Uint128, error) {
	hi, lo, err := d.Units128(scale, round)
	if err == nil && d.Mantissa < 0 {
		err = fmt.Errorf("%w: %de%d is negative", ErrQuantity, d.Mantissa, d.Exponent)
	}
	return Uint128{Hi: hi, Lo: lo}, err
}

// WideDecimal is Mantissa x 10^Exponent, for a sum of quantities: a candle's volume.
type WideDecimal struct {
	Mantissa Uint128
	Exponent int8
}

// ParseWide is ParseDecimal for a number not below zero.
func ParseWide(s string) (WideDecimal, error) {
	fail := func() (WideDecimal, error) { return WideDecimal{}, fmt.Errorf("%w: %q", ErrQuantity, s) }
	digits, exponent, ok := digitsOf(s)
	if !ok {
		return fail()
	}
	n, ok := new(big.Int).SetString(digits, 10)
	if !ok {
		return fail()
	}
	if n.Sign() == 0 {
		return WideDecimal{}, nil
	}
	m, ok := uint128(n)
	if !ok || exponent < math.MinInt8 || exponent > math.MaxInt8 {
		return fail()
	}
	return WideDecimal{Mantissa: m, Exponent: int8(exponent)}, nil
}

// Size is d in units of 10^-scale.
func (d WideDecimal) Size(scale int, round Round) (Uint128, error) {
	if d.Mantissa.Hi == 0 && d.Mantissa.Lo <= math.MaxInt64 {
		return Decimal{Mantissa: int64(d.Mantissa.Lo), Exponent: d.Exponent}.Size(scale, round)
	}
	fail := func() (Uint128, error) {
		return Uint128{}, fmt.Errorf("%w: %se%d at scale %d", ErrQuantity, d.Mantissa, d.Exponent, scale)
	}
	n := d.Mantissa.big()
	shift := scale + int(d.Exponent)
	unit := new(big.Int).Exp(big.NewInt(10), big.NewInt(int64(max(shift, -shift))), nil)
	if shift >= 0 {
		n.Mul(n, unit)
	} else {
		r := new(big.Int)
		n.QuoRem(n, unit, r)
		if round == Exact && r.Sign() != 0 {
			return fail()
		}
		half := r.Lsh(r, 1).Cmp(unit)
		if half > 0 || half == 0 && (round == HalfUp || n.Bit(0) == 1) {
			n.Add(n, big.NewInt(1))
		}
	}
	u, ok := uint128(n)
	if !ok {
		return fail()
	}
	return u, nil
}

// PriceScale is DBN's: a price is a whole number of 1e-9.
const PriceScale = 9

// Price is d in units of 1e-9, rounded half to even.
func (d Decimal) Price() (int64, error) {
	hi, lo, err := d.Units128(PriceScale, HalfEven)
	if err != nil || hi != 0 || lo > math.MaxInt64 {
		return 0, fmt.Errorf("price %de%d does not fit DBN's 1e-9 fixed point", d.Mantissa, d.Exponent)
	}
	if d.Mantissa < 0 {
		return -int64(lo), nil
	}
	return int64(lo), nil
}
