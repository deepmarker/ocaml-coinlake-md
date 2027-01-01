package md

import (
	"bytes"
	"errors"
	"io"
	"math"
	"os"
	"reflect"
	"testing"

	"github.com/deepmarker/ocaml-coinlake-md/go/md/sbe"
)

const golden = "../../test/golden.bin"

// golden.bin is one message of each kind, written by the OCaml library
// (test/golden.ml). Read here and written again, it is the same bytes.
func TestGolden(t *testing.T) {
	want, err := os.ReadFile(golden)
	if err != nil {
		t.Fatal(err)
	}
	var got bytes.Buffer
	w := NewWriter(&got)
	r := NewReader(bytes.NewReader(want))
	kinds := map[uint16]int{}
	var trades []sbe.Trade
	var candle sbe.Candle
	var statistic sbe.Statistic
	var option sbe.OptionTrade
	var ticker sbe.OptionTicker
	for {
		m, err := r.Next()
		if errors.Is(err, io.EOF) {
			break
		}
		if err != nil {
			t.Fatal(err)
		}
		kinds[m.SbeTemplateId()]++
		switch m := m.(type) {
		case *sbe.Trade:
			trades = append(trades, *m)
		case *sbe.Candle:
			candle = *m
		case *sbe.Statistic:
			statistic = *m
		case *sbe.OptionTrade:
			option = *m
		case *sbe.OptionTicker:
			ticker = *m
		case *sbe.Instrument:
			if string(m.RawSymbol) != "EUR/USD" || m.InstrumentId != 7 || m.PublisherId != 40002 || m.ValidTo != NullTime {
				t.Errorf("instrument %+v", m)
			}
		}
		if err := w.Write(m); err != nil {
			t.Fatal(err)
		}
	}
	if len(kinds) != 12 {
		t.Errorf("kinds read: %v, want 12", kinds)
	}
	if !bytes.Equal(got.Bytes(), want) {
		t.Errorf("written again:\n%x\nwant\n%x", got.Bytes(), want)
	}
	first := sbe.Trade{
		TsEvent: 1798646959294673231, TsRecv: 1798646959296173231, Px: 110000, Qty: 98204178838900,
		Sequence: 5000000000, TsInDelta: 1500000, InstrumentId: 7, PublisherId: 40002, PxExponent: -5, QtyExponent: -2, Side: Bid,
	}
	second := first
	second.TsRecv, second.Sequence, second.Side = NullTime, NullID, NoSide
	if len(trades) != 2 || trades[0] != first || trades[1] != second {
		t.Errorf("trades %+v", trades)
	}
	if candle.VolumeLow != math.MaxUint64 || candle.VolumeHigh != 5 || candle.Low != -1 || candle.Span != 86400 {
		t.Errorf("candle %+v", candle)
	}
	if want := (sbe.OptionTrade{
		TsEvent: 1798646959294673231, TsRecv: NullTime, Px: 4, Qty: 1, Sequence: 28, MarkPx: 31_315_999, IndexPx: 7_374_235, Iv: 7416,
		InstrumentId: 7, PublisherId: 40002, PxExponent: -4, QtyExponent: -1, MarkExponent: -8, IndexExponent: -2, IvExponent: -2,
		Side: Ask, Flags: sbe.TradeFlags{false, true},
	}); option != want {
		t.Errorf("option trade %+v, want %+v", option, want)
	}
	if ticker.ForwardPx != 63_951_880_000_000 || ticker.Theta != -11_701_313_000 || ticker.Rho != math.MinInt64 ||
		ticker.AskIv != 3600 || ticker.BidIv != math.MaxUint32 || ticker.IvExponent != -2 ||
		ticker.BidPx != math.MinInt64 || ticker.AskPx != 17_500_000 || ticker.Volume != 42 {
		t.Errorf("option ticker %+v", ticker)
	}
	if statistic.TsRecv != NullTime || statistic.Interval != 28_800 {
		t.Errorf("statistic %+v", statistic)
	}
}

func TestReaderCutShort(t *testing.T) {
	want, err := os.ReadFile(golden)
	if err != nil {
		t.Fatal(err)
	}
	r := NewReader(bytes.NewReader(want[:len(want)-1]))
	for err == nil {
		_, err = r.Next()
	}
	if !errors.Is(err, io.ErrUnexpectedEOF) {
		t.Errorf("%v, want an unexpected end", err)
	}
	if _, err := NewReader(bytes.NewReader([]byte{255, 255, 255, 255})).Next(); err == nil || errors.Is(err, io.EOF) {
		t.Errorf("a length of 4 GB: %v", err)
	}
}

func TestParseDecimal(t *testing.T) {
	for s, want := range map[string]Decimal{
		"0":                                {},
		"-0.000":                           {},
		"0.5":                              {5, -1},
		"0.500":                            {5, -1},
		"-1.25":                            {-125, -2},
		"1200":                             {12, 2},
		"982041788389.0000000000000000000": {982041788389, 0},
		"12345678901.12345678":             {1234567890112345678, -8},
		"1e-7":                             {1, -7},
		"1.5E3":                            {15, 2},
	} {
		if got, err := ParseDecimal(s); err != nil || got != want {
			t.Errorf("%s: %+v, %v, want %+v", s, got, err, want)
		}
	}
	for _, s := range []string{"", "-", ".", "1/2", "abc", "1.2.3", "12345678901234567891", "1e", "1e999"} {
		if got, err := ParseDecimal(s); !errors.Is(err, ErrQuantity) {
			t.Errorf("%q: %+v, %v", s, got, err)
		}
	}
}

func TestUnits(t *testing.T) {
	for _, c := range []struct {
		d     Decimal
		scale int
		round Round
		want  uint64
		ok    bool
	}{
		{Decimal{5, -1}, 8, Exact, 50000000, true},
		{Decimal{12, 2}, 0, Exact, 1200, true},
		{Decimal{4, -3}, 2, Exact, 0, false},
		{Decimal{4, -3}, 2, HalfUp, 0, true},
		{Decimal{5, -3}, 2, HalfUp, 1, true},
		{Decimal{5, -3}, 2, HalfEven, 0, true},
		{Decimal{15, -3}, 2, HalfEven, 2, true},
		{Decimal{51, -4}, 2, HalfEven, 1, true},
		{Decimal{math.MaxInt64, -30}, 2, HalfUp, 0, true},
		{Decimal{math.MaxInt64, -30}, 2, Exact, 0, false},
		{Decimal{-1, 0}, 0, Exact, 0, false},
		{Decimal{1, 19}, 1, Exact, 0, false},
	} {
		got, err := c.d.Size(c.scale, c.round)
		if (err == nil) != c.ok || got != (Uint128{Lo: c.want}) && c.ok {
			t.Errorf("%+v at %d (%d): %s, %v", c.d, c.scale, c.round, got, err)
		}
	}
	if p, err := (Decimal{-125, -2}).Price(); err != nil || p != -1_250_000_000 {
		t.Errorf("price %d, %v", p, err)
	}
	if p, err := (Decimal{1, 10}).Price(); err == nil {
		t.Errorf("a price of 1e10 fits: %d", p)
	}
}

// Numbers of the volumes of candles: past 64 bits, where nothing but a sum gets.
func TestWide(t *testing.T) {
	for _, c := range []struct {
		s     string
		scale int
		round Round
		want  string
	}{
		{"0.000", 8, Exact, "0"},
		{"0.5", 8, Exact, "50000000"},
		{"123456789012345678901234.5", 1, Exact, "1234567890123456789012345"},
		{"123456789012345678901234.5", 0, Exact, ""},
		{"123456789012345678901234.5", 0, HalfUp, "123456789012345678901235"},
		{"123456789012345678901234.5", 0, HalfEven, "123456789012345678901234"},
		{"340282366920938463463374607431768211455", 0, Exact, "340282366920938463463374607431768211455"},
		{"340282366920938463463374607431768211455", 1, Exact, ""},
		{"340282366920938463463374607431768211456", 0, Exact, ""},
		{"-1", 0, Exact, ""},
		{"abc", 0, Exact, ""},
	} {
		d, err := ParseWide(c.s)
		var got Uint128
		if err == nil {
			got, err = d.Size(c.scale, c.round)
		}
		if (err == nil) != (c.want != "") || err == nil && got.String() != c.want {
			t.Errorf("%s at %d (%d): %s, %v, want %q", c.s, c.scale, c.round, got, err, c.want)
		}
	}
}

func TestParseReal(t *testing.T) {
	for s, want := range map[string]Decimal{
		"0.0001":                   {1, -4},
		"0.123456789012345678949":  {123456789012345679, -18},
		"-0.123456789012345678949": {-123456789012345679, -18},
		"99999999999999999999.9":   {1, 20},
	} {
		if got, err := ParseReal(s); err != nil || got != want {
			t.Errorf("%s: %+v, %v, want %+v", s, got, err, want)
		}
	}
	if got, err := ParseReal("nan"); err == nil {
		t.Errorf("nan: %+v", got)
	}
}

// A group holds 65,535 levels: a deeper book is several messages, and read as one.
func TestDeepBook(t *testing.T) {
	book := sbe.Book{TsEvent: 1, TsRecv: 2, InstrumentId: 7, LastUpdateId: 9}
	for i := range 2*math.MaxUint16 + 3 {
		book.Levels = append(book.Levels, sbe.BookLevels{Px: int64(i), Qty: 1, Side: Bid})
	}
	var b bytes.Buffer
	w := NewWriter(&b)
	if err := w.Write(&book); err != nil {
		t.Fatal(err)
	}
	if err := w.Write(&sbe.Trade{InstrumentId: 8, Side: Bid}); err != nil {
		t.Fatal(err)
	}
	all := b.Bytes()
	r := NewReader(&b)
	m, err := r.Next()
	got, ok := m.(*sbe.Book)
	if err != nil || !ok || !reflect.DeepEqual(*got, book) {
		t.Fatalf("%T, %v", m, err)
	}
	if m, err := r.Next(); err != nil || m.SbeTemplateId() != new(sbe.Trade).SbeTemplateId() {
		t.Errorf("after the book: %T, %v", m, err)
	}
	if _, err := NewReader(bytes.NewReader(all[:len(all)/2])).Next(); !errors.Is(err, io.ErrUnexpectedEOF) {
		t.Errorf("half a book: %v", err)
	}
}

// A file that has a header is whole only with its end, which counts its messages.
func TestFileEnd(t *testing.T) {
	var buf bytes.Buffer
	w := NewWriter(&buf)
	write := func(m Message) {
		t.Helper()
		if err := w.Write(m); err != nil {
			t.Fatal(err)
		}
	}
	write(&sbe.FileHeader{Dataset: []byte("KRK.ARCHIVE"), Interval: NullTime, Levels: NullCount})
	write(&sbe.Trade{InstrumentId: 1})
	noEnd := bytes.Clone(buf.Bytes())
	if err := w.End(); err != nil {
		t.Fatal(err)
	}
	whole := bytes.Clone(buf.Bytes())
	trade := whole[len(noEnd)-4-headerLength-int(new(sbe.Trade).SbeBlockLength()) : len(noEnd)]
	for name, c := range map[string]struct {
		stream []byte
		ok     bool
	}{
		"whole":        {whole, true},
		"two files":    {append(bytes.Clone(whole), whole...), true},
		"no end":       {noEnd, false},
		"one too many": {append(append(bytes.Clone(noEnd), trade...), whole[len(noEnd):]...), false},
		"no header":    {trade, true},
	} {
		r := NewReader(bytes.NewReader(c.stream))
		var err error
		for err == nil {
			_, err = r.Next()
		}
		if errors.Is(err, io.EOF) != c.ok {
			t.Errorf("%s: %v", name, err)
		}
	}
}
