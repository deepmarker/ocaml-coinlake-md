// Package md reads and writes Coinlake's market data messages: the format the live
// workers put on Aeron, and what an export is reconstructed into before it is encoded for
// the customer. The messages are defined by lib/coinlake_md.xml; package sbe is generated
// from it (gen.sh).
//
// A stream is messages one after the other, each preceded by its length: a
// little-endian uint32 that does not count itself.
package md

import (
	"bytes"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"math"

	"github.com/deepmarker/ocaml-coinlake-md/go/md/sbe"
)

// What an optional field holds when it is absent.
const (
	NullTime  = math.MinInt64  // int64, a price too
	NullID    = math.MaxUint64 // uint64
	NullCount = math.MaxUint32 // uint32
)

// The sides, by DBN's letters. On a trade, the aggressor's.
const (
	Ask    = sbe.SideEnum('A')
	Bid    = sbe.SideEnum('B')
	NoSide = sbe.SideEnum('N')
)

const headerLength = 8

// maxMessage bounds what a length may claim: a book of 65,535 orders is 2 MB.
const maxMessage = 1 << 24

// Message is one message of the schema: a pointer to one of the sbe structs.
type Message interface {
	Encode(m *sbe.SbeGoMarshaller, w io.Writer, rangeCheck bool) error
	Decode(m *sbe.SbeGoMarshaller, r io.Reader, actingVersion, blockLength uint16, rangeCheck bool) error
	SbeBlockLength() uint16
	SbeTemplateId() uint16
	SbeSchemaId() uint16
	SbeSchemaVersion() uint16
}

// Writer writes messages to a stream.
type Writer struct {
	n   uint64 // messages written
	w   io.Writer
	m   *sbe.SbeGoMarshaller
	buf bytes.Buffer
}

func NewWriter(w io.Writer) *Writer { return &Writer{w: w, m: sbe.NewSbeGoMarshaller()} }

// Write writes one message, with one call to the underlying writer. A book of more levels
// than a group holds goes on in the messages after, which Reader joins.
func (w *Writer) Write(msg Message) error {
	b, ok := msg.(*sbe.Book)
	if !ok || len(b.Levels) <= math.MaxUint16 {
		return w.write(msg)
	}
	part := *b
	for levels := b.Levels; len(levels) > 0; levels = levels[len(part.Levels):] {
		part.Levels = levels[:min(len(levels), math.MaxUint16)]
		part.Flags[sbe.BookFlagsChoice.Continued] = len(part.Levels) < len(levels)
		if err := w.write(&part); err != nil {
			return err
		}
	}
	return nil
}

func (w *Writer) write(msg Message) error {
	w.buf.Reset()
	var head [4 + headerLength]byte
	binary.LittleEndian.PutUint16(head[4:], msg.SbeBlockLength())
	binary.LittleEndian.PutUint16(head[6:], msg.SbeTemplateId())
	binary.LittleEndian.PutUint16(head[8:], msg.SbeSchemaId())
	binary.LittleEndian.PutUint16(head[10:], msg.SbeSchemaVersion())
	w.buf.Write(head[:])
	if err := msg.Encode(w.m, &w.buf, false); err != nil {
		return err
	}
	b := w.buf.Bytes()
	if len(b)-4 > maxMessage {
		return fmt.Errorf("md: message of %d bytes", len(b)-4)
	}
	binary.LittleEndian.PutUint32(b, uint32(len(b)-4))
	_, err := w.w.Write(b)
	w.n++
	return err
}

// End writes the message that says a file is whole.
func (w *Writer) End() error { return w.write(&sbe.FileEnd{Messages: w.n}) }

// Reader reads a stream.
type Reader struct {
	r    io.Reader
	m    *sbe.SbeGoMarshaller
	buf  []byte
	body bytes.Reader
	n    uint64 // messages read
	file bool   // within a file: its header is read, not its end

	header     sbe.FileHeader
	end        sbe.FileEnd
	instrument sbe.Instrument
	trade      sbe.Trade
	option     sbe.OptionTrade
	ticker     sbe.OptionTicker
	quote      sbe.Quote
	statistic  sbe.Statistic
	bookLost   sbe.BookLost
	candle     sbe.Candle
	book, rest sbe.Book
}

func NewReader(r io.Reader) *Reader { return &Reader{r: r, m: sbe.NewSbeGoMarshaller()} }

// Next is the next message, valid until the call after: the reader uses one struct for
// each kind. It is io.EOF at the end of the stream, io.ErrUnexpectedEOF where the stream
// stops within a message, or a file before its FileEnd. A message newer than this package
// is passed over.
func (r *Reader) Next() (Message, error) {
	for {
		msg, err := r.next(&r.book)
		switch {
		case err != nil:
			if errors.Is(err, io.EOF) && r.file {
				err = io.ErrUnexpectedEOF
			}
			return nil, err
		case msg == Message(&r.header):
			r.file = true
		case msg == Message(&r.end):
			if want := r.n - 1; r.end.Messages != want {
				return nil, fmt.Errorf("md: a file of %d messages has %d", r.end.Messages, want)
			}
			r.file, r.n = false, 0
		}
		if b, ok := msg.(*sbe.Book); ok {
			return msg, r.join(b)
		}
		if msg != nil {
			return msg, nil
		}
	}
}

// join adds to b the levels that go on in the messages after it.
func (r *Reader) join(b *sbe.Book) error {
	continued := &b.Flags[sbe.BookFlagsChoice.Continued]
	for *continued {
		msg, err := r.next(&r.rest)
		if err != nil {
			if errors.Is(err, io.EOF) {
				err = io.ErrUnexpectedEOF
			}
			return err
		}
		if msg != Message(&r.rest) || r.rest.InstrumentId != b.InstrumentId {
			return fmt.Errorf("md: a book of instrument %d is not continued", b.InstrumentId)
		}
		b.Levels = append(b.Levels, r.rest.Levels...)
		*continued = r.rest.Flags[sbe.BookFlagsChoice.Continued]
	}
	return nil
}

// next reads one message, a book into the one given.
func (r *Reader) next(book *sbe.Book) (Message, error) {
	var size [4]byte
	if _, err := io.ReadFull(r.r, size[:]); err != nil {
		return nil, err
	}
	n := int(binary.LittleEndian.Uint32(size[:]))
	if n < headerLength || n > maxMessage {
		return nil, fmt.Errorf("md: a message of %d bytes", n)
	}
	if cap(r.buf) < n {
		r.buf = make([]byte, n)
	}
	b := r.buf[:n]
	if _, err := io.ReadFull(r.r, b); err != nil {
		if errors.Is(err, io.EOF) {
			err = io.ErrUnexpectedEOF
		}
		return nil, err
	}
	r.n++
	blockLength, template := binary.LittleEndian.Uint16(b), binary.LittleEndian.Uint16(b[2:])
	schema, version := binary.LittleEndian.Uint16(b[4:]), binary.LittleEndian.Uint16(b[6:])
	if want := r.trade.SbeSchemaId(); schema != want {
		return nil, fmt.Errorf("md: message of schema %d, not %d", schema, want)
	}
	msg := r.message(template, book)
	if msg == nil {
		return nil, nil
	}
	r.body.Reset(b[headerLength:])
	if err := msg.Decode(r.m, &r.body, version, blockLength, false); err != nil {
		return nil, fmt.Errorf("md: message of template %d: %w", template, err)
	}
	return msg, nil
}

func (r *Reader) message(template uint16, book *sbe.Book) Message {
	for _, m := range [...]Message{&r.trade, &r.option, book, &r.candle, &r.statistic, &r.quote, &r.ticker, &r.instrument, &r.bookLost, &r.header, &r.end} {
		if m.SbeTemplateId() == template {
			return m
		}
	}
	if m := new(sbe.OrderBook); m.SbeTemplateId() == template {
		return m
	}
	return nil
}
