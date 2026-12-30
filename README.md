# coinlake_md

Coinlake's market data messages: what the live workers put on Aeron. SBE, defined in
[`lib/coinlake_md.xml`](lib/coinlake_md.xml) and compiled to an OCaml codec by
[`sbec`](https://github.com/deepmarker/ocaml-sbe) on every build.

- `Coinlake_md.Writer` writes messages one after the other into a buffer, each preceded by
  its length.
- `Coinlake_md.Reader.iter` reads such a run; a message newer than the reader is skipped.
- `Coinlake_md.Symbol_map` resolves instruments from the stream's own `Instrument` messages.

```sh
dune build && dune test
```
