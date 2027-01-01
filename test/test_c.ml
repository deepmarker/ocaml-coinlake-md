(* The C codec: generated from the schema there is, and its writers say what the OCaml
   codec says of the same values. *)
open Core
open Coinlake_md
module S = Md_schema
module _ = Coinlake_md_c

type values = (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t

external write : int -> values -> Bigstring.t -> int = "md_c_write"

let no_px = Int64.min_value
let absent_if null v = Option.some_if (not (Int64.equal v null)) v
let px = absent_if no_px
let id = absent_if (-1L)
let count v = Option.some_if Int64.(v <> 0xFFFF_FFFFL) (Int64.to_int_exn v)

(* The producer's fields, in the order the stub reads them. *)
type ids =
  { publisher_id : int
  ; instrument_id : int
  ; qty_scale : int
  ; ts_recv : int64
  ; sent : int64
  }

let ids_values { publisher_id; instrument_id; qty_scale; ts_recv; sent } =
  Int64.[ of_int publisher_id; of_int instrument_id; of_int qty_scale; ts_recv; sent ]
;;

let ts_in_delta { ts_recv; sent; _ } =
  Int64.(ts_recv - sent)
  |> Int64.to_int_exn
  |> Int.clamp_exn ~min:(-0x8000_0000) ~max:0x7FFF_FFFF
;;

let c_bytes kind ids values =
  let values = ids_values ids @ values in
  let values = Bigarray.(Array1.of_array Int64 C_layout (Array.of_list values)) in
  let buf = Bigstring.init 2048 ~f:(fun _ -> '\xAA') in
  let len = write kind values buf in
  Bigstring.to_string buf ~pos:0 ~len
;;

let ocaml_bytes message =
  let buf = Iobuf.create ~len:2048 in
  S.write buf message;
  Iobuf.flip_lo buf;
  let length = Bytes.create 4 in
  Stdlib.Bytes.set_int32_le length 0 (Int32.of_int_exn (Iobuf.length buf));
  Bytes.to_string length ^ Iobuf.to_string buf
;;

let same name kind ids values message =
  Alcotest.(check string)
    name
    (String.Hexdump.to_string_hum (ocaml_bytes message))
    (String.Hexdump.to_string_hum (c_bytes kind ids values))
;;

let random = Splittable_random.of_int 42
let int lo hi = Splittable_random.int random ~lo ~hi
let any () = Splittable_random.int64 random ~lo:Int64.min_value ~hi:Int64.max_value

(* Any value, and its null one time in four. *)
let or_null null value = if int 0 3 = 0 then null else value
let any_px () = or_null no_px (any ())
let any_id () = or_null (-1L) (Int64.of_int (int 0 Int.max_value))
let any_count () = or_null 0xFFFF_FFFFL (Int64.of_int (int 0 0xFFFF_FFFE))

let any_ids () =
  let sent = Int64.of_int (int 0 2_000_000_000_000_000_000) in
  { publisher_id = int 0 0xFFFE
  ; instrument_id = int 0 0xFFFF_FFFE
  ; qty_scale = int 0 18
  ; sent
  ; ts_recv = Int64.(sent + of_int (int (-4_000_000_000) 4_000_000_000))
  }
;;

let trade () =
  let ids = any_ids () in
  let ts_event, price, qty, sequence = any (), any (), any (), any_id () in
  let side = [| S.Side.Ask; Bid; None |].(int 0 2) in
  let message =
    S.Trade
      { ts_event
      ; ts_recv = Some ids.ts_recv
      ; px = price
      ; qty
      ; sequence = id sequence
      ; ts_in_delta = ts_in_delta ids
      ; instrument_id = ids.instrument_id
      ; publisher_id = ids.publisher_id
      ; px_exponent = -9
      ; qty_exponent = -ids.qty_scale
      ; side
      }
  in
  let letter = Int64.of_int (Char.to_int (S.Side.to_char side)) in
  same "trade" 0 ids [ ts_event; price; qty; letter; sequence ] message
;;

let option_trade () =
  let ids = any_ids () in
  let ts_event, price, qty, sequence = any (), any (), any (), any_id () in
  let mark_px, index_px, iv = any_px (), any_px (), any_count () in
  let iv_exponent = -int 0 18 in
  let side = [| S.Side.Ask; Bid; None |].(int 0 2) in
  let block, combo = int 0 1 = 1, int 0 1 = 1 in
  let message =
    S.Option_trade
      { ts_event
      ; ts_recv = Some ids.ts_recv
      ; px = price
      ; qty
      ; sequence = id sequence
      ; mark_px = px mark_px
      ; index_px = px index_px
      ; ts_in_delta = ts_in_delta ids
      ; instrument_id = ids.instrument_id
      ; iv = count iv
      ; publisher_id = ids.publisher_id
      ; px_exponent = -9
      ; qty_exponent = -ids.qty_scale
      ; mark_exponent = -9
      ; index_exponent = -9
      ; iv_exponent
      ; side
      ; flags = { block; combo }
      }
  in
  let letter = Int64.of_int (Char.to_int (S.Side.to_char side)) in
  let flag b = Int64.of_int (Bool.to_int b) in
  let common = [ ts_event; price; qty; letter; sequence ] in
  let own = [ mark_px; index_px; iv; Int64.of_int iv_exponent; flag block; flag combo ] in
  same "option trade" 3 ids (common @ own) message
;;

let quote () =
  let ids = any_ids () in
  let ts_event, bid_px, ask_px = any (), any_px (), any_px () in
  let bid_qty, ask_qty = any (), any () in
  let bid_count, ask_count, update_id = any_count (), any_count (), any_id () in
  let message =
    S.Quote
      { ts_event
      ; ts_recv = ids.ts_recv
      ; bid_px = px bid_px
      ; bid_qty
      ; ask_px = px ask_px
      ; ask_qty
      ; update_id = id update_id
      ; bid_count = count bid_count
      ; ask_count = count ask_count
      ; ts_in_delta = ts_in_delta ids
      ; instrument_id = ids.instrument_id
      ; publisher_id = ids.publisher_id
      ; px_exponent = -9
      ; qty_exponent = -ids.qty_scale
      }
  in
  let values =
    [ ts_event; bid_px; ask_px; bid_qty; ask_qty; bid_count; ask_count; update_id ]
  in
  same "quote" 1 ids values message
;;

let book () =
  let ids = any_ids () in
  let ts_event, first, last, price = any (), any_id (), any_id (), any () in
  let snapshot, levels = int 0 1 = 1, int 0 50 in
  let level i : S.Book.Levels.t =
    { px = price; qty = Int64.of_int i; side = (if i % 2 = 0 then Bid else Ask) }
  in
  let flags : S.Book_flags.t =
    { snapshot
    ; includes_rpi = false
    ; capped = false
    ; maybe_bad = false
    ; continued = false
    }
  in
  let message =
    S.Book
      { ts_event
      ; ts_recv = ids.ts_recv
      ; session_id = 0L
      ; first_update_id = id first
      ; last_update_id = id last
      ; ts_in_delta = ts_in_delta ids
      ; instrument_id = ids.instrument_id
      ; coverage = None
      ; publisher_id = ids.publisher_id
      ; px_exponent = -9
      ; qty_exponent = -ids.qty_scale
      ; origin = None
      ; rule = None
      ; flags
      ; levels = List.init levels ~f:level
      }
  in
  let values =
    [ ts_event; first; last; Int64.of_int (Bool.to_int snapshot); Int64.of_int levels; price ]
  in
  same "book" 2 ids values message
;;

let option_ticker () =
  let ids = any_ids () in
  let ts_event = any () in
  let prices = Array.init 12 ~f:(fun _ -> any_px ()) in
  let ivs = Array.init 3 ~f:(fun _ -> any_count ()) in
  let greeks_exponent, iv_exponent = -int 0 18, -int 0 18 in
  let message =
    S.Option_ticker
      { ts_event
      ; ts_recv = ids.ts_recv
      ; mark_px = px prices.(0)
      ; forward_px = px prices.(1)
      ; index_px = px prices.(2)
      ; open_interest = px prices.(3)
      ; delta = px prices.(4)
      ; gamma = px prices.(5)
      ; vega = px prices.(6)
      ; theta = px prices.(7)
      ; rho = px prices.(8)
      ; ts_in_delta = ts_in_delta ids
      ; instrument_id = ids.instrument_id
      ; mark_iv = count ivs.(0)
      ; bid_iv = count ivs.(1)
      ; ask_iv = count ivs.(2)
      ; publisher_id = ids.publisher_id
      ; mark_exponent = -9
      ; forward_exponent = -9
      ; index_exponent = -9
      ; qty_exponent = -ids.qty_scale
      ; greeks_exponent
      ; iv_exponent
      ; bid_px = px prices.(9)
      ; ask_px = px prices.(10)
      ; volume = px prices.(11)
      }
  in
  let values =
    (ts_event :: Array.to_list prices)
    @ Array.to_list ivs
    @ Int64.[ of_int greeks_exponent; of_int iv_exponent ]
  in
  same "option ticker" 4 ids values message
;;

let many f () =
  for _ = 1 to 1000 do
    f ()
  done
;;

(* The header says what it was generated from. *)
let test_current () =
  let schema = Md5.to_hex (Md5.digest_string (In_channel.read_all "coinlake_md.xml")) in
  let header = In_channel.with_file "coinlake_md_sbe.h" ~f:(In_channel.input_lines) in
  let marked = String.is_substring ~substring:("schema md5: " ^ schema) in
  Alcotest.(check bool)
    "coinlake_md_sbe.h is of this schema (else run gen.sh)"
    true
    (List.exists (List.take header 5) ~f:marked)
;;

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run
    "coinlake_md C"
    [ "generated", [ case "current" test_current ]
    ; ( "the OCaml codec's bytes"
      , [ case "trade" (many trade)
        ; case "option trade" (many option_trade)
        ; case "quote" (many quote)
        ; case "book" (many book)
        ; case "option ticker" (many option_ticker)
        ] )
    ]
;;
