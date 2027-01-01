open Core
module Time_ns = Time_ns_unix
open Coinlake_md
module S = Md_schema

let message = Alcotest.testable (fun ppf m -> Sexp.pp_hum ppf (S.sexp_of_t m)) S.equal
let ns = Time_ns.to_int63_ns_since_epoch
let i64 ts = Int63.to_int64 (ns ts)
let ts_event = Time_ns.of_string_with_utc_offset "2026-12-30 15:09:19.294673231Z"
let ts_recv = Time_ns.add ts_event (Time_ns.Span.of_int_us 1500)
let iobuf w = Iobuf.of_bigstring (Writer.buffer w) ~len:(Writer.length w)

let events buf =
  let q = Queue.create () in
  let result = Reader.iter buf ~f:(Queue.enqueue q) in
  Queue.to_list q, result
;;

let read w =
  match events (iobuf w) with
  | events, Ok () ->
    List.map events ~f:(function
      | Reader.Message m -> m
      | Skipped { template_id } -> failwithf "skipped %d" template_id ())
  | _, Error e -> Error.raise e
;;

(* The bytes of [m] as the generated codec writes them, with its length ahead. *)
let generated m =
  let buf = Iobuf.create ~len:(1 lsl 21) in
  Iobuf.advance buf 4;
  S.write buf m;
  let n = Iobuf.length_lo buf - 4 in
  Iobuf.reset buf;
  Iobuf.Poke.uint32_le_trunc buf ~pos:0 n;
  Iobuf.Peek.stringo buf ~pos:0 ~len:(n + 4)
;;

let check_same name w expected =
  Alcotest.(check (list message)) (name ^ ": read back") expected (read w);
  Alcotest.(check string)
    (name ^ ": the generated codec's bytes")
    (String.concat (List.map expected ~f:generated))
    (Bigstring.to_string (Writer.buffer w) ~len:(Writer.length w))
;;

let write_trade ?(instrument_id = 7) ?(sequence = 1) ?(ts_in_delta = 1_500_000) w ~qty =
  Writer.trade
    w
    ~publisher_id:2
    ~instrument_id
    ~ts_event
    ~ts_recv
    ~ts_in_delta
    ~px:110_000
    ~px_exponent:(-5)
    ~qty
    ~qty_exponent:(-8)
    ~sequence
    ~side:Bid
;;

let trade ?(sequence = Some 1L) qty : S.t =
  Trade
    { ts_event = i64 ts_event
    ; ts_recv = Some (i64 ts_recv)
    ; px = 110_000L
    ; qty
    ; sequence
    ; ts_in_delta = 1_500_000
    ; instrument_id = 7
    ; publisher_id = 2
    ; px_exponent = -5
    ; qty_exponent = -8
    ; side = Bid
    }
;;

(* The sizes DBN could not say: 43 went out as 0.05, 25,000 as 3.29. *)
let test_sizes () =
  let sizes = [ 42; 43; 100; 25_000; 977_524 ] in
  let w = Writer.create () in
  List.iter sizes ~f:(fun q -> write_trade w ~qty:(q * 100_000_000));
  check_same
    "sizes"
    w
    (List.map sizes ~f:(fun q -> trade (Int64.of_int (q * 100_000_000))));
  Alcotest.(check int) "messages" (List.length sizes) (Writer.messages w)
;;

let test_absent () =
  let w = Writer.create () in
  write_trade w ~qty:1 ~sequence:Writer.no_id;
  Writer.quote
    w
    ~publisher_id:2
    ~instrument_id:7
    ~ts_event
    ~ts_recv
    ~ts_in_delta:0
    ~px_exponent:(-1)
    ~qty_exponent:(-8)
    ~bid_px:Writer.no_px
    ~bid_qty:0
    ~ask_px:5
    ~ask_qty:6
    ~bid_count:Writer.no_count
    ~ask_count:3
    ~update_id:Writer.no_id;
  check_same
    "absent fields"
    w
    [ trade ~sequence:None 1L
    ; Quote
        { ts_event = i64 ts_event
        ; ts_recv = i64 ts_recv
        ; bid_px = None
        ; bid_qty = 0L
        ; ask_px = Some 5L
        ; ask_qty = 6L
        ; update_id = None
        ; bid_count = None
        ; ask_count = Some 3
        ; ts_in_delta = 0
        ; instrument_id = 7
        ; publisher_id = 2
        ; px_exponent = -1
        ; qty_exponent = -8
        }
    ]
;;

let test_options () =
  let w = Writer.create ~capacity:1 () in
  let trade ~mark_px ~iv flags =
    Writer.option_trade
      w
      ~publisher_id:2
      ~instrument_id:7
      ~ts_event
      ~ts_recv
      ~ts_in_delta:(-3)
      ~px:4
      ~px_exponent:(-4)
      ~qty:5
      ~qty_exponent:(-1)
      ~sequence:28
      ~mark_px
      ~mark_exponent:(-9)
      ~index_px:6
      ~index_exponent:(-8)
      ~iv
      ~iv_exponent:(-2)
      ~side:Ask
      ~flags
  in
  let ticker ~forward_px ~rho ~bid_iv ~bid_px ~volume =
    Writer.option_ticker
      w
      ~publisher_id:2
      ~instrument_id:7
      ~ts_event
      ~ts_recv
      ~ts_in_delta:(-3)
      ~mark_px:11
      ~mark_exponent:(-9)
      ~forward_px
      ~forward_exponent:(-8)
      ~index_px:13
      ~index_exponent:(-7)
      ~open_interest:14
      ~qty_exponent:(-1)
      ~delta:(-15)
      ~gamma:16
      ~vega:17
      ~theta:(-18)
      ~rho
      ~greeks_exponent:(-6)
      ~mark_iv:20
      ~bid_iv
      ~ask_iv:22
      ~iv_exponent:(-2)
      ~bid_px
      ~ask_px:24
      ~volume
  in
  let combo : S.Trade_flags.t = { block = false; combo = true } in
  let block : S.Trade_flags.t = { block = true; combo = false } in
  trade ~mark_px:3 ~iv:7416 combo;
  trade ~mark_px:Writer.no_px ~iv:Writer.no_count block;
  ticker ~forward_px:12 ~rho:19 ~bid_iv:21 ~bid_px:23 ~volume:25;
  ticker
    ~forward_px:Writer.no_px
    ~rho:Writer.no_px
    ~bid_iv:Writer.no_count
    ~bid_px:Writer.no_px
    ~volume:Writer.no_px;
  let expect_trade mark_px iv flags : S.t =
    Option_trade
      { ts_event = i64 ts_event
      ; ts_recv = Some (i64 ts_recv)
      ; px = 4L
      ; qty = 5L
      ; sequence = Some 28L
      ; mark_px
      ; index_px = Some 6L
      ; ts_in_delta = -3
      ; instrument_id = 7
      ; iv
      ; publisher_id = 2
      ; px_exponent = -4
      ; qty_exponent = -1
      ; mark_exponent = -9
      ; index_exponent = -8
      ; iv_exponent = -2
      ; side = Ask
      ; flags
      }
  in
  let expect_ticker forward_px rho bid_iv bid_px volume : S.t =
    Option_ticker
      { ts_event = i64 ts_event
      ; ts_recv = i64 ts_recv
      ; mark_px = Some 11L
      ; forward_px
      ; index_px = Some 13L
      ; open_interest = Some 14L
      ; delta = Some (-15L)
      ; gamma = Some 16L
      ; vega = Some 17L
      ; theta = Some (-18L)
      ; rho
      ; ts_in_delta = -3
      ; instrument_id = 7
      ; mark_iv = Some 20
      ; bid_iv
      ; ask_iv = Some 22
      ; publisher_id = 2
      ; mark_exponent = -9
      ; forward_exponent = -8
      ; index_exponent = -7
      ; qty_exponent = -1
      ; greeks_exponent = -6
      ; iv_exponent = -2
      ; bid_px
      ; ask_px = Some 24L
      ; volume
      }
  in
  check_same
    "options"
    w
    [ expect_trade (Some 3L) (Some 7416) combo
    ; expect_trade None None block
    ; expect_ticker (Some 12L) (Some 19L) (Some 21) (Some 23L) (Some 25L)
    ; expect_ticker None None None None None
    ]
;;

let test_instrument () =
  let w = Writer.create () in
  let one valid_to =
    Writer.instrument
      w
      ~ts_event
      ~valid_from:ts_event
      ~valid_to
      ~publisher_id:2
      ~instrument_id:7
      ~raw_symbol:"EUR/USD"
  in
  one None;
  one (Some ts_recv);
  let expect valid_to : S.t =
    Instrument
      { ts_event = i64 ts_event
      ; valid_from = i64 ts_event
      ; valid_to
      ; instrument_id = 7
      ; publisher_id = 2
      ; raw_symbol = "EUR/USD"
      }
  in
  check_same "instrument" w [ expect None; expect (Some (i64 ts_recv)) ]
;;

let source : Provenance.t =
  { session_id = 0xcbf2_9ce4_8422_2325L
  ; first_update_id = None
  ; last_update_id = Some 13L
  ; coverage = Some 1000
  ; origin = Some Inband
  ; rule = Some Futures
  ; snapshot = true
  ; includes_rpi = false
  ; capped = true
  }
;;

let write_book ?(first = 10) ?(last = 12) ?(snapshot = false) w levels =
  Writer.book_start
    w
    ~publisher_id:2
    ~instrument_id:7
    ~ts_event
    ~ts_recv
    ~ts_in_delta:(-3)
    ~px_exponent:(-5)
    ~qty_exponent:(-8)
    ~first_update_id:first
    ~last_update_id:last
    ~snapshot;
  List.iter levels ~f:(fun (px, qty, side) -> Writer.level w ~px ~qty ~side);
  Writer.book_end w
;;

let flags snapshot =
  { S.Book_flags.snapshot; includes_rpi = false; capped = false; maybe_bad = false; continued = false }
;;

let book ?(first = Some 10L) ?(last = Some 12L) ?(snapshot = false) levels : S.Book.t =
  { ts_event = i64 ts_event
  ; ts_recv = i64 ts_recv
  ; session_id = 0L
  ; first_update_id = first
  ; last_update_id = last
  ; ts_in_delta = -3
  ; instrument_id = 7
  ; coverage = None
  ; publisher_id = 2
  ; px_exponent = -5
  ; qty_exponent = -8
  ; origin = None
  ; rule = None
  ; flags = flags snapshot
  ; levels =
      List.map levels ~f:(fun (px, qty, side) ->
        { S.Book.Levels.px = Int64.of_int px; qty = Int64.of_int qty; side })
  }
;;

let stamped (b : S.Book.t) : S.Book.t =
  { b with
    session_id = source.session_id
  ; last_update_id = Some 13L
  ; coverage = Some 1000
  ; origin = Some Inband
  ; rule = Some Futures
  ; flags = { (flags true) with capped = true }
  }
;;

let levels n : (int * int * S.Side.t) list =
  List.init n ~f:(fun i ->
    i + 1, i * 10_000_000_000, if i % 2 = 0 then S.Side.Bid else Ask)
;;

(* The buffer starts small, so these grow it in the middle of a book. *)
let test_books () =
  let w = Writer.create ~capacity:1 () in
  let sizes = [ 0; 1; 3; 2_000; 65_534 ] in
  List.iter sizes ~f:(fun n -> write_book w (levels n));
  write_book w (levels 2) ~first:Writer.no_id ~last:Writer.no_id ~snapshot:true;
  check_same
    "books"
    w
    (List.map sizes ~f:(fun n -> S.Book (book (levels n)))
     @ [ S.Book (book (levels 2) ~first:None ~last:None ~snapshot:true) ])
;;

let write_orders w orders =
  Writer.order_book_start
    w
    ~publisher_id:2
    ~instrument_id:7
    ~ts_event
    ~ts_recv
    ~ts_in_delta:(-3)
    ~px_exponent:(-5)
    ~qty_exponent:(-8)
    ~first_update_id:Writer.no_id
    ~last_update_id:Writer.no_id
    ~snapshot:false;
  List.iter orders ~f:(fun order_id ->
    Writer.order
      w
      ~order_id
      ~ts_order:ts_event
      ~px:3
      ~qty:4
      ~side:Ask
      ~action:Cancel);
  Writer.book_end w
;;

let order_book orders : S.Order_book.t =
  let b = book [] in
  { ts_event = b.ts_event
  ; ts_recv = b.ts_recv
  ; session_id = 0L
  ; first_update_id = None
  ; last_update_id = None
  ; ts_in_delta = -3
  ; instrument_id = 7
  ; coverage = None
  ; publisher_id = 2
  ; px_exponent = -5
  ; qty_exponent = -8
  ; origin = None
  ; rule = None
  ; flags = b.flags
  ; orders =
      List.map orders ~f:(fun order_id : S.Order_book.Orders.t ->
        { order_id
        ; ts_order = i64 ts_event
        ; px = 3L
        ; qty = 4L
        ; side = Ask
        ; action = Cancel
        })
  }
;;

let test_order_book () =
  let w = Writer.create ~capacity:1 () in
  let ids = [ 1L; Int64.min_value; -1L ] in
  write_orders w ids;
  write_orders w [];
  check_same
    "order books"
    w
    [ Order_book (order_book ids); Order_book (order_book []) ]
;;

(* What the connection knows goes on the books written since, and on nothing else. *)
let test_stamp () =
  let w = Writer.create () in
  write_book w (levels 1);
  let from = Writer.length w in
  write_trade w ~qty:1;
  write_book w (levels 2);
  write_orders w [ 5L ];
  Writer.stamp w ~from source;
  let o = order_book [ 5L ] in
  let as_book = stamped (book []) in
  check_same
    "stamped"
    w
    [ Book (book (levels 1))
    ; trade 1L
    ; Book (stamped (book (levels 2)))
    ; Order_book
        { o with
          session_id = as_book.session_id
        ; last_update_id = as_book.last_update_id
        ; coverage = as_book.coverage
        ; origin = as_book.origin
        ; rule = as_book.rule
        ; flags = as_book.flags
        }
    ]
;;

let test_statistic_and_loss () =
  let w = Writer.create () in
  Writer.statistic
    w
    ~publisher_id:2
    ~instrument_id:7
    ~ts_event
    ~ts_recv
    ~ts_ref:ts_recv
    ~stat_type:Funding_Rate8h
    ~measure:Price
    ~value:(-125_000)
    ~exponent:(-9)
    ();
  let lost instrument_id loss =
    Writer.book_lost w ~publisher_id:2 ~instrument_id ~ts_event ~session_id:9L ~loss
  in
  lost (Some 7) Source_lost;
  lost None Transport_lost;
  let expect_lost instrument_id loss : S.t =
    Book_lost { ts_event = i64 ts_event; session_id = 9L; instrument_id; publisher_id = 2; loss }
  in
  check_same
    "a statistic and two losses"
    w
    [ Statistic
        { ts_event = i64 ts_event
        ; ts_recv = Some (i64 ts_recv)
        ; ts_ref = Some (i64 ts_recv)
        ; value = -125_000L
        ; ts_in_delta = 0
        ; instrument_id = 7
        ; publisher_id = 2
        ; stat_type = Funding_Rate8h
        ; exponent = -9
        ; measure = Price
        ; interval = None
        }
    ; expect_lost (Some 7) Source_lost
    ; expect_lost None Transport_lost
    ]
;;

(* A transit past what the field holds is held to its bound; the message still goes. *)
let test_late_message () =
  let w = Writer.create () in
  write_trade w ~qty:1 ~ts_in_delta:(1 lsl 40);
  match read w with
  | [ Trade t ] -> Alcotest.(check int) "bound" 0x7FFF_FFFF t.ts_in_delta
  | _ -> Alcotest.fail "not one trade"
;;

(* Bytes another encoder wrote are taken as whole messages or not at all. *)
let test_raw () =
  let src = Writer.create () in
  write_trade src ~qty:1;
  write_book src (levels 2);
  let bytes = Writer.length src in
  let w = Writer.create ~capacity:1 () in
  let buf, pos = Writer.reserve_raw w bytes in
  Bigstring.blit ~src:(Writer.buffer src) ~src_pos:0 ~dst:buf ~dst_pos:pos ~len:bytes;
  (match Writer.commit_raw w ~bytes:(bytes - 1) with
   | () -> Alcotest.fail "half a message was taken"
   | exception Invalid_argument _ -> ());
  Writer.commit_raw w ~bytes;
  Alcotest.(check int) "messages" 2 (Writer.messages w);
  check_same "raw" w [ trade 1L; Book (book (levels 2)) ]
;;

(* The seconds a rate covers, which most statistics do not have. *)
let test_statistic_interval () =
  let interval interval =
    let write w =
      Writer.statistic
        w
        ~publisher_id:2
        ~instrument_id:7
        ~ts_event
        ~ts_recv
        ?interval
        ~stat_type:Funding_Rate8h
        ~measure:Price
        ~value:1
        ~exponent:(-4)
        ()
    in
    match Writer.collect write with
    | [ Statistic s ] -> s.interval
    | _ -> Alcotest.fail "not one statistic"
  in
  Alcotest.(check (option int)) "eight hours" (Some 28_800) (interval (Some 28_800));
  Alcotest.(check (option int)) "none" None (interval None)
;;

let test_statistic_scale () =
  let one value =
    match
      Writer.collect (fun w ->
        Scaled.price_statistic
          w
          ~publisher_id:2
          ~instrument_id:7
          ~ts_event
          ~ts_recv
          Open_Interest
          (Bigdecimal.of_string value))
    with
    | [ Statistic s ] -> Int64.to_string s.value, s.exponent
    | _ -> Alcotest.fail "not one statistic"
  in
  let same = Alcotest.(check (pair string int)) in
  same "a price's decimals" ("1500000000", -9) (one "1.5");
  same "whole when too large for them" ("-90000000000000", 0) (one "-90000000000000.2")
;;

let raises name f =
  match f () with
  | () -> Alcotest.failf "%s: accepted" name
  | exception Writer.Out_of_range _ -> ()
;;

(* Nothing is cut to fit, and what raised can be undone. *)
let test_out_of_range () =
  let w = Writer.create () in
  write_trade w ~qty:1;
  let length = Writer.length w
  and messages = Writer.messages w in
  raises "instrument id" (fun () -> write_trade w ~qty:1 ~instrument_id:(1 lsl 32));
  raises "sequence" (fun () -> write_trade w ~qty:1 ~sequence:(-2));
  raises "levels" (fun () -> write_book w (levels 65_535));
  Writer.truncate w ~length ~messages;
  write_book w (levels 1);
  check_same "after a refusal" w [ trade 1L; Book (book (levels 1)) ]
;;

(* A message this reader does not know, between two it does. *)
let test_unknown_skipped () =
  let w = Writer.create () in
  write_trade w ~qty:1;
  let second = Writer.length w in
  write_book w (levels 3);
  write_trade w ~qty:2;
  Bigstring.set_uint16_le_exn (Writer.buffer w) ~pos:(second + 6) 99;
  match events (iobuf w) with
  | [ Message a; Skipped { template_id = 99 }; Message b ], Ok () ->
    Alcotest.(check (list message)) "the others" [ trade 1L; trade 2L ] [ a; b ]
  | events, _ -> Alcotest.failf "%d event(s)" (List.length events)
;;

(* Cut anywhere, a run of messages gives the whole ones, then an error, never an
   exception. *)
let test_truncated () =
  let w = Writer.create () in
  write_trade w ~qty:1;
  let one = Writer.length w in
  write_book w (levels 3);
  for len = 1 to Writer.length w - 1 do
    if len <> one
    then (
      let got, result = events (Iobuf.of_bigstring (Writer.buffer w) ~len) in
      Alcotest.(check int) "whole messages" (Bool.to_int (len > one)) (List.length got);
      Alcotest.(check bool) "error" true (Or_error.is_error result))
  done
;;

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run
    "Coinlake market data"
    [ ( "wire"
      , [ case "sizes beyond 32 bits" test_sizes
        ; case "absent fields" test_absent
        ; case "options" test_options
        ; case "instrument" test_instrument
        ; case "books" test_books
        ; case "order books" test_order_book
        ; case "provenance is stamped on books" test_stamp
        ; case "statistic and losses" test_statistic_and_loss
        ; case "a late message" test_late_message
        ; case "bytes of another encoder" test_raw
        ; case "a statistic's interval" test_statistic_interval
        ; case "a large statistic" test_statistic_scale
        ; case "nothing is cut to fit" test_out_of_range
        ; case "an unknown message is skipped" test_unknown_skipped
        ; case "a cut run ends in an error" test_truncated
        ] )
    ]
;;
