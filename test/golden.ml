(* One message of each kind, for the codecs of other languages to be checked against:
   dm's go/coinlake/md reads golden.bin and must find these values and write these bytes. *)
open Core
open Coinlake_md
module S = Md_schema

let ts_event = 1_798_646_959_294_673_231L
let ts_recv = 1_798_646_959_296_173_231L

let trade : S.Trade.t =
  { ts_event
  ; ts_recv = Some ts_recv
  ; px = 110_000L
  ; qty = 982_041_788_389_00L
  ; sequence = Some 5_000_000_000L
  ; ts_in_delta = 1_500_000
  ; instrument_id = 7
  ; publisher_id = 40_002
  ; px_exponent = -5
  ; qty_exponent = -2
  ; side = Bid
  }
;;

let book : S.Book.t =
  { ts_event
  ; ts_recv
  ; session_id = 9L
  ; first_update_id = Some 10L
  ; last_update_id = Some 12L
  ; ts_in_delta = -3
  ; instrument_id = 7
  ; coverage = Some 1000
  ; publisher_id = 40_002
  ; px_exponent = -5
  ; qty_exponent = -8
  ; origin = Some Inband
  ; rule = Some Futures
  ; flags = { snapshot = true; includes_rpi = false; capped = true; maybe_bad = false; continued = false }
  ; levels = [ { px = 1L; qty = 2L; side = Bid }; { px = 3L; qty = 0L; side = Ask } ]
  }
;;

let messages : S.t list =
  [ Instrument
      { ts_event
      ; valid_from = ts_event
      ; valid_to = None
      ; instrument_id = 7
      ; publisher_id = 40_002
      ; raw_symbol = "EUR/USD"
      }
  ; Trade trade
  ; Trade { trade with ts_recv = None; sequence = None; side = None }
  ; Quote
      { ts_event
      ; ts_recv
      ; bid_px = None
      ; bid_qty = 0L
      ; ask_px = Some 5L
      ; ask_qty = 6L
      ; update_id = Some 8L
      ; bid_count = None
      ; ask_count = Some 3
      ; ts_in_delta = 0
      ; instrument_id = 7
      ; publisher_id = 40_002
      ; px_exponent = -1
      ; qty_exponent = -8
      }
  ; Book book
  ; Order_book
      { ts_event
      ; ts_recv
      ; session_id = 9L
      ; first_update_id = None
      ; last_update_id = None
      ; ts_in_delta = -3
      ; instrument_id = 7
      ; coverage = None
      ; publisher_id = 40_002
      ; px_exponent = -5
      ; qty_exponent = -8
      ; origin = None
      ; rule = Some Checksummed
      ; flags = { snapshot = false; includes_rpi = false; capped = false; maybe_bad = true; continued = false }
      ; orders =
          [ { order_id = -1L; ts_order = ts_event; px = 3L; qty = 4L; side = Ask; action = Cancel } ]
      }
  ; Book_lost
      { ts_event
      ; session_id = 9L
      ; instrument_id = None
      ; publisher_id = 40_002
      ; loss = Transport_lost
      }
  ; Statistic
      { ts_event
      ; ts_recv = None
      ; ts_ref = Some ts_recv
      ; value = -125_000L
      ; ts_in_delta = 0
      ; instrument_id = 7
      ; publisher_id = 40_002
      ; stat_type = Funding_Rate
      ; exponent = -9
      ; measure = Price
      ; interval = Some 28_800
      }
  ; Candle
      { ts_event
      ; open_ = 1L
      ; high = 4L
      ; low = -1L
      ; close = 2L
      ; volume_low = -1L
      ; volume_high = 5L
      ; span = 86_400
      ; instrument_id = 7
      ; publisher_id = 40_002
      ; px_exponent = -9
      ; qty_exponent = -8
      }
  ; Option_trade
      { ts_event
      ; ts_recv = None
      ; px = 4L
      ; qty = 1L
      ; sequence = Some 28L
      ; mark_px = Some 31_315_999L
      ; index_px = Some 7_374_235L
      ; ts_in_delta = 0
      ; instrument_id = 7
      ; iv = Some 7416
      ; publisher_id = 40_002
      ; px_exponent = -4
      ; qty_exponent = -1
      ; mark_exponent = -8
      ; index_exponent = -2
      ; iv_exponent = -2
      ; side = Ask
      ; flags = { block = false; combo = true }
      }
  ; Option_ticker
      { ts_event
      ; ts_recv
      ; mark_px = Some 17_200_000L
      ; forward_px = Some 63_951_880_000_000L
      ; index_px = None
      ; open_interest = Some 100L
      ; delta = Some (-21_381_000L)
      ; gamma = Some 24_000L
      ; vega = Some 1_203_114_000L
      ; theta = Some (-11_701_313_000L)
      ; rho = None
      ; ts_in_delta = 1_500_000
      ; instrument_id = 7
      ; mark_iv = Some 2962
      ; bid_iv = None
      ; ask_iv = Some 3600
      ; publisher_id = 32_780
      ; mark_exponent = -9
      ; forward_exponent = -8
      ; index_exponent = -7
      ; qty_exponent = -1
      ; greeks_exponent = -8
      ; iv_exponent = -2
      ; bid_px = None
      ; ask_px = Some 17_500_000L
      ; volume = Some 42L
      }
  ; File_header
      { start = ts_event
      ; stop = ts_recv
      ; interval = Some 60_000_000_000L
      ; levels = None
      ; contents = Candles
      ; absent =
          [ { absence = Part_of_span; symbol = "A" }; { absence = Whole_span; symbol = "BC" } ]
      ; dataset = "KRK.ARCHIVE"
      }
  ; File_end { messages = 12L }
  ]
;;

let print m =
  let buf = Iobuf.create ~len:4096 in
  S.write buf m;
  Iobuf.flip_lo buf;
  let length = Bytes.create 4 in
  Stdlib.Bytes.set_int32_le length 0 (Int32.of_int_exn (Iobuf.length buf));
  print_string (Bytes.to_string length);
  print_string (Iobuf.to_string buf)
;;

let () = List.iter messages ~f:print
