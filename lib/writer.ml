open Core
module S = Md_schema

exception Out_of_range of string * int [@@deriving sexp_of]

type t =
  { mutable buf : Bigstring.t
  ; mutable len : int
  ; mutable messages : int
  ; mutable entries : int (* of the book being written *)
  ; mutable count_pos : int (* where its count goes; -1 when none is open *)
  ; mutable frame_pos : int
  }

let create ?(capacity = 1 lsl 16) () =
  { buf = Bigstring.create (Int.max capacity 256)
  ; len = 0
  ; messages = 0
  ; entries = 0
  ; count_pos = -1
  ; frame_pos = 0
  }
;;

let buffer t = t.buf
let length t = t.len
let messages t = t.messages

let truncate t ~length ~messages =
  if length < 0 || length > t.len || messages < 0 || messages > t.messages
  then invalid_argf "Writer.truncate: %d bytes, %d messages" length messages ();
  t.len <- length;
  t.messages <- messages;
  t.count_pos <- -1
;;

let reset t = truncate t ~length:0 ~messages:0
let no_id = -1
let no_count = -1
let no_px = Int.min_value

let grow t n =
  let buf = Bigstring.create (Int.max (t.len + n) (2 * Bigstring.length t.buf)) in
  Bigstring.blit ~src:t.buf ~src_pos:0 ~dst:buf ~dst_pos:0 ~len:t.len;
  t.buf <- buf
;;

let[@inline] reserve t n = if t.len + n > Bigstring.length t.buf then grow t n

(* The checked setters. The writer this replaces wrote the low 32 bits of a size that
   did not fit, so 100 ADA went out as 14.1. *)
let[@inline] check name v ~min ~max =
  if v < min || v > max then raise (Out_of_range (name, v))
;;

let[@inline] u16 buf ~pos name v =
  check name v ~min:0 ~max:0xFFFF;
  Bigstring.unsafe_set_uint16_le buf ~pos v
;;

let[@inline] u32 buf ~pos name v =
  check name v ~min:0 ~max:0xFFFF_FFFF;
  Bigstring.unsafe_set_uint32_le buf ~pos v
;;

(* The one field held to its bounds: a message more than 2.1 s late is still a message. *)
let[@inline] delta buf ~pos v =
  Bigstring.unsafe_set_int32_le buf ~pos (Int.clamp_exn v ~min:(-0x8000_0000) ~max:0x7FFF_FFFF)
;;

let[@inline] i8 buf ~pos name v =
  check name v ~min:(-127) ~max:127;
  Bigstring.unsafe_set_int8 buf ~pos v
;;

let[@inline] i64 buf ~pos v = Bigstring.unsafe_set_int64_le buf ~pos v
let[@inline] time buf ~pos ts = i64 buf ~pos (Time_ns.to_int_ns_since_epoch ts)

(* uint64's null is all ones, which is what -1 writes. *)
let[@inline] id buf ~pos name v =
  if v < no_id then raise (Out_of_range (name, v));
  i64 buf ~pos v
;;

(* A count whose null is all ones too. *)
let[@inline] count_opt buf ~pos name v =
  if v = no_count
  then Bigstring.unsafe_set_uint32_le buf ~pos 0xFFFF_FFFF
  else u32 buf ~pos name v
;;

let[@inline] px_opt buf ~pos v =
  if v = no_px
  then Bigstring.unsafe_set_int64_t_le buf ~pos Int64.min_value
  else i64 buf ~pos v
;;

let[@inline] side_byte side = Char.to_int (S.Side.to_char side)
let frame_length = 4
let header_length = 8

(* The length and SBE header of a message of [size] bytes; returns where its block
   starts. *)
let[@inline] start t ~size ~block_length ~template_id =
  reserve t (frame_length + size);
  let pos = t.len in
  Bigstring.unsafe_set_uint32_le t.buf ~pos size;
  Bigstring.unsafe_set_uint16_le t.buf ~pos:(pos + 4) block_length;
  Bigstring.unsafe_set_uint16_le t.buf ~pos:(pos + 6) template_id;
  Bigstring.unsafe_set_uint16_le t.buf ~pos:(pos + 8) S.schema_id;
  Bigstring.unsafe_set_uint16_le t.buf ~pos:(pos + 10) S.schema_version;
  pos + frame_length + header_length
;;

let[@inline] commit t ~size =
  t.len <- t.len + frame_length + size;
  t.messages <- t.messages + 1
;;

let instrument t ~ts_event ~valid_from ~valid_to ~publisher_id ~instrument_id ~raw_symbol =
  let block_length = S.Instrument.block_length in
  let n = String.length raw_symbol in
  let size = header_length + block_length + 2 + n in
  let p = start t ~size ~block_length ~template_id:S.Instrument.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) valid_from;
  px_opt
    buf
    ~pos:(p + 16)
    (Option.value_map valid_to ~default:no_px ~f:Time_ns.to_int_ns_since_epoch);
  u32 buf ~pos:(p + 24) "instrument_id" instrument_id;
  u16 buf ~pos:(p + 28) "publisher_id" publisher_id;
  u16 buf ~pos:(p + 30) "raw_symbol length" n;
  Bigstring.From_string.blit ~src:raw_symbol ~src_pos:0 ~dst:buf ~dst_pos:(p + 32) ~len:n;
  commit t ~size
;;

let trade
      t
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ~ts_in_delta
      ~px
      ~px_exponent
      ~qty
      ~qty_exponent
      ~sequence
      ~side
  =
  let block_length = S.Trade.block_length in
  let size = header_length + block_length in
  let p = start t ~size ~block_length ~template_id:S.Trade.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) ts_recv;
  i64 buf ~pos:(p + 16) px;
  i64 buf ~pos:(p + 24) qty;
  id buf ~pos:(p + 32) "sequence" sequence;
  delta buf ~pos:(p + 40) ts_in_delta;
  u32 buf ~pos:(p + 44) "instrument_id" instrument_id;
  u16 buf ~pos:(p + 48) "publisher_id" publisher_id;
  i8 buf ~pos:(p + 50) "px_exponent" px_exponent;
  i8 buf ~pos:(p + 51) "qty_exponent" qty_exponent;
  Bigstring.unsafe_set_uint8 buf ~pos:(p + 52) (side_byte side);
  commit t ~size
;;

let quote
      t
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ~ts_in_delta
      ~px_exponent
      ~qty_exponent
      ~bid_px
      ~bid_qty
      ~ask_px
      ~ask_qty
      ~bid_count
      ~ask_count
      ~update_id
  =
  let block_length = S.Quote.block_length in
  let size = header_length + block_length in
  let p = start t ~size ~block_length ~template_id:S.Quote.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) ts_recv;
  px_opt buf ~pos:(p + 16) bid_px;
  i64 buf ~pos:(p + 24) bid_qty;
  px_opt buf ~pos:(p + 32) ask_px;
  i64 buf ~pos:(p + 40) ask_qty;
  id buf ~pos:(p + 48) "update_id" update_id;
  count_opt buf ~pos:(p + 56) "bid_count" bid_count;
  count_opt buf ~pos:(p + 60) "ask_count" ask_count;
  delta buf ~pos:(p + 64) ts_in_delta;
  u32 buf ~pos:(p + 68) "instrument_id" instrument_id;
  u16 buf ~pos:(p + 72) "publisher_id" publisher_id;
  i8 buf ~pos:(p + 74) "px_exponent" px_exponent;
  i8 buf ~pos:(p + 75) "qty_exponent" qty_exponent;
  commit t ~size
;;

let[@inline] u8 buf ~pos v = Bigstring.unsafe_set_uint8 buf ~pos v

let option_trade
      t
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ~ts_in_delta
      ~px
      ~px_exponent
      ~qty
      ~qty_exponent
      ~sequence
      ~mark_px
      ~mark_exponent
      ~index_px
      ~index_exponent
      ~iv
      ~iv_exponent
      ~side
      ~flags
  =
  let block_length = S.Option_trade.block_length in
  let size = header_length + block_length in
  let p = start t ~size ~block_length ~template_id:S.Option_trade.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) ts_recv;
  i64 buf ~pos:(p + 16) px;
  i64 buf ~pos:(p + 24) qty;
  id buf ~pos:(p + 32) "sequence" sequence;
  px_opt buf ~pos:(p + 40) mark_px;
  px_opt buf ~pos:(p + 48) index_px;
  delta buf ~pos:(p + 56) ts_in_delta;
  u32 buf ~pos:(p + 60) "instrument_id" instrument_id;
  count_opt buf ~pos:(p + 64) "iv" iv;
  u16 buf ~pos:(p + 68) "publisher_id" publisher_id;
  i8 buf ~pos:(p + 70) "px_exponent" px_exponent;
  i8 buf ~pos:(p + 71) "qty_exponent" qty_exponent;
  i8 buf ~pos:(p + 72) "mark_exponent" mark_exponent;
  i8 buf ~pos:(p + 73) "index_exponent" index_exponent;
  i8 buf ~pos:(p + 74) "iv_exponent" iv_exponent;
  u8 buf ~pos:(p + 75) (side_byte side);
  u8 buf ~pos:(p + 76) (S.Trade_flags.to_int flags);
  commit t ~size
;;

let option_ticker
      t
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ~ts_in_delta
      ~mark_px
      ~mark_exponent
      ~forward_px
      ~forward_exponent
      ~index_px
      ~index_exponent
      ~open_interest
      ~qty_exponent
      ~delta:delta_
      ~gamma
      ~vega
      ~theta
      ~rho
      ~greeks_exponent
      ~mark_iv
      ~bid_iv
      ~ask_iv
      ~iv_exponent
      ~bid_px
      ~ask_px
      ~volume
  =
  let block_length = S.Option_ticker.block_length in
  let size = header_length + block_length in
  let p = start t ~size ~block_length ~template_id:S.Option_ticker.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) ts_recv;
  px_opt buf ~pos:(p + 16) mark_px;
  px_opt buf ~pos:(p + 24) forward_px;
  px_opt buf ~pos:(p + 32) index_px;
  px_opt buf ~pos:(p + 40) open_interest;
  px_opt buf ~pos:(p + 48) delta_;
  px_opt buf ~pos:(p + 56) gamma;
  px_opt buf ~pos:(p + 64) vega;
  px_opt buf ~pos:(p + 72) theta;
  px_opt buf ~pos:(p + 80) rho;
  delta buf ~pos:(p + 88) ts_in_delta;
  u32 buf ~pos:(p + 92) "instrument_id" instrument_id;
  count_opt buf ~pos:(p + 96) "mark_iv" mark_iv;
  count_opt buf ~pos:(p + 100) "bid_iv" bid_iv;
  count_opt buf ~pos:(p + 104) "ask_iv" ask_iv;
  u16 buf ~pos:(p + 108) "publisher_id" publisher_id;
  i8 buf ~pos:(p + 110) "mark_exponent" mark_exponent;
  i8 buf ~pos:(p + 111) "forward_exponent" forward_exponent;
  i8 buf ~pos:(p + 112) "index_exponent" index_exponent;
  i8 buf ~pos:(p + 113) "qty_exponent" qty_exponent;
  i8 buf ~pos:(p + 114) "greeks_exponent" greeks_exponent;
  i8 buf ~pos:(p + 115) "iv_exponent" iv_exponent;
  px_opt buf ~pos:(p + 116) bid_px;
  px_opt buf ~pos:(p + 124) ask_px;
  px_opt buf ~pos:(p + 132) volume;
  commit t ~size
;;

let time_opt = Option.value_map ~default:no_px ~f:Time_ns.to_int_ns_since_epoch

let statistic
      t
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ?ts_ref
      ?(ts_in_delta = 0)
      ?(interval = no_count)
      ~stat_type
      ~measure
      ~value
      ~exponent
      ()
  =
  let block_length = S.Statistic.block_length in
  let size = header_length + block_length in
  let p = start t ~size ~block_length ~template_id:S.Statistic.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) ts_recv;
  px_opt buf ~pos:(p + 16) (time_opt ts_ref);
  i64 buf ~pos:(p + 24) value;
  delta buf ~pos:(p + 32) ts_in_delta;
  u32 buf ~pos:(p + 36) "instrument_id" instrument_id;
  u16 buf ~pos:(p + 40) "publisher_id" publisher_id;
  u16 buf ~pos:(p + 42) "stat_type" (S.Stat_type.to_int stat_type);
  i8 buf ~pos:(p + 44) "exponent" exponent;
  Bigstring.unsafe_set_uint8 buf ~pos:(p + 45) (S.Measure.to_int measure);
  count_opt buf ~pos:(p + 46) "interval" interval;
  commit t ~size
;;

let book_lost t ~publisher_id ~instrument_id ~ts_event ~session_id ~loss =
  let block_length = S.Book_lost.block_length in
  let size = header_length + block_length in
  let p = start t ~size ~block_length ~template_id:S.Book_lost.template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  Bigstring.unsafe_set_int64_t_le buf ~pos:(p + 8) session_id;
  count_opt
    buf
    ~pos:(p + 16)
    "instrument_id"
    (Option.value instrument_id ~default:no_count);
  u16 buf ~pos:(p + 20) "publisher_id" publisher_id;
  Bigstring.unsafe_set_uint8 buf ~pos:(p + 22) (S.Loss.to_int loss);
  commit t ~size
;;

(* A book and an order book have the same block; only their groups differ. *)
let () =
  assert (
    S.Book.block_length = S.Order_book.block_length
    && S.Book.block_length = 59
    && S.Book.Levels.block_length = 17
    && S.Order_book.Orders.block_length = 34)
;;

let level_length = S.Book.Levels.block_length
let order_length = S.Order_book.Orders.block_length
let group_header_length = 4

(* A count of 65535 is the null of its type. *)
let max_entries = 0xFFFE

(* An enum's null on a uint8 is 255. *)
let absent = 0xFF

let start_group
      t
      ~template_id
      ~entry_length
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ~ts_in_delta
      ~px_exponent
      ~qty_exponent
      ~first_update_id
      ~last_update_id
      ~snapshot
  =
  if t.count_pos >= 0 then invalid_arg "Writer: a book is open";
  let block_length = S.Book.block_length in
  let fixed = header_length + block_length + group_header_length in
  let p = start t ~size:fixed ~block_length ~template_id in
  let buf = t.buf in
  time buf ~pos:p ts_event;
  time buf ~pos:(p + 8) ts_recv;
  Bigstring.unsafe_set_int64_le buf ~pos:(p + 16) 0;
  id buf ~pos:(p + 24) "first_update_id" first_update_id;
  id buf ~pos:(p + 32) "last_update_id" last_update_id;
  delta buf ~pos:(p + 40) ts_in_delta;
  u32 buf ~pos:(p + 44) "instrument_id" instrument_id;
  Bigstring.unsafe_set_uint32_le buf ~pos:(p + 48) 0xFFFF_FFFF;
  u16 buf ~pos:(p + 52) "publisher_id" publisher_id;
  i8 buf ~pos:(p + 54) "px_exponent" px_exponent;
  i8 buf ~pos:(p + 55) "qty_exponent" qty_exponent;
  Bigstring.unsafe_set_uint8 buf ~pos:(p + 56) absent;
  Bigstring.unsafe_set_uint8 buf ~pos:(p + 57) absent;
  Bigstring.unsafe_set_uint8 buf ~pos:(p + 58) (Bool.to_int snapshot);
  Bigstring.unsafe_set_uint16_le buf ~pos:(p + 59) entry_length;
  t.frame_pos <- t.len;
  t.count_pos <- p + 61;
  t.entries <- 0;
  t.len <- t.len + frame_length + fixed
;;

let book_start = start_group ~template_id:S.Book.template_id ~entry_length:level_length

let order_book_start =
  start_group ~template_id:S.Order_book.template_id ~entry_length:order_length
;;

(* Where the next entry of [length] bytes goes. *)
let[@inline] entry t ~length =
  if t.count_pos < 0 then invalid_arg "Writer: no book is open";
  reserve t length;
  let pos = t.len in
  t.entries <- t.entries + 1;
  t.len <- pos + length;
  pos
;;

let level t ~px ~qty ~side =
  let pos = entry t ~length:level_length in
  let buf = t.buf in
  i64 buf ~pos px;
  i64 buf ~pos:(pos + 8) qty;
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 16) (side_byte side)
;;

let order t ~order_id ~ts_order ~px ~qty ~side ~action =
  let pos = entry t ~length:order_length in
  let buf = t.buf in
  Bigstring.unsafe_set_int64_t_le buf ~pos order_id;
  time buf ~pos:(pos + 8) ts_order;
  i64 buf ~pos:(pos + 16) px;
  i64 buf ~pos:(pos + 24) qty;
  Bigstring.unsafe_set_uint8 buf ~pos:(pos + 32) (side_byte side);
  Bigstring.unsafe_set_uint8
    buf
    ~pos:(pos + 33)
    (Char.to_int (S.Order_action.to_char action))
;;

let book_end t =
  if t.count_pos < 0 then invalid_arg "Writer.book_end: no book is open";
  check "entries" t.entries ~min:0 ~max:max_entries;
  Bigstring.unsafe_set_uint16_le t.buf ~pos:t.count_pos t.entries;
  Bigstring.unsafe_set_uint32_le t.buf ~pos:t.frame_pos (t.len - t.frame_pos - frame_length);
  t.count_pos <- -1;
  t.messages <- t.messages + 1
;;

(* [f] with the position of each message from [from] to [upto], its length first. *)
let rec iter_frames t ~from ~upto ~f =
  if from < upto
  then (
    let size =
      if from + frame_length > upto
      then -1
      else Bigstring.unsafe_get_uint32_le t.buf ~pos:from
    in
    let next = from + frame_length + size in
    if size < header_length || next > upto
    then invalid_argf "Writer: no message at byte %d" from ();
    f from;
    iter_frames t ~from:next ~upto ~f)
;;

let is_book template_id =
  template_id = S.Book.template_id || template_id = S.Order_book.template_id
;;

let set_id buf ~pos = function
  | None -> ()
  | Some id -> Bigstring.unsafe_set_int64_t_le buf ~pos id
;;

let code to_int = function
  | None -> absent
  | Some v -> to_int v
;;

let stamp_frame buf (p : Provenance.t) frame =
  if is_book (Bigstring.unsafe_get_uint16_le buf ~pos:(frame + 6))
  then (
    let b = frame + frame_length + header_length in
    Bigstring.unsafe_set_int64_t_le buf ~pos:(b + 16) p.session_id;
    set_id buf ~pos:(b + 24) p.first_update_id;
    set_id buf ~pos:(b + 32) p.last_update_id;
    count_opt buf ~pos:(b + 48) "coverage" (Option.value p.coverage ~default:no_count);
    Bigstring.unsafe_set_uint8 buf ~pos:(b + 56) (code S.Origin.to_int p.origin);
    Bigstring.unsafe_set_uint8 buf ~pos:(b + 57) (code S.Rule.to_int p.rule);
    let written = S.Book_flags.of_int (Bigstring.unsafe_get_uint8 buf ~pos:(b + 58)) in
    Bigstring.unsafe_set_uint8
      buf
      ~pos:(b + 58)
      (S.Book_flags.to_int
         { written with
           snapshot = written.snapshot || p.snapshot
         ; includes_rpi = p.includes_rpi
         ; capped = p.capped
         }))
;;

let stamp t ~from provenance =
  iter_frames t ~from ~upto:t.len ~f:(stamp_frame t.buf provenance)
;;

let reserve_raw t n =
  if n < 0 then invalid_argf "Writer.reserve_raw: %d bytes" n ();
  reserve t n;
  t.buf, t.len
;;

let commit_raw t ~bytes =
  let upto = t.len + bytes in
  if bytes < 0 || upto > Bigstring.length t.buf
  then invalid_argf "Writer.commit_raw: %d bytes" bytes ();
  let messages = ref 0 in
  iter_frames t ~from:t.len ~upto ~f:(fun _ -> incr messages);
  t.len <- upto;
  t.messages <- t.messages + !messages
;;

let collect write =
  let t = create ~capacity:0 () in
  write t;
  let out = Queue.create () in
  let add = function
    | Reader.Message m -> Queue.enqueue out m
    | Skipped { template_id } -> failwithf "Writer: template %d" template_id ()
  in
  Or_error.ok_exn (Reader.iter (Iobuf.of_bigstring t.buf ~len:t.len) ~f:add);
  Queue.to_list out
;;
