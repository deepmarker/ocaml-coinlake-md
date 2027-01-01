open Core

(** Messages of {!Md_schema} written straight into bytes, for a producer on a hot path:
    no record, no list per book. The tests check the bytes against the generated codec.

    Each message is preceded by its length (uint32, little-endian, the length itself not
    counted), as DBN's records begin with theirs: SBE alone gives no way past a message
    whose template the reader does not know, and one Aeron message holds several.

    A field too narrow for its value raises {!Out_of_range}: nothing is ever cut to
    fit. A message that raised half way is undone with {!truncate}. *)

exception Out_of_range of string * int

type t

val create : ?capacity:int -> unit -> t
val buffer : t -> Bigstring.t
val length : t -> int
val messages : t -> int
val reset : t -> unit
val truncate : t -> length:int -> messages:int -> unit

(** What stands for "absent" in the arguments below. Ids and counts are non-negative. *)
val no_id : int

val no_count : int

val no_px : int

val instrument
  :  t
  -> ts_event:Time_ns.t
  -> valid_from:Time_ns.t
  -> valid_to:Time_ns.t option
  -> publisher_id:int
  -> instrument_id:int
  -> raw_symbol:string
  -> unit

val trade
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ts_in_delta:int
  -> px:int
  -> px_exponent:int
  -> qty:int
  -> qty_exponent:int
  -> sequence:int
  -> side:Md_schema.Side.t
  -> unit

(** A trade with the option's market at its time. [mark_px] and [index_px] can be
    {!no_px}, and [iv] {!no_count}. *)
val option_trade
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ts_in_delta:int
  -> px:int
  -> px_exponent:int
  -> qty:int
  -> qty_exponent:int
  -> sequence:int
  -> mark_px:int
  -> mark_exponent:int
  -> index_px:int
  -> index_exponent:int
  -> iv:int
  -> iv_exponent:int
  -> side:Md_schema.Side.t
  -> flags:Md_schema.Trade_flags.t
  -> unit

(** The prices, the open interest and the greeks can be {!no_px}, the volatilities
    {!no_count}. *)
val option_ticker
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ts_in_delta:int
  -> mark_px:int
  -> mark_exponent:int
  -> forward_px:int
  -> forward_exponent:int
  -> index_px:int
  -> index_exponent:int
  -> open_interest:int
  -> qty_exponent:int
  -> delta:int
  -> gamma:int
  -> vega:int
  -> theta:int
  -> rho:int
  -> greeks_exponent:int
  -> mark_iv:int
  -> bid_iv:int
  -> ask_iv:int
  -> iv_exponent:int
  -> bid_px:int
  -> ask_px:int
  -> volume:int
  -> unit

val quote
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ts_in_delta:int
  -> px_exponent:int
  -> qty_exponent:int
  -> bid_px:int
  -> bid_qty:int
  -> ask_px:int
  -> ask_qty:int
  -> bid_count:int
  -> ask_count:int
  -> update_id:int
  -> unit

(** One statistic: [value] x 10^[exponent], a price (or a rate) or a quantity. *)
val statistic
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ?ts_ref:Time_ns.t
  -> ?ts_in_delta:int
  -> ?interval:int
  -> stat_type:Md_schema.Stat_type.t
  -> measure:Md_schema.Measure.t
  -> value:int
  -> exponent:int
  -> unit
  -> unit

(** {1 Books}

    [book_start], a {!level} per level, then {!book_end}, which fills in the count and the
    length. The converter of a venue's message knows its levels, its times and maybe its
    ids; what the connection knows is put on afterwards, by {!stamp}. *)

val book_start
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ts_in_delta:int
  -> px_exponent:int
  -> qty_exponent:int
  -> first_update_id:int
  -> last_update_id:int
  -> snapshot:bool
  -> unit

val level : t -> px:int -> qty:int -> side:Md_schema.Side.t -> unit
val book_end : t -> unit

(** The same for single orders: [order_book_start], an {!order} per order, {!book_end}. *)
val order_book_start
  :  t
  -> publisher_id:int
  -> instrument_id:int
  -> ts_event:Time_ns.t
  -> ts_recv:Time_ns.t
  -> ts_in_delta:int
  -> px_exponent:int
  -> qty_exponent:int
  -> first_update_id:int
  -> last_update_id:int
  -> snapshot:bool
  -> unit

val order
  :  t
  -> order_id:int64
  -> ts_order:Time_ns.t
  -> px:int
  -> qty:int
  -> side:Md_schema.Side.t
  -> action:Md_schema.Order_action.t
  -> unit

(** Write the provenance of every book from byte [from] on. An update id [provenance]
    does not give is left as the book was written. *)
val stamp : t -> from:int -> Provenance.t -> unit

(** Books that cannot be trusted any more: one instrument's, or all the publisher's. *)
val book_lost
  :  t
  -> publisher_id:int
  -> instrument_id:int option
  -> ts_event:Time_ns.t
  -> session_id:int64
  -> loss:Md_schema.Loss.t
  -> unit

(** {1 Messages written by something else}

    A C reader makes them from a venue's frame straight into this buffer.
    [reserve_raw] makes room and says where they go; [commit_raw] accounts for the bytes
    written there, a whole number of messages with their lengths. *)

val reserve_raw : t -> int -> Bigstring.t * int
val commit_raw : t -> bytes:int -> unit

(** What a converter writes, read back by the generated codec: for tests. *)
val collect : (t -> unit) -> Md_schema.t list
