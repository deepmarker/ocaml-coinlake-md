open Core

(** Decimals as the integers the messages carry. Raise when one does not fit. *)

(** A price is written in units of 1e-9 whatever the instrument. *)
let price_scale = 9

let price_exponent = -price_scale
let of_float x ~scale = Float.iround_nearest_exn (x *. (10. ** Float.of_int scale))

let of_bigdecimal x ~scale =
  Bigdecimal.(scale_by x ~power_of_ten:scale |> round |> to_int_exn)
;;

let size_of_bigdecimal x ~scale = of_bigdecimal (Bigdecimal.abs x) ~scale

(** [ts_recv] less the time the venue sent the message at, in nanoseconds. *)
let ts_in_delta ~sent ~ts_recv = Time_ns.Span.to_int_ns (Time_ns.diff ts_recv sent)

(** Decimals a statistic keeps: a price's, unless its size leaves no room for them, which
    an open interest in units of a cheap coin can do. *)
let statistic_scale value =
  let fits = Bigdecimal.(abs value < of_int (Int.max_value / 1_000_000_000)) in
  if fits then price_scale else 0
;;

(** One statistic that is a price, or a rate or ratio, at a price's precision. *)
let price_statistic
      w
      ~publisher_id
      ~instrument_id
      ~ts_event
      ~ts_recv
      ?ts_ref
      stat_type
      value
  =
  let scale = statistic_scale value in
  Writer.statistic
    w
    ~publisher_id
    ~instrument_id
    ~ts_event
    ~ts_recv
    ?ts_ref
    ~stat_type
    ~measure:Price
    ~value:(of_bigdecimal value ~scale)
    ~exponent:(-scale)
    ()
;;
