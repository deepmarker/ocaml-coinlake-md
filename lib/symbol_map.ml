open Core
module Instrument = Md_schema.Instrument

type t =
  { map : Instrument.t list Int.Table.t (* latest first *)
  ; mutable announcements : int
  }

let create () = { map = Int.Table.create (); announcements = 0 }
let length t = Hashtbl.length t.map
let announcements t = t.announcements

(* A uint16 and a uint32. *)
let key ~publisher_id ~instrument_id = (publisher_id lsl 32) lor instrument_id

(* An interval is told by its start: one announced again, or now with an end, replaces
   the one it repeats. *)
let add t (i : Instrument.t) =
  t.announcements <- t.announcements + 1;
  let others =
    List.filter ~f:(fun (j : Instrument.t) -> Int64.(j.valid_from <> i.valid_from))
  in
  let latest_first (a : Instrument.t) (b : Instrument.t) =
    Int64.compare b.valid_from a.valid_from
  in
  Hashtbl.update
    t.map
    (key ~publisher_id:i.publisher_id ~instrument_id:i.instrument_id)
    ~f:(fun known ->
      List.sort (i :: others (Option.value known ~default:[])) ~compare:latest_first)
;;

let covers ts (i : Instrument.t) =
  Int64.(i.valid_from <= ts) && Option.for_all i.valid_to ~f:(fun stop -> Int64.(ts < stop))
;;

let find t ~publisher_id ~instrument_id ~ts =
  let ts = Int64.of_int (Time_ns.to_int_ns_since_epoch ts) in
  Hashtbl.find t.map (key ~publisher_id ~instrument_id)
  |> Option.bind ~f:(List.find ~f:(covers ts))
  |> Option.map ~f:(fun (i : Instrument.t) -> i.raw_symbol)
;;

let to_alist t =
  Hashtbl.to_alist t.map
  |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
  |> List.map ~f:(fun (k, is) -> (k lsr 32, k land 0xFFFF_FFFF), List.rev is)
;;
