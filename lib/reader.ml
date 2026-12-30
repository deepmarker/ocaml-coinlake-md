open Core

type event =
  | Message of Md_schema.t
  | Skipped of { template_id : int }

let one msg : event Or_error.t =
  match Md_schema.read_dispatch msg with
  | Message m -> Ok (Message m)
  | Unknown_template h -> Ok (Skipped { template_id = h.template_id })
  | Foreign_schema h ->
    Or_error.errorf "message of schema %d, not %d" h.schema_id Md_schema.schema_id
  | exception Sbe.Runtime.Decode_error e -> Or_error.error_string e
;;

let next buf =
  let have = Iobuf.length buf in
  if have < 4
  then Or_error.errorf "%d byte(s) where a length should be" have
  else (
    let n = Iobuf.Consume.uint32_le buf in
    if n > Iobuf.length buf
    then Or_error.errorf "a message of %d bytes, %d left" n (Iobuf.length buf)
    else (
      let msg = Iobuf.sub_shared buf ~len:n in
      Iobuf.advance buf n;
      one msg))
;;

let rec iter buf ~f =
  if Iobuf.is_empty buf
  then Ok ()
  else (
    match next buf with
    | Error _ as e -> e
    | Ok event ->
      f event;
      iter buf ~f)
;;
