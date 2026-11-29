(*---------------------------------------------------------------------------
   Copyright (c) 2026 The ocaml-simdjson programmers. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*)

type t
type slot = int

external create_ : int -> t = "sj_od_create"

let create ?(slots = 16) () = create_ slots

(* Booleans cross as untagged ints: [bool] cannot be [@untagged]. *)
external iterate_ : t -> string -> (int[@untagged]) = "sj_od_iterate_byte" "sj_od_iterate"
[@@noalloc]

external ok_ : t -> (int[@untagged]) = "sj_od_ok_byte" "sj_od_ok" [@@noalloc]
external at_end_ : t -> (int[@untagged]) = "sj_od_at_end_byte" "sj_od_at_end" [@@noalloc]

external root_object_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_root_object_byte" "sj_od_root_object"
[@@noalloc]

external root_array_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_root_array_byte" "sj_od_root_array"
[@@noalloc]

external find_field_
  :  t
  -> (int[@untagged])
  -> string
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_find_field_byte" "sj_od_find_field"
[@@noalloc]

external get_object_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_get_object_byte" "sj_od_get_object"
[@@noalloc]

external get_array_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_get_array_byte" "sj_od_get_array"
[@@noalloc]

external array_start_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_array_start_byte" "sj_od_array_start"
[@@noalloc]

external array_next_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_array_next_byte" "sj_od_array_next"
[@@noalloc]

external object_start_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_object_start_byte" "sj_od_object_start"
[@@noalloc]

external object_next_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_object_next_byte" "sj_od_object_next"
[@@noalloc]

external key_is_
  :  t
  -> (int[@untagged])
  -> string
  -> (int[@untagged])
  = "sj_od_key_is_byte" "sj_od_key_is"
[@@noalloc]

external kind_
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_kind_byte" "sj_od_kind"
[@@noalloc]

external string : t -> slot -> string option = "sj_od_string"

external int_of_digits
  :  t
  -> (int[@untagged])
  -> (int[@untagged])
  = "sj_od_int_of_digits_byte" "sj_od_int_of_digits"
[@@noalloc]

external int : t -> (int[@untagged]) -> (int[@untagged]) = "sj_od_int_byte" "sj_od_int"
[@@noalloc]

external float
  :  t
  -> (int[@untagged])
  -> (float[@unboxed])
  = "sj_od_float_byte" "sj_od_float"
[@@noalloc]

let iterate t s = iterate_ t s <> 0
let ok t = ok_ t <> 0
let at_end t = at_end_ t <> 0
let root_object t ~dst = root_object_ t dst <> 0
let root_array t ~dst = root_array_ t dst <> 0
let find_field t obj key ~dst = find_field_ t obj key dst <> 0
let get_object t v ~dst = get_object_ t v dst <> 0
let get_array t v ~dst = get_array_ t v dst <> 0
let array_start t arr ~it = array_start_ t arr it <> 0
let array_next t ~it ~dst = array_next_ t it dst <> 0
let object_start t obj ~it = object_start_ t obj it <> 0
let object_next t ~it ~dst = object_next_ t it dst <> 0
let key_is t v key = key_is_ t v key <> 0

module Kind = struct
  type t =
    | Array
    | Object
    | Number
    | String
    | Bool
    | Null
    | Invalid
end

let kind t v : Kind.t =
  match kind_ t v with
  | 0 -> Array
  | 1 -> Object
  | 2 -> Number
  | 3 -> String
  | 4 -> Bool
  | 5 -> Null
  | _ -> Invalid
;;

(*---------------------------------------------------------------------------
   Copyright (c) 2026 The ocaml-simdjson programmers

   Permission to use, copy, modify, and/or distribute this software for any
   purpose with or without fee is hereby granted, provided that the above
   copyright notice and this permission notice appear in all copies.

   THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
   WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
   MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
   ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
   WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
   ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
   OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
  ---------------------------------------------------------------------------*)
