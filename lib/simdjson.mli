(*---------------------------------------------------------------------------
   Copyright (c) 2026 The ocaml-simdjson programmers. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*)

(** simdjson's On-Demand API: read a few members of a JSON document and skip
    the rest.

    simdjson first indexes the document's structure with SIMD instructions,
    then reads values only where asked, stepping over everything else
    through that index. For a message of which only a handful of fields
    matter -- which stream it belongs to, when it was sent -- this is
    several times cheaper than parsing it whole.

    {1 Slots}

    On-Demand values are cursors into a single forward pass over the
    document, not independent values. So they are not handed to OCaml:
    they live in a table of {e slots} inside the parser, and calls name them
    by index, the way code names registers. Every call but {!string} is
    then free of allocation.

    {[
      let t = Simdjson.create () in
      if iterate t {|{"arg":{"channel":"trades"},"data":[]}|}
         && root_object t ~dst:0
         && find_field t 0 "arg" ~dst:1
         && get_object t 1 ~dst:2
         && find_field t 2 "channel" ~dst:3
      then string t 3 (* Some "trades" *)
    ]}

    The pass only moves forward. A cursor is good until the pass has moved
    beyond it: reading a member of an object, then going back to an earlier
    member of its parent, is not supported. {!find_field} looks for a member
    anywhere in its object, wrapping round once, so members can be looked up
    in any order within one object.

    {1 Failure}

    A slot filled for an earlier document, or holding another kind of cursor
    than the call needs, is refused: the call returns [false] (or its
    documented "none" value) instead of reaching into simdjson.

    Malformed JSON, and misuse simdjson itself detects, {e poison} the
    document: {!ok} turns false and every later call on it fails. A value of
    another type than asked for ({!string} on a number, say) and an absent
    member are not errors: the document stays usable. Whatever reads a
    document this way should treat a poisoned one by falling back to a
    full parse. *)

type t

(** An index into the parser's slot table, from [0] to [slots - 1]. *)
type slot = int

(** [create ~slots ()] is a parser with [slots] slots (default 16). A parser
    reads one document at a time and must not be shared between threads. *)
val create : ?slots:int -> unit -> t

(** Start reading [s], abandoning any previous document and every slot
    filled from it. [s] is copied, so it may be freed or changed
    afterwards. [false] if [s] is not even the start of a JSON document. *)
val iterate : t -> string -> bool

(** [false] once the current document has been poisoned. *)
val ok : t -> bool

(** Whether the whole document has been read, and nothing but whitespace
    follows it. Meaningful once the root has been walked to its end, which
    finding its last member or iterating it through does. *)
val at_end : t -> bool

(** {1 Structure} *)

(** The document's root as an object (or array) cursor into [dst]. *)
val root_object : t -> dst:slot -> bool

val root_array : t -> dst:slot -> bool

(** The member [key] of the object in [obj], into [dst] as a value. [false]
    if it is absent, which is not an error. Keys are compared unescaped. *)
val find_field : t -> slot -> string -> dst:slot -> bool

(** The value in [v] as an object (or array) cursor into [dst]. A value of
    another type poisons the document: check {!kind} first where the type
    is not certain. *)
val get_object : t -> slot -> dst:slot -> bool

val get_array : t -> slot -> dst:slot -> bool

(** Iterate the array in [arr]: {!array_start} puts an iterator in [it],
    and each {!array_next} puts the next element into [dst], returning
    [false] at the end (or on error: see {!ok}). *)
val array_start : t -> slot -> it:slot -> bool

val array_next : t -> it:slot -> dst:slot -> bool

(** Iterate the object in [obj] the same way; {!key_is} tells which member
    each value was read from. *)
val object_start : t -> slot -> it:slot -> bool

val object_next : t -> it:slot -> dst:slot -> bool

(** Whether the value in [v] was read by {!object_next} from the member
    [key]. Keys are compared unescaped. *)
val key_is : t -> slot -> string -> bool

(** {1 Scalars} *)

module Kind : sig
  type t =
    | Array
    | Object
    | Number
    | String
    | Bool
    | Null
    | Invalid (** the slot is unusable, or the document is poisoned *)
end

val kind : t -> slot -> Kind.t

(** A string value, unescaped. [None] for any other type. The only call
    that allocates. *)
val string : t -> slot -> string option

(** A string made only of decimal digits -- the form venues send
    timestamps and identifiers in -- read as an integer. [min_int] for
    anything else: a sign, a point, too many digits, not a string. *)
val int_of_digits : t -> slot -> int

(** A JSON integer that fits an OCaml [int]; [min_int] otherwise. *)
val int : t -> slot -> int

(** A JSON number as a float; [nan] if the value is not a number. *)
val float : t -> slot -> float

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
