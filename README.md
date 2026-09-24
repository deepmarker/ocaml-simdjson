# ocaml-simdjson

OCaml bindings to the On-Demand API of [simdjson]: read a few members of a
JSON document and skip the rest.

simdjson first indexes a document's structure with SIMD instructions, then
reads values only where asked, stepping over everything else through that
index. When only a handful of fields matter — which stream a market-data
message belongs to, when it was sent — this is several times cheaper than
parsing the whole message. On captured OKX feed messages, reading the stream
and the earliest timestamp this way costs about half of what a full parse
with yyjson does.

## Slots

On-Demand values are cursors into one forward pass over the document, not
independent values, so they are not handed to OCaml. They live in a table of
*slots* inside the parser, and calls name them by index, the way code names
registers. Every call is then a direct, allocation-free C call on integers;
only reading a string out allocates, and only that string.

```ocaml
let channel t frame =
  let open Simdjson in
  if iterate t frame
     && root_object t ~dst:0
     && find_field t 0 "arg" ~dst:1
     && get_object t 1 ~dst:2
     && find_field t 2 "channel" ~dst:3
  then string t 3
  else None

let () =
  let t = Simdjson.create () in
  channel t {|{"arg":{"channel":"trades","instId":"BTC-USDT"},"data":[]}|}
  |> Option.iter print_endline
```

The pass only moves forward: a cursor is good until the pass has moved
beyond it. `find_field` looks for a member anywhere in its object, so the
members of one object can be looked up in any order.

## Failure

- A slot filled from an earlier document, or holding another kind of cursor
  than a call needs, is refused rather than handed to simdjson.
- Malformed JSON *poisons* the document: `ok` turns false and every later call
  fails. An absent member, or a value of another type than asked for, does
  not.
- On-Demand does not look at what it has not reached, so a reader that must
  reject trailing content walks the root to its end and checks `at_end`.

Code reading documents this way should fall back to a full parse on a
poisoned one.

## Building

Requires simdjson ≥ 4 installed as a system library (`libsimdjson`), and a
C++17 compiler.

```sh
dune build @install @runtest
```

## License

ISC. See [LICENSE.md](LICENSE.md).

[simdjson]: https://github.com/simdjson/simdjson
