open Simdjson

let doc =
  {|{"arg":{"channel":"trades","instId":"BTC-USDT"},"data":[{"ts":"1700000000123","px":"1.5"},{"ts":"1700000000100","n":42,"f":2.5}],"esc":"a\"bé"}|}
;;

let parser () =
  let t = create () in
  Alcotest.(check bool) "iterate" true (iterate t doc);
  Alcotest.(check bool) "root" true (root_object t ~dst:0);
  t
;;

let str = Alcotest.(option string)

let members () =
  let t = parser () in
  Alcotest.(check bool) "arg" true (find_field t 0 "arg" ~dst:1);
  Alcotest.(check bool) "arg obj" true (get_object t 1 ~dst:2);
  (* Out of document order within one object: find_field wraps. *)
  Alcotest.(check bool) "instId" true (find_field t 2 "instId" ~dst:3);
  Alcotest.(check str) "instId value" (Some "BTC-USDT") (string t 3);
  Alcotest.(check bool) "channel" true (find_field t 2 "channel" ~dst:3);
  Alcotest.(check str) "channel value" (Some "trades") (string t 3);
  Alcotest.(check bool) "absent" false (find_field t 2 "nope" ~dst:3);
  Alcotest.(check bool) "absent is not an error" true (ok t)
;;

let arrays () =
  let t = parser () in
  assert (find_field t 0 "data" ~dst:1);
  Alcotest.(check bool) "kind" true (kind t 1 = Kind.Array);
  assert (get_array t 1 ~dst:2);
  assert (array_start t 2 ~it:3);
  let tss = ref [] in
  while array_next t ~it:3 ~dst:4 do
    assert (get_object t 4 ~dst:5);
    if find_field t 5 "ts" ~dst:6 then tss := int_of_digits t 6 :: !tss
  done;
  Alcotest.(check (list int)) "ts" [ 1700000000100; 1700000000123 ] !tss;
  Alcotest.(check bool) "ok" true (ok t)
;;

let objects () =
  let t = parser () in
  assert (object_start t 0 ~it:1);
  let keys = ref [] in
  while object_next t ~it:1 ~dst:2 do
    List.iter (fun k -> if key_is t 2 k then keys := k :: !keys) [ "arg"; "data"; "esc" ]
  done;
  Alcotest.(check (list string)) "keys" [ "esc"; "data"; "arg" ] !keys;
  Alcotest.(check bool) "at end" true (at_end t)
;;

let escapes () =
  let t = parser () in
  assert (find_field t 0 "esc" ~dst:1);
  Alcotest.(check str) "unescaped" (Some "a\"b\xc3\xa9") (string t 1)
;;

let scalars () =
  let t = create () in
  assert (
    iterate
      t
      {|{"i":42,"f":2.5,"big":123456789012345678901,"s":"12x","neg":"-1","d":"007"}|});
  assert (root_object t ~dst:0);
  let get k =
    assert (find_field t 0 k ~dst:1);
    1
  in
  Alcotest.(check int) "int" 42 (int t (get "i"));
  Alcotest.(check (float 0.)) "float" 2.5 (float t (get "f"));
  Alcotest.(check int) "digits" 7 (int_of_digits t (get "d"));
  Alcotest.(check int) "not digits" min_int (int_of_digits t (get "s"));
  Alcotest.(check int) "sign" min_int (int_of_digits t (get "neg"));
  Alcotest.(check int) "too big" min_int (int t (get "big"));
  Alcotest.(check bool) "still ok" true (ok t)
;;

(* Asking a number for a string, or a string for an int, is a mismatch,
   not a broken document. *)
let mismatch () =
  let t = create () in
  assert (iterate t {|{"n":1,"s":"x"}|});
  assert (root_object t ~dst:0);
  assert (find_field t 0 "n" ~dst:1);
  Alcotest.(check str) "string of number" None (string t 1);
  Alcotest.(check int) "digits of number" min_int (int_of_digits t 1);
  assert (find_field t 0 "s" ~dst:1);
  Alcotest.(check int) "int of string" min_int (int t 1);
  Alcotest.(check bool) "ok" true (ok t);
  Alcotest.(check str) "then read" (Some "x") (string t 1)
;;

let poisoned () =
  let t = create () in
  assert (iterate t {|{"a":[1,2,}|});
  assert (root_object t ~dst:0);
  assert (find_field t 0 "a" ~dst:1);
  assert (get_array t 1 ~dst:2);
  assert (array_start t 2 ~it:3);
  while array_next t ~it:3 ~dst:4 do
    ignore (int t 4)
  done;
  Alcotest.(check bool) "poisoned" false (ok t);
  Alcotest.(check bool) "later calls fail" false (find_field t 0 "a" ~dst:5);
  (* A new document starts clean. *)
  assert (iterate t {|{"a":1}|});
  Alcotest.(check bool) "fresh" true (ok t)
;;

let refused () =
  let t = parser () in
  assert (find_field t 0 "arg" ~dst:1);
  Alcotest.(check bool) "value is not an object" false (find_field t 1 "channel" ~dst:2);
  Alcotest.(check bool) "slot out of range" false (find_field t 0 "arg" ~dst:99);
  Alcotest.(check bool) "negative slot" false (root_object t ~dst:(-1));
  Alcotest.(check bool) "empty slot" true (kind t 7 = Kind.Invalid);
  assert (iterate t {|{"x":1}|});
  Alcotest.(check bool) "stale slot" false (find_field t 0 "x" ~dst:1);
  Alcotest.(check str) "stale value" None (string t 1)
;;

(* Something after the document is refused, by [iterate] or, at the latest,
   by [at_end] once the root has been read: On-Demand does not look at what
   it has not reached. *)
let trailing () =
  let accepted s =
    let t = create () in
    iterate t s
    && root_object t ~dst:0
    && object_start t 0 ~it:1
    &&
    (while object_next t ~it:1 ~dst:2 do
       ()
     done;
     at_end t)
  in
  Alcotest.(check bool) "clean" true (accepted {|{"a":1}  |});
  Alcotest.(check bool) "garbage" false (accepted {|{"a":1} x|});
  Alcotest.(check bool) "second value" false (accepted {|{"a":1} 2|})
;;

(* The padded buffer grows for a large document and is reused after. *)
let reuse () =
  let t = create () in
  let big =
    "{\"xs\":[" ^ String.concat "," (List.init 100_000 string_of_int) ^ "],\"k\":\"v\"}"
  in
  for _ = 1 to 3 do
    List.iter
      (fun s ->
         assert (iterate t s);
         assert (root_object t ~dst:0);
         assert (find_field t 0 "k" ~dst:1);
         Alcotest.(check str) "k" (Some "v") (string t 1))
      [ big; {|{"k":"v"}|} ]
  done
;;

let many_parsers () =
  for _ = 1 to 10_000 do
    ignore (Sys.opaque_identity (create ~slots:4 ()))
  done;
  Gc.full_major ()
;;

let () =
  Alcotest.run
    "simdjson"
    [ ( "read"
      , [ Alcotest.test_case "members" `Quick members
        ; Alcotest.test_case "arrays" `Quick arrays
        ; Alcotest.test_case "objects" `Quick objects
        ; Alcotest.test_case "escapes" `Quick escapes
        ; Alcotest.test_case "scalars" `Quick scalars
        ] )
    ; ( "failure"
      , [ Alcotest.test_case "mismatch" `Quick mismatch
        ; Alcotest.test_case "poisoned" `Quick poisoned
        ; Alcotest.test_case "refused" `Quick refused
        ; Alcotest.test_case "trailing" `Quick trailing
        ] )
    ; ( "resources"
      , [ Alcotest.test_case "reuse" `Quick reuse
        ; Alcotest.test_case "many parsers" `Quick many_parsers
        ] )
    ]
;;
