(* Tests for lab6.ml *)

open Lab6
open Printf

(* ----------------------------------------------------------------------
 * Test scaffolding functions.
 * ---------------------------------------------------------------------- *)

let tests_passed = ref 0
let tests_total = ref 0
let verbose = ref true

let reset_tests () =
  begin
    tests_passed := 0;
    tests_total := 0;
  end

let test_results () = begin
  printf "\n------------------------------------------------------------\n";
  printf ">>> Total number of tests: %d\n" !tests_total;
  printf ">>> Tests passed: %d\n" !tests_passed;
  printf "------------------------------------------------------------\n"
end

let print_test lbl =
  printf ">>> TEST: %s\n%!" lbl

(* ----------------------------------------------------------------------
 * Utility functions and values.
 * ---------------------------------------------------------------------- *)

let eps = 0.00000001

let string_of_list convert lst =
  List.map convert lst
    |> String.concat "; "
    |> fun s -> sprintf "[%s]" s

let string_of_int_list = string_of_list string_of_int
let string_of_string_list = string_of_list (fun s -> s)

type 'a stream =
  | Nil
  | Cons of 'a * ('a stream) my_lazy_t

let stream_head = function
  | Nil -> failwith "head of empty stream"
  | Cons (h, _) -> h

let stream_tail = function
  | Nil -> failwith "tail of empty stream"
  | Cons (_, t) -> force t

let rec stream_nth s n =
  if n = 0
    then stream_head s
    else stream_nth (stream_tail s) (n - 1)

let rec integers_starting_from n =
  Cons (n, make_lazy (fun () -> integers_starting_from (n + 1)))

(* ----------------------------------------------------------------------
 * Assertion functions.
 * ---------------------------------------------------------------------- *)

let assert_fail i thunk =
  begin
    incr tests_total;
    try
      begin
        thunk ();
        printf "    - TEST %d FAILED by not raising `Failure` exception" i
      end
    with (Failure _) ->
      begin
        if !verbose then
          printf "    + TEST %d PASSED\n%!" i;
        incr tests_passed
      end
  end

let assert_equal convert i got expected =
  begin
    incr tests_total;
    if got <> expected then
      printf
        "    - TEST %d FAILED: expected (%s), got (%s)\n%!"
        i (convert expected) (convert got)
    else
      begin
        if !verbose then
          printf "    + TEST %d PASSED\n%!" i;
        incr tests_passed
      end
  end

let assert_int_equal = assert_equal string_of_int
let assert_int_list_equal = assert_equal string_of_int_list
let assert_string_equal = assert_equal (fun s -> s)
let assert_string_list_equal = assert_equal string_of_string_list

let cmp_float ~epsilon got expected =
  abs_float (expected -. got) <= epsilon

let assert_float_equal i epsilon got expected =
  begin
    incr tests_total;
    if not (cmp_float ~epsilon got expected) then
      printf
        "    - TEST %d FAILED: expected (%f), got (%f)\n%!"
        i expected got
    else
      begin
        if !verbose then
          printf "    + TEST %d PASSED\n%!" i;
        incr tests_passed
      end
  end

(* ----------------------------------------------------------------------
 * Test functions.
 * ---------------------------------------------------------------------- *)

let test_heap_sort () = begin
  print_test "heap_sort";
  assert_int_list_equal 1 (heap_sort []) [];
  assert_int_list_equal 2 (heap_sort [0]) [0];
  assert_int_list_equal 3 (heap_sort [0;0]) [0;0];
  assert_int_list_equal 4 (heap_sort [1;0]) [0;1];
  assert_int_list_equal 5 (heap_sort [1;0;1]) [0;1;1];
  assert_int_list_equal 6 (heap_sort [4;1;2;3;0;2;3]) [0;1;2;2;3;3;4];
  assert_int_list_equal 7 (heap_sort [5;1;2;4;3]) [1;2;3;4;5];
  assert_int_list_equal 8 (heap_sort [5;4;3;2;1;2;3;4;5]) [1;2;2;3;3;4;4;5;5]
end

let test_heap_sort_2 () = begin
  print_test "heap_sort_2";
  assert_string_list_equal 1 (heap_sort_2 []) [];
  assert_string_list_equal 2 (heap_sort_2 ["a"]) ["a"];
  assert_string_list_equal 3 (heap_sort_2 ["a";"b"]) ["a";"b"];
  assert_string_list_equal 4 (heap_sort_2 ["b";"a"]) ["a";"b"];
  assert_string_list_equal 5
    (heap_sort_2 ["foo";"bar";"baz"]) ["bar";"baz";"foo"];
  assert_string_list_equal 6
    (heap_sort_2 ["f";"f";"b"]) ["b";"f";"f"];
  assert_string_list_equal 7
    (heap_sort_2 ["e";"d";"c";"b";"a";"b";"c";"d";"e"])
      ["a";"b";"b";"c";"c";"d";"d";"e";"e"]
end

let test_streams () = begin
  print_test "streams";
  assert_int_equal 1
    (let lz = make_lazy (fun () -> 100 * 100 * 100) in force lz)
    1000000;
  assert_int_equal 2
    (stream_nth (integers_starting_from 1) 10) 11;
end

let _ =
  (* NOTE: Comment out calls to test functions
     that correspond to functions you haven't yet written: *)
  begin
    test_heap_sort ();
    test_heap_sort_2 ();
    test_streams ();

    (* Print results: *)
    test_results ()
  end

