(* Tests for lab3.ml *)

open Lab3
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
 * Assertion functions.
 * ---------------------------------------------------------------------- *)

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

let string_of_list convert lst =
  List.map convert lst
    |> String.concat "; "
    |> fun s -> sprintf "[%s]" s

let rec string_of_int_nested_list nlst =
  match nlst with
    | Value i -> "Value " ^ string_of_int i
    | List lst ->
        List.map string_of_int_nested_list lst
          |> String.concat "; "
          |> fun s -> sprintf "[%s]" s

let string_of_bool_list = string_of_list string_of_bool
let string_of_int_list = string_of_list string_of_int
let string_of_string_list = string_of_list (fun s -> s)
let string_of_int_list_list = string_of_list string_of_int_list
let string_of_int_list_list_list = string_of_list string_of_int_list_list

let assert_bool_list_equal = assert_equal string_of_bool_list
let assert_int_list_equal = assert_equal string_of_int_list
let assert_string_list_equal = assert_equal string_of_string_list
let assert_nested_list_equal = assert_equal string_of_int_nested_list

let assert_int_list_list_equal = assert_equal string_of_int_list_list
let assert_int_list_list_list_equal = assert_equal string_of_int_list_list_list

let assert_raises_invalid_argument i f msg =
  try
    begin
      incr tests_total;
      f ();
      printf
        ("    - TEST %d FAILED: " ^^
         "expected `Invalid_arg` exception but no exception was raised")
        i
    end
  with 
    | Invalid_argument msg' ->
      if msg <> msg' then
        printf
          ("    - TEST %d FAILED: " ^^
           "`Invalid_arg` exception error message: " ^^
           "expected (%s) but got (%s)\n%!")
          i msg msg'
      else
        begin
          if !verbose then
            printf "    + TEST %d PASSED\n%!" i;
          incr tests_passed
        end
    | exn ->
      printf
        ("    - TEST %d FAILED: " ^^
         "`Invalid_arg` exception expected but a (%s) exception raised")
        i (Printexc.to_string exn)

(*
let check_within msg f1 f2 prec =
  assert_bool msg (cmp_float ~epsilon:prec f1 f2)
*)

(* Compare two lists of lists of ints for "set of set equality"
   i.e. that they are equal modulo order. *)
let assert_int_set_set_equal i got expected =
  let int_set_set_compare set1 set2 =
    let set1' = List.map (List.sort compare) set1 in
    let set2' = List.map (List.sort compare) set2 in
    let set1'' = List.sort compare set1' in
    let set2'' = List.sort compare set2' in
      set1'' = set2''
  in
  let convert = string_of_int_list_list in
    begin
      incr tests_total;
      if not (int_set_set_compare got expected) then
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

(* ---------------------------------------------------------------------- 
 * Utility functions and values.
 * ---------------------------------------------------------------------- *)

let eps = 1.0e-8
let square n = n * n


(* ---------------------------------------------------------------------- 
 * Test functions.
 * ---------------------------------------------------------------------- *)

let test_range () = begin
  print_test "range";
  assert_int_list_equal 1 (range 1 10) [1;2;3;4;5;6;7;8;9;10];
  assert_int_list_equal 2 (range 1 1) [1];
  assert_int_list_equal 3 (range 1 0) [];
end

let test_irange () = begin
  print_test "irange";
  assert_int_list_equal 1 (irange 1 10) [1;2;3;4;5;6;7;8;9;10];
  assert_int_list_equal 2 (irange 1 1) [1];
  assert_int_list_equal 3 (irange 1 0) [];
end

let test_last_sublist () = begin
  print_test "last_sublist";
  assert_raises_invalid_argument 1
    (fun () -> last_sublist [])
    "last_sublist: empty list";
  assert_int_list_equal 2 (last_sublist [1]) [1];
  assert_int_list_equal 3 (last_sublist [1;2;3;4;5]) [5];
end

let test_reverse () = begin
  print_test "reverse";
  assert_int_list_equal 1 (reverse []) [];
  assert_int_list_equal 2 (reverse [1; 2; 3; 4; 5]) [5; 4; 3; 2; 1];
  assert_int_list_list_equal 3
    (reverse [[1; 4]; [9]; [16; 25]])
    [[16; 25]; [9]; [1; 4]];
  assert_string_list_equal 4
    (reverse ["foo"; "bar"; "baz"]) ["baz"; "bar"; "foo"];
end

let test_square_list () = begin
  print_test "square_list";
  assert_int_list_equal 1 (square_list []) [];
  assert_int_list_equal 2 (square_list [2]) [4];
  assert_int_list_equal 3 (square_list [-2]) [4];
  assert_int_list_equal 4 (square_list [-2; 2; -2]) [4; 4; 4];
  assert_int_list_equal 5 (square_list [-3; 2; -1; 0]) [9; 4; 1; 0];
  assert_int_list_equal 6 (square_list [1; 2; 3; 4]) [1; 4; 9; 16];
  assert_int_list_equal 7 (square_list [1; 2; 3; 4; 5]) [1; 4; 9; 16; 25];
end

let test_square_list2 () = begin
  print_test "square_list2";
  assert_int_list_equal 1 (square_list2 []) [];
  assert_int_list_equal 2 (square_list2 [2]) [4];
  assert_int_list_equal 3 (square_list2 [-2]) [4];
  assert_int_list_equal 4 (square_list2 [-2; 2; -2]) [4; 4; 4];
  assert_int_list_equal 5 (square_list2 [-3; 2; -1; 0]) [9; 4; 1; 0];
  assert_int_list_equal 6 (square_list2 [1; 2; 3; 4]) [1; 4; 9; 16];
  assert_int_list_equal 7 (square_list2 [1; 2; 3; 4; 5]) [1; 4; 9; 16; 25];
end

let test_count_negative_numbers () = begin
  print_test "count_negative_numbers";
  assert_int_equal 1 (count_negative_numbers []) 0;
  assert_int_equal 2 (count_negative_numbers [-2; -1; 0; 1; 2]) 2;
  assert_int_equal 3 (count_negative_numbers [1; 2; 3; 4; 5]) 0;
  assert_int_equal 4 (count_negative_numbers [-2; 0; -2; 0; -1; 1]) 3;
end

let test_power_of_two_list () = begin
  print_test "power_of_two_list";
  assert_int_list_equal 1 (power_of_two_list 0) [];
  assert_int_list_equal 2 (power_of_two_list 1) [1];
  assert_int_list_equal 3 (power_of_two_list 5) [1; 2; 4; 8; 16];
end

let test_prefix_sum () = begin
  print_test "prefix_sum";
  assert_int_list_equal 1 (prefix_sum []) [];
  assert_int_list_equal 2 (prefix_sum [1]) [1];
  assert_int_list_equal 3 (prefix_sum [1; 1; 1; 1]) [1; 2; 3; 4];
  assert_int_list_equal 4 (prefix_sum [1; -1; 1; -1]) [1; 0; 1; 0];
  assert_int_list_equal 5 (prefix_sum [1; 2; 3; 4]) [1; 3; 6; 10];
end

let test_deep_reverse () = begin
  print_test "deep_reverse";
  assert_int_list_list_equal 1 (deep_reverse []) [];
  assert_int_list_list_equal 2
    (deep_reverse [[1; 1]; [2; 2]]) [[2; 2]; [1; 1]];
  assert_int_list_list_equal 3
    (deep_reverse [[1; 2]; [3; 4]]) [[4; 3]; [2; 1]];
  assert_int_list_list_list_equal 4
    (deep_reverse [[[1; 2]; [3; 4]]; [[5; 6]; [7; 8]]])
    [[[7; 8]; [5; 6]]; [[3; 4]; [1; 2]]];
end

let test_deep_reverse_nested () = begin
  print_test "deep_reverse_nested";
  assert_nested_list_equal 1
    (deep_reverse_nested (Value 10)) (Value 10);
  assert_nested_list_equal 2
    (deep_reverse_nested 
      (List [Value 10; Value 20; Value 30; Value 40])) 
    (List [Value 40; Value 30; Value 20; Value 10]);
  assert_nested_list_equal 3
    (deep_reverse_nested 
      (List [List [Value 10; Value 20]; List [Value 30; Value 40]])) 
    (List [List [Value 40; Value 30]; List [Value 20; Value 10]]);
  assert_nested_list_equal 4
    (deep_reverse_nested 
      (List [Value 10; List [Value 20; Value 30]])) 
    (List [List [Value 30; Value 20]; Value 10]);
  assert_nested_list_equal 5
    (deep_reverse_nested 
      (List [List [Value 10; Value 20]; Value 30]))
    (List [Value 30; List [Value 20; Value 10]]);
  assert_nested_list_equal 6
    (deep_reverse_nested 
      (List [Value 10; List [Value 20; List [Value 30; Value 40]; Value 50]; Value 60])) 
    (List [Value 60; List [Value 50; List [Value 40; Value 30]; Value 20]; Value 10])
end

let test_quicksort () = begin
  print_test "quicksort";
  assert_int_list_equal 1 (quicksort (<) []) [];
  assert_int_list_equal 2 (quicksort (<) [1]) [1];
  assert_int_list_equal 3 (quicksort (<) [1;2;3;4;5]) [1;2;3;4;5];
  assert_int_list_equal 4
    (quicksort (<) [5;4;3;2;1;1;2;3;4;5]) [1;1;2;2;3;3;4;4;5;5];
  assert_int_list_equal 5
    (quicksort (>) [5;4;3;2;1;1;2;3;4;5]) [5;5;4;4;3;3;2;2;1;1];
  assert_string_list_equal 6
    (quicksort (<) ["foo"; "bar"; "baz"]) ["bar"; "baz"; "foo"];
end

let test_insertion_sort () = begin
  print_test "insertion_sort";
  assert_int_list_equal 1 (insertion_sort (<) []) [];
  assert_int_list_equal 2 (insertion_sort (<) [1]) [1];
  assert_int_list_equal 3 (insertion_sort (<) [1;2;3;4;5]) [1;2;3;4;5];
  assert_int_list_equal 4
    (insertion_sort (<) [5;4;3;2;1;1;2;3;4;5]) [1;1;2;2;3;3;4;4;5;5];
  assert_int_list_equal 5
    (insertion_sort (>) [5;4;3;2;1;1;2;3;4;5]) [5;5;4;4;3;3;2;2;1;1]
end

let test_subsets () = begin
  print_test "subsets";
  assert_int_set_set_equal 1 (subsets []) [[]];
  assert_int_set_set_equal 2 (subsets [1]) [[];[1]];
  assert_int_set_set_equal 3
    (subsets [1;2;3]) [[];[3];[2];[2;3];[1];[1;3];[1;2];[1;2;3]];
  assert_int_set_set_equal 4
    (subsets [2;1;3])
     [[3]; [2;3]; [1;2;3]; [1]; [1;3]; [2]; []; [1;2]];
end

let test_accumulate_map_append_length () = begin
  print_test "accumulate: map, append, length";
  assert_int_list_equal 1 (map square [1;2;3;4;5]) [1;4;9;16;25];
  assert_int_list_equal 2 (map square []) [];
  assert_int_list_equal 3 (append [] []) [];
  assert_int_list_equal 4 (append [1] [2]) [1;2];
  assert_int_list_equal 5 (append [1;2;3;4;5] []) [1;2;3;4;5];
  assert_int_list_equal 6 (append [] [1;2;3;4;5]) [1;2;3;4;5];
  assert_int_list_equal 7
    (append [1;2;3;4;5] [6;7;8;9;10]) [1;2;3;4;5;6;7;8;9;10];
  assert_int_equal 8 (length []) 0;
  assert_int_equal 9 (length [1;2;3;4;5]) 5
end

let test_accumulate_n () = begin
  print_test "accumulate_n";
  assert_int_list_equal 1 (accumulate_n (+) 0 [[];[];[]]) [];
  assert_int_list_equal 2
    (accumulate_n (+) 0 [[1;2;3];[4;5;6];[7;8;9];[10;11;12]])
    [22;26;30];
  assert_int_list_equal 3 (accumulate_n ( * ) 1 [[2;3];[4;5]]) [8;15]
end

let test_matrix_operations () = begin
  print_test "matrix operations: dot_product, matrix_times_vector, matrix_times_matrix";
  assert_int_equal 1 (dot_product [] []) 0;
  assert_int_equal 2 (dot_product [1;2;3] [4;5;6]) 32;
  assert_int_list_equal 3 (matrix_times_vector [[1;0];[0;1]] [10;20]) [10;20];
  assert_int_list_equal 4 (matrix_times_vector [[1;2];[3;4]] [-2;3]) [4;6];
  assert_int_list_list_equal 5 (transpose [[1;2];[3;4]]) [[1;3];[2;4]];
  assert_int_list_list_equal 6
    (transpose [[1;2;3];[4;5;6]]) [[1;4];[2;5];[3;6]];
  assert_int_list_list_equal 7
    (matrix_times_matrix [[1;0];[0;1]] [[1;2];[3;4]]) 
    [[1;2];[3;4]];
  assert_int_list_list_equal 8
    (matrix_times_matrix [[1;2];[3;4]] [[1;2];[3;4]]) 
    [[7;10];[15;22]];
  assert_int_list_list_equal 9
    (matrix_times_matrix [[1;2;3];[4;5;6]] [[1;2];[3;4];[5;6]])
    [[22;28];[49;64]]
end

let _ =
  (* NOTE: Comment out calls to test functions
     that correspond to functions you haven't yet written: *)
  begin
    test_range ();
    test_irange ();
    test_last_sublist ();
    test_reverse ();
    test_square_list ();
    test_square_list2 ();
    test_count_negative_numbers ();
    test_power_of_two_list ();
    test_prefix_sum ();
    test_deep_reverse ();
    test_deep_reverse_nested ();
    test_quicksort ();
    test_insertion_sort ();
    test_subsets ();
    test_accumulate_map_append_length ();
    test_accumulate_n ();
    test_matrix_operations ();

    (* Print results: *)
    test_results ()
  end
