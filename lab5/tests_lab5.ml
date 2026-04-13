(* Tests for lab5.ml *)

open Lab5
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

let eps = 1.0e-8

let unmeter (`Meter m) = m
let ungram (`Gram f) = f
let unsecond (`Second s) = s

let get_length_meter p =
  match p with
    | `Length (`Meter l) -> l
    | _ -> failwith "get_length_meter"

let get_mass_gram p =
  match p with
    | `Mass (`Gram g) -> g
    | _ -> failwith "get_mass_gram"

let get_time_second p =
  match p with
    | `Time (`Second s) -> s
    | _ -> failwith "get_time_second"

let string_of_list convert lst =
  List.map convert lst
    |> String.concat "; "
    |> fun s -> sprintf "[%s]" s

let string_of_array convert arr =
  Array.to_list arr
    |> List.map convert
    |> String.concat "; "
    |> fun s -> sprintf "[%s]" s

let string_of_inst = function
  | Push_int i -> sprintf "Push_int %d" i
  | Push_var v -> sprintf "Push_var \"%s\"" v
  | Op_add -> "Op_add"
  | Op_mul -> "Op_mul"
  | Op_pow -> "Op_pow"

let string_of_int_list = string_of_list string_of_int
let string_of_int_array = string_of_array string_of_int
let string_of_string_array = string_of_array (fun s -> s)
let string_of_inst_list = string_of_list string_of_inst

(* Test function for selection sort. *)
let ss_and_return arr =
  begin
    selection_sort arr;
    arr
  end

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
let assert_int_array_equal = assert_equal string_of_int_array
let assert_string_array_equal = assert_equal string_of_string_array
let assert_inst_list_equal = assert_equal string_of_inst_list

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
 * Test data.
 * ---------------------------------------------------------------------- *)

let e1 = Int 1
let e2 = Var "x"
let e3 = Add (e1, e2)
let e4 = Add (e2, e1)
let e5 = Mul (e1, e2)
let e6 = Mul (e2, e1)
let e7 = Pow (e1, 0)
let e8 = Pow (e2, 1)
let e9 = Add (e3, e4)
let e10 = Mul (e4, e3)
let e11 = Pow (e3, 2)
let e12 = Add (e9, e10)
let e13 = Mul (e10, e9)
let e14 = Pow (e10, 3)
let e15 = Pow (Add (Mul (Int 10, Var "x"), Var "y"), 10)

let i1 = [Push_int 1]
let i2 = [Push_var "x"]
let i3 = [Push_var "x"; Push_int 1; Op_add]
let i4 = [Push_int 1; Push_var "x"; Op_add]
let i5 = [Push_var "x"; Push_int 1; Op_mul]
let i6 = [Push_int 1; Push_var "x"; Op_mul]
let i7 = [Push_int 0; Push_int 1; Op_pow]
let i8 = [Push_int 1; Push_var "x"; Op_pow]
let i9 = [Push_int 1; Push_var "x"; Op_add; Push_var "x"; Push_int 1; Op_add; Op_add]
let i10 = [Push_var "x"; Push_int 1; Op_add; Push_int 1; Push_var "x"; Op_add; Op_mul]
let i11 = [Push_int 2; Push_var "x"; Push_int 1; Op_add; Op_pow]
let i12 = [Push_var "x"; Push_int 1; Op_add; Push_int 1; Push_var "x"; Op_add; Op_mul; Push_int 1; Push_var "x"; Op_add; Push_var "x"; Push_int 1; Op_add; Op_add; Op_add]
let i13 = [Push_int 1; Push_var "x"; Op_add; Push_var "x"; Push_int 1; Op_add; Op_add; Push_var "x"; Push_int 1; Op_add; Push_int 1; Push_var "x"; Op_add; Op_mul; Op_mul]
let i14 = [Push_int 3; Push_var "x"; Push_int 1; Op_add; Push_int 1; Push_var "x"; Op_add; Op_mul; Op_pow]
let i15 = [Push_int 10; Push_var "y"; Push_var "x"; Push_int 10; Op_mul; Op_add; Op_pow]

(* ----------------------------------------------------------------------
 * Test functions.
 * ---------------------------------------------------------------------- *)

let test_fibonacci () = begin
  print_test "fibonacci";
  assert_int_equal 1  (fibonacci 0) 0;
  assert_int_equal 2  (fibonacci 1) 1;
  assert_int_equal 3  (fibonacci 2) 1;
  assert_int_equal 4  (fibonacci 3) 2;
  assert_int_equal 5  (fibonacci 5) 5;
  assert_int_equal 6  (fibonacci 10) 55;
  assert_int_equal 7  (fibonacci 40) 102334155;
end

let test_fibonacci2 () = begin
  print_test "fibonacci2";
  assert_int_equal 1 (fibonacci2 0) 0;
  assert_int_equal 2 (fibonacci2 1) 1;
  assert_int_equal 3 (fibonacci2 2) 1;
  assert_int_equal 4 (fibonacci2 3) 2;
  assert_int_equal 5 (fibonacci2 5) 5;
  assert_int_equal 6 (fibonacci2 10) 55;
  assert_int_equal 7 (fibonacci2 40) 102334155
end

let test_selection_sort () = begin
  print_test "selection sort";
  assert_int_array_equal 1 (ss_and_return [| |]) [| |];
  assert_int_array_equal 2 (ss_and_return [| 1 |]) [| 1 |];
  assert_int_array_equal 3 (ss_and_return [| 1; 1 |]) [| 1; 1 |];
  assert_int_array_equal 4 (ss_and_return [| 2; 1 |]) [| 1; 2 |];
  assert_int_array_equal 5 (ss_and_return [| 1; 1; 1 |]) [| 1 ; 1; 1 |];
  assert_int_array_equal 6 (ss_and_return [| 1; 2; 3; 4; 5 |]) [| 1 ; 2; 3; 4; 5 |];
  assert_int_array_equal 7 (ss_and_return [| 5; 2; 3; 1; 4 |]) [| 1 ; 2; 3; 4; 5 |];
  assert_int_array_equal 8 (ss_and_return [| 5; 3; 3; 5; 1 |]) [| 1 ; 3; 3; 5; 5 |];
  assert_string_array_equal 9
    (ss_and_return [| "foo"; "bar"; "baz" |])
    [| "bar"; "baz"; "foo" |]
end

let test_get_meters () = begin
  print_test "get_meters";
  assert_float_equal 1 eps (get_meters (`Meter 1.0)) 1.0;
  assert_float_equal 2 eps (get_meters (`Foot  2.0)) 0.6096;
  assert_float_equal 3 eps (get_meters (`Inch  3.0)) 0.0762;
end

let test_get_grams () = begin
  print_test "get_grams";
  assert_float_equal 1 eps (get_grams (`Gram 1.0)) 1.0;
  assert_float_equal 2 eps (get_grams (`Kilo 2.0)) 2000.0;
  assert_float_equal 3 eps (get_grams (`Slug 3.0)) 43781.709609;
end

let test_get_seconds () = begin
  print_test "get_seconds";
  assert_float_equal 1 eps (get_seconds (`Second 1.0)) 1.0;
  assert_float_equal 2 eps (get_seconds (`Minute 2.0)) 120.0;
  assert_float_equal 3 eps (get_seconds (`Hour   3.0)) 10800.0;
  assert_float_equal 4 eps (get_seconds (`Day    4.0)) 345600.0;
end

let test_mass_add () = begin
  print_test "mass_add";
  assert_float_equal 1 eps (ungram (mass_add (`Gram 1.0) (`Slug 2.0))) 29188.806406;
  assert_float_equal 2 eps (ungram (mass_add (`Gram 1.0) (`Kilo 2.0))) 2001.0;
  assert_float_equal 3 eps (ungram (mass_add (`Slug 1.0) (`Kilo 2.0))) 16593.903203;
end

let test_time_add () = begin
  print_test "time_add";
  assert_float_equal 1 eps (unsecond (time_add (`Second 1.0) (`Minute 2.0))) 121.0;
  assert_float_equal 2 eps (unsecond (time_add (`Minute 1.0) (`Hour 2.0))) 7260.0;
  assert_float_equal 3 eps (unsecond (time_add (`Hour 1.0) (`Day 2.0))) 176400.0;
  assert_float_equal 4 eps (unsecond (time_add (`Day 1.0) (`Second 2.0))) 86402.0
end

let test_unit_add () = begin
  print_test "unit_add";
  assert_float_equal 1 eps
    (get_length_meter (unit_add (`Length (`Meter 1.0)) (`Length (`Foot 2.0))))
    1.609600;
  assert_float_equal 2 eps
    (get_length_meter (unit_add (`Length (`Inch 1.0)) (`Length (`Foot 2.0))))
    0.635000;

  assert_float_equal 3 eps
    (get_mass_gram (unit_add (`Mass (`Gram 1.0)) (`Mass (`Kilo 2.0))))
    2001.0;
  assert_float_equal 4 eps
    (get_mass_gram (unit_add (`Mass (`Slug 1.0)) (`Mass (`Kilo 2.0))))
    16593.903203;

  assert_float_equal 5 eps
    (get_time_second (unit_add (`Time (`Second 1.0)) (`Time (`Minute 2.0))))
    121.0;
  assert_float_equal 6 eps
    (get_time_second (unit_add (`Time (`Minute 1.0)) (`Time (`Hour 2.0))))
    7260.0;

  assert_fail 7
    (fun () -> unit_add (`Length (`Meter 1.0)) (`Time (`Second 1.0)));
  assert_fail 8
    (fun () -> unit_add (`Length (`Meter 1.0)) (`Mass (`Gram 1.0)));
end

let test_compile () = begin
  print_test "compile";
  assert_inst_list_equal 1 (Fcompiler.compile e1) i1;
  assert_inst_list_equal 2 (Fcompiler.compile e2) i2;
  assert_inst_list_equal 3 (Fcompiler.compile e3) i3;
  assert_inst_list_equal 4 (Fcompiler.compile e4) i4;
  assert_inst_list_equal 5 (Fcompiler.compile e5) i5;
  assert_inst_list_equal 6 (Fcompiler.compile e6) i6;
  assert_inst_list_equal 7 (Fcompiler.compile e7) i7;
  assert_inst_list_equal 8 (Fcompiler.compile e8) i8;
  assert_inst_list_equal 9 (Fcompiler.compile e9) i9;
  assert_inst_list_equal 10 (Fcompiler.compile e10) i10;
  assert_inst_list_equal 11 (Fcompiler.compile e11) i11;
  assert_inst_list_equal 12 (Fcompiler.compile e12) i12;
  assert_inst_list_equal 13 (Fcompiler.compile e13) i13;
  assert_inst_list_equal 14 (Fcompiler.compile e14) i14;
  assert_inst_list_equal 15 (Fcompiler.compile e15) i15;

  assert_inst_list_equal 16 (Icompiler.compile e1) i1;
  assert_inst_list_equal 17 (Icompiler.compile e2) i2;
  assert_inst_list_equal 18 (Icompiler.compile e3) i3;
  assert_inst_list_equal 19 (Icompiler.compile e4) i4;
  assert_inst_list_equal 20 (Icompiler.compile e5) i5;
  assert_inst_list_equal 21 (Icompiler.compile e6) i6;
  assert_inst_list_equal 22 (Icompiler.compile e7) i7;
  assert_inst_list_equal 23 (Icompiler.compile e8) i8;
  assert_inst_list_equal 24 (Icompiler.compile e9) i9;
  assert_inst_list_equal 25 (Icompiler.compile e10) i10;
  assert_inst_list_equal 26 (Icompiler.compile e11) i11;
  assert_inst_list_equal 27 (Icompiler.compile e12) i12;
  assert_inst_list_equal 28 (Icompiler.compile e13) i13;
  assert_inst_list_equal 29 (Icompiler.compile e14) i14;
  assert_inst_list_equal 30 (Icompiler.compile e15) i15;
end

let test_sum () = begin
  print_test "sum";
  assert_int_equal 1 (sum []) 0;
  assert_int_equal 1 (sum [1]) 1;
  assert_int_equal 1 (sum [1;1]) 2;
  assert_int_equal 1 (sum [1;1;1]) 3;
  assert_int_equal 1 (sum [1;2]) 3;
  assert_int_equal 1 (sum [1;2;3]) 6;
  assert_int_equal 1 (sum [1;2;3;4]) 10;
  assert_int_equal 1 (sum [1;2;3;4;3;2;1]) 16;
end

let test_factorial_y_2 () = begin
  print_test "factorial_y_2";
  assert_int_equal 1 (factorial_y_2 0) 1;
  assert_int_equal 2 (factorial_y_2 1) 1;
  assert_int_equal 3 (factorial_y_2 2) 2;
  assert_int_equal 4 (factorial_y_2 3) 6;
  assert_int_equal 5 (factorial_y_2 4) 24;
  assert_int_equal 6 (factorial_y_2 5) 120;
  assert_int_equal 7 (factorial_y_2 10) 3628800;
  assert_int_equal 8 (factorial_y_2 20) 2432902008176640000;
end

let _ =
  (* NOTE: Comment out calls to test functions
     that correspond to functions you haven't yet written: *)
  begin
    test_fibonacci ();
    test_fibonacci2 ();
    test_selection_sort ();
    test_get_meters ();
    test_get_grams ();
    test_get_seconds ();
    test_mass_add ();
    test_time_add ();
    test_unit_add ();
    test_compile ();
    test_sum ();
    test_factorial_y_2 ();

    (* Print results: *)
    test_results ()
  end
