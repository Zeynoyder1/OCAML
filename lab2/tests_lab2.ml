(* Tests for lab2.ml *)

open Lab2
open Num
open Printf

(*
 * Test scaffolding functions.
 *)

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

(*
 * Assertion functions.
 *)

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
let assert_num_equal = assert_equal string_of_num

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

let string_of_int_list = string_of_list string_of_int
let string_of_bool_list = string_of_list string_of_bool

let assert_int_list_equal = assert_equal string_of_int_list
let assert_bool_list_equal = assert_equal string_of_bool_list


(*
 * Utility functions.
 *)

let square n = n * n
let cube n = n * n * n
let inc n = n + 1
let step1 n = n + 1
let step2 n = n + 2

let ni = num_of_int
let squaren n = n */ n
let cuben n = n */ n */ n
let step1n n = n +/ (ni 1)
let step2n n = n +/ (ni 2)
let pi = atan 1.0 *. 4.

let range n =
  let rec iter i acc =
    if i = 0 then acc else iter (i - 1) (i :: acc)
  in
    iter n []

(*
 * Test functions.
 *)

let test_fast_expt () = begin
  print_test "fast_expt";
  assert_int_equal 1 (fast_expt 2 0) 1;
  assert_int_equal 2 (fast_expt 2 5) 32;
  assert_int_equal 3 (fast_expt 2 16) 65536;
  assert_int_equal 4 (fast_expt 3 4) 81;
  assert_int_equal 5 (fast_expt 14 5) 537824
end

let test_ifast_expt () = begin
  print_test "ifast_expt";
  assert_int_equal 1 (ifast_expt 2 0) 1;
  assert_int_equal 2 (ifast_expt 2 5) 32;
  assert_int_equal 3 (ifast_expt 2 16) 65536;
  assert_int_equal 4 (ifast_expt 3 4) 81;
  assert_int_equal 5 (ifast_expt 14 5) 537824
end

let test_fast_mult () = begin
  print_test "fast_mult";
  assert_int_equal 1 (fast_mult 2 0) 0;
  assert_int_equal 2 (fast_mult 2 1) 2;
  assert_int_equal 3 (fast_mult 2 7) 14;
  assert_int_equal 4 (fast_mult 2 16) 32;
  assert_int_equal 5 (fast_mult 3 4) 12;
  assert_int_equal 6 (fast_mult 31 43) 1333
end

let test_ifast_mult () = begin
  print_test "ifast_mult";
  assert_int_equal 1 (ifast_mult 2 0) 0;
  assert_int_equal 2 (ifast_mult 2 1) 2;
  assert_int_equal 3 (ifast_mult 2 7) 14;
  assert_int_equal 4 (ifast_mult 2 16) 32;
  assert_int_equal 5 (ifast_mult 3 4) 12;
  assert_int_equal 6 (ifast_mult 31 43) 1333
end

let test_foldn_sum_to () =
  let sum_to = foldn (+) 0 in
    begin
      print_test "foldn: sum_to";
      assert_int_equal 1 (sum_to 0) 0;
      assert_int_equal 2 (sum_to 1) 1;
      assert_int_equal 3 (sum_to 2) 3;
      assert_int_equal 4 (sum_to 5) 15;
      assert_int_equal 5 (sum_to 8) 36;
      assert_int_equal 6 (sum_to 10) 55;
    end

let test_foldn_fact () =
  let fact = foldn ( * ) 1 in
    begin
      print_test "foldn: fact";
      assert_int_equal 1 (fact 0) 1;
      assert_int_equal 2 (fact 1) 1;
      assert_int_equal 3 (fact 2) 2;
      assert_int_equal 4 (fact 5) 120;
      assert_int_equal 5 (fact 8) 40320;
      assert_int_equal 6 (fact 10) 3628800;
    end

let test_isum () = begin
  print_test "isum";
  assert_num_equal 1 (isum squaren (ni 10) step1n (ni 0)) (ni 0);
  assert_num_equal 2 (isum squaren (ni 4) step1n (ni 4)) (ni 16);
  assert_num_equal 3 (isum squaren (ni 0) step1n (ni 10)) (ni 385)
end

let test_product_rec () = begin
  print_test "product_rec";
  assert_num_equal 1 (product_rec squaren (ni 10) step1n (ni 1)) (ni 1);
  assert_num_equal 2 (product_rec squaren (ni 1) step1n (ni 5)) (ni 14400);
  assert_num_equal 3 (product_rec cuben (ni 1) step2n (ni 5)) (ni 3375)
end

let test_product_iter () = begin
  print_test "product_iter";
  assert_num_equal 1 (product_iter squaren (ni 10) step1n (ni 1)) (ni 1);
  assert_num_equal 2 (product_iter squaren (ni 1) step1n (ni 5)) (ni 14400);
  assert_num_equal 3 (product_iter cuben (ni 1) step2n (ni 5)) (ni 3375)
end

let test_pi_approx () = begin
  print_test "pi_approx";
  assert_float_equal 1 0.001 pi_approx pi
end

let test_factorial_rec () = begin
  print_test "factorial_rec";
  assert_num_equal 1 (factorial_rec (ni 0)) (ni 1);
  assert_num_equal 2 (factorial_rec (ni 5)) (ni 120);
  assert_num_equal 3 (factorial_rec (ni 10)) (ni 3628800)
end

let test_factorial_iter () = begin
  print_test "factorial_iter";
  assert_num_equal 1 (factorial_iter (ni 0)) (ni 1);
  assert_num_equal 2 (factorial_iter (ni 5)) (ni 120);
  assert_num_equal 3 (factorial_iter (ni 10)) (ni 3628800)
end

let test_accumulate_rec () = begin
  print_test "accumulate_rec";
  assert_num_equal 1
    (accumulate_rec
       (+/)
       (ni 42)
       (fun n -> n */ n)
       (ni 10)
       (fun n -> n +/ (ni 3)) (ni 1000))
    (ni 111611587)
end

let test_accumulate_iter () = begin
  print_test "accumulate_iter";
  assert_num_equal 1
    (accumulate_rec
       (+/)
       (ni 42)
       (fun n -> n */ n)
       (ni 10)
       (fun n -> n +/ (ni 3)) (ni 1000))
    (ni 111611587)
end

let test_sum () = begin
  print_test "sum";
  assert_num_equal 1 (sum squaren (ni 10) step1n (ni 1)) (ni 0);
  assert_num_equal 2 (sum squaren (ni 1) step1n (ni 5)) (ni 55);
  assert_num_equal 3 (sum cuben (ni 1) step2n (ni 5)) (ni 153)
end

let test_product () = begin
  print_test "product";
  assert_num_equal 1 (product squaren (ni 10) step1n (ni 1)) (ni 1);
  assert_num_equal 2 (product squaren (ni 1) step1n (ni 5)) (ni 14400);
  assert_num_equal 3 (product cuben (ni 1) step2n (ni 5)) (ni 3375)
end

let test_compose () = begin
  print_test "compose";
  assert_int_equal 1 ((compose square step1) 6) 49;
  assert_int_equal 2 ((compose step1 square) 6) 37;
  assert_int_equal 3 ((compose cube step2) 6) 512;
  assert_int_equal 4 ((compose step2 cube) 6) 218
end

let test_repeated () = begin
  print_test "repeated";
  assert_int_equal 1 ((repeated square 2) 5) 625;
  assert_int_equal 2 ((repeated cube 3) 2) 134217728
end

let test_smooth () =
  let eps = 0.00001 in
    begin
      print_test "smooth";
      assert_float_equal 1 eps (smooth 0.1 sin 0.0) 0.0;
      assert_float_equal 2 eps (smooth 0.1 sin 0.1) 0.0995009158;
      assert_float_equal 3 eps (smooth 0.1 sin 1.0) 0.8386684181;
      assert_float_equal 4 eps (smooth 0.1 sin 3.0) 0.1406499999;
      assert_float_equal 5 eps (smooth 0.1 sin (pi /. 2.0)) 0.9966694435;
    end

let test_nsmoothed () =
  let eps = 0.00001 in
    begin
      print_test "nsmoothed";
      assert_float_equal  1 eps (nsmoothed 0.1 sin 0 0.0) 0.0;
      assert_float_equal  2 eps (nsmoothed 0.1 sin 0 1.0) 0.8414709848;
      assert_float_equal  3 eps (nsmoothed 0.1 sin 0 2.0) 0.9092974268;
      assert_float_equal  4 eps (nsmoothed 0.1 sin 0 (pi /. 2.0)) 1.0;
      assert_float_equal  5 eps (nsmoothed 0.1 sin 0 10.0) (-0.5440211109);
      assert_float_equal  6 eps (nsmoothed 0.1 sin 1 0.0) 0.0;
      assert_float_equal  7 eps (nsmoothed 0.1 sin 1 1.0) 0.8386684182;
      assert_float_equal  8 eps (nsmoothed 0.1 sin 1 2.0) 0.9062689604;
      assert_float_equal  9 eps (nsmoothed 0.1 sin 1 (pi /. 2.0)) 0.9966694435;
      assert_float_equal 10 eps (nsmoothed 0.1 sin 1 10.0) (-0.5422092179);
      assert_float_equal 11 eps (nsmoothed 0.1 sin 10 0.0) 0.0;
      assert_float_equal 12 eps (nsmoothed 0.1 sin 10 1.0) 0.8138616443;
      assert_float_equal 13 eps (nsmoothed 0.1 sin 10 2.0) 0.8794626461;
      assert_float_equal 14 eps (nsmoothed 0.1 sin 10 (pi /. 2.0)) 0.9671891949;
      assert_float_equal 15 eps (nsmoothed 0.1 sin 10 10.0) (-0.5261713402);
    end

let test_is_prime () = begin
  print_test "is_prime";
  assert_int_list_equal 1
    (List.filter is_prime (range 100))
    [2; 3; 5; 7; 11; 13; 17; 19; 23; 29; 31; 37; 41; 43; 47; 53; 
     59; 61; 67; 71; 73; 79; 83; 89; 97];
  assert_bool_list_equal 2
    (List.map is_prime [-2; -1; 0; 1]) 
    [false; false; false; false]
end

let test_smallest_prime_factor () =
  let input =
    [4; 6; 8; 9; 10; 12; 14; 15; 16; 18; 20; 21; 22; 24; 25; 
     26; 27; 28; 30; 32; 33; 34; 35; 36; 38; 39; 40; 42; 44; 
     45; 46; 48; 49; 50; 51; 52; 54; 55; 56; 57; 58; 60; 62; 
     63; 64; 65; 66; 68; 69; 70; 72; 74; 75; 76; 77; 78; 80; 
     81; 82; 84; 85; 86; 87; 88; 90; 91; 92; 93; 94; 95; 96; 
     98; 99; 100]
  in
  let output =
    [2; 2; 2; 3; 2; 2; 2; 3; 2; 2; 2; 3; 2; 2; 5; 2; 3; 2; 2; 2; 3; 
     2; 5; 2; 2; 3; 2; 2; 2; 3; 2; 2; 7; 2; 3; 2; 2; 5; 2; 3; 2; 2; 
     2; 3; 2; 5; 2; 2; 3; 2; 2; 2; 3; 2; 7; 2; 2; 3; 2; 2; 5; 2; 3; 
     2; 2; 7; 2; 3; 2; 5; 2; 2; 3; 2];
  in
    begin
      print_test "smallest_prime_factor";
      assert_int_list_equal 1 (List.map smallest_prime_factor input) output;
      assert_int_equal 2 (smallest_prime_factor 42009217) 641
    end

let _ =
  (* NOTE: Comment out calls to test functions
     that correspond to functions you haven't yet written: *)
  begin
    test_fast_expt ();
    test_ifast_expt ();
    test_fast_mult ();
    test_ifast_mult ();
    test_foldn_sum_to ();
    test_foldn_fact ();
    test_isum ();
    test_product_rec ();
    test_product_iter ();
    test_pi_approx ();
    test_factorial_rec ();
    test_factorial_iter ();
    test_accumulate_rec ();
    test_accumulate_iter ();
    test_sum ();
    test_product ();
    test_compose ();
    test_repeated ();
    test_smooth ();
    test_nsmoothed ();
    test_is_prime ();
    test_smallest_prime_factor ();

    (* Print results: *)
    test_results ()
  end
