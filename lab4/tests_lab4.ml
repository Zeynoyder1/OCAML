(* Tests for lab4.ml *)

open Lab4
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

let square n = n * n

let string_of_unit () = "()"

let rec string_of_nat n =
  match n with
    | Zero -> "Zero"
    | Succ Zero -> "Succ Zero"
    | Succ n' -> "Succ (" ^ string_of_nat n' ^ ")"

let string_of_list convert lst =
  List.map convert lst
    |> String.concat "; "
    |> fun s -> sprintf "[%s]" s

let rec string_of_mobile (Mobile (b1, b2)) =
  Printf.sprintf "Mobile (%s, %s)" (string_of_branch b1) (string_of_branch b2)
and string_of_branch b =
  match b with
    | Weight (i1, i2) -> Printf.sprintf "Weight (%d, %d)" i1 i2
    | Structure (i, m) ->
        Printf.sprintf "Structure (%d, %s)" i (string_of_mobile m)

let string_of_structure = function
   | `Weight i -> Printf.sprintf "`Weight %d" i
   | `Structure m -> Printf.sprintf "`Structure (%s)" (string_of_mobile m)

let rec string_of_mobile' m =
  let lb = string_of_branch' m.left in
  let rb = string_of_branch' m.right in
    Printf.sprintf "{ left : %s; right : %s }" lb rb
and string_of_branch' (Branch' (i, c)) =
  Printf.sprintf "Branch' (%d, %s)" i (string_of_contents' c)
and string_of_contents' = function
  | Weight' i -> Printf.sprintf "Weight' %d" i
  | Structure' m -> Printf.sprintf "Structure' %s" (string_of_mobile' m)

let string_of_structure' = function
   | `Weight i -> Printf.sprintf "`Weight %d" i
   | `Structure m -> Printf.sprintf "`Structure (%s)" (string_of_mobile' m)

let rec string_of_tree (Tree lst) =
  let string_of_elem = function
    | Num i -> Printf.sprintf "Num %s" (string_of_int i)
    | Sub t -> Printf.sprintf "Sub %s" (string_of_tree t)
  in
    String.concat " " (List.map string_of_elem lst)

let rec string_of_expr = function
  | Int i -> Printf.sprintf "Int %d" i
  | Var s -> Printf.sprintf "Var %s" s
  | Add (e1, e2) ->
      Printf.sprintf "Add (%s, %s)" (string_of_expr e1) (string_of_expr e2)
  | Mul (e1, e2) ->
      Printf.sprintf "Mul (%s, %s)" (string_of_expr e1) (string_of_expr e2)
  | Pow (e, i) ->
      Printf.sprintf "Pow (%s, %s)" (string_of_expr e) (string_of_int i)

(* ----------------------------------------------------------------------
 * Assertion functions.
 * ---------------------------------------------------------------------- *)

let assert_bool i result =
  begin
    incr tests_total;
    if not result then
      printf "    - TEST %d FAILED: expected true, got false\n%!" i
    else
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

let assert_nat_equal = assert_equal string_of_nat

let string_of_unit_list = string_of_list string_of_unit
let string_of_bool_list = string_of_list string_of_bool
let string_of_int_list = string_of_list string_of_int
let string_of_string_list = string_of_list (fun s -> s)
let string_of_int_list_list = string_of_list string_of_int_list
let string_of_int_list_list_list = string_of_list string_of_int_list_list

let assert_unit_list_equal = assert_equal string_of_unit_list
let assert_bool_list_equal = assert_equal string_of_bool_list
let assert_int_list_equal = assert_equal string_of_int_list
let assert_string_list_equal = assert_equal string_of_string_list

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

let check_within prec i f1 f2 =
  assert_bool i (cmp_float ~epsilon:prec f1 f2)

let check_within_points prec i p1 p2 =
  let (x1, y1) = get_coords p1 in
  let (x2, y2) = get_coords p2 in
    check_within prec i x1 x2;
    check_within prec i y1 y2

let assert_branch_equal = assert_equal string_of_branch
let assert_mobile_equal = assert_equal string_of_mobile
let assert_structure_equal s1 s2 = assert_equal string_of_structure s1 s2

let assert_branch'_equal = assert_equal string_of_branch'
let assert_mobile'_equal = assert_equal string_of_mobile'
let assert_structure'_equal s1 s2 = assert_equal string_of_structure' s1 s2

let assert_tree_equal = assert_equal string_of_tree

let assert_expr_equal = assert_equal string_of_expr

(* ----------------------------------------------------------------------
 * Test data.
 * ---------------------------------------------------------------------- *)

let p1 = make_point 0.0 0.0
let p2 = make_point 10.0 0.0
let p3 = make_point 10.0 10.0
let s1 = make_segment p1 p2
let s2 = make_segment p2 p3
let s3 = make_segment p3 p1

(* Compare two lists for "set equality" i.e. that they have the
 * same elements.  Here we require that no list have extra duplicates
 * of existing elements that the other list doesn't have. *)
let set_equal lst1 lst2 =
  List.sort compare lst1 = List.sort compare lst2

(* Test cases for mobile problem. *)

let m0 =
  make_mobile
    (make_weight 1 1)
    (make_weight 1 1)

let m1 =
  make_mobile
    (make_weight 3 4)
    (make_structure
      4
      (make_mobile
        (make_weight 1 2)
        (make_weight 2 1)))

let m2 =
  make_mobile
    (make_weight 1 400)
    (make_structure
      10
      (make_mobile
        (make_weight 100 1)
        (make_weight 1 200)))

let m3 =
  make_mobile
    (make_weight 1 (total_weight1 m2))
    (make_structure 1 m2)

let m0' =
  make_mobile'
    (make_weight' 1 1)
    (make_weight' 1 1)

let m1' =
  make_mobile'
    (make_weight' 3 4)
    (make_structure'
      4
      (make_mobile'
        (make_weight' 1 2)
        (make_weight' 2 1)))

let m2' =
  make_mobile'
    (make_weight' 1 400)
    (make_structure'
      10
      (make_mobile'
        (make_weight' 100 1)
        (make_weight' 1 200)))

let m3' =
  make_mobile'
    (make_weight' 1 (total_weight' m2'))
    (make_structure' 1 m2')

(* Test cases for tree problems *)

let tree1 = Tree
  [Num 10;
   Sub (Tree [Num 20;
              Sub (Tree [Num 42; Sub (Tree []); Num 12]);
              Sub (Tree []);
              Sub (Tree [Num 13; Sub (Tree [])])]);
   Sub (Tree []);
   Sub (Tree [Num 1; Num 2; Num 3])]

let tree2 = Tree
  [Num 100;
   Sub (Tree [Num 400;
              Sub (Tree [Num 1764; Sub (Tree []); Num 144]);
              Sub (Tree []);
              Sub (Tree [Num 169; Sub (Tree [])])]);
   Sub (Tree []);
   Sub (Tree [Num 1; Num 4; Num 9])]

(* ----------------------------------------------------------------------
 * Test functions.
 * ---------------------------------------------------------------------- *)

let test_make_point () = begin
  print_test "make_point";
  let p = make_point 1.0 3.4 in
  let (x, y) = get_coords p in
    begin
      check_within eps 1 x 1.0;
      check_within eps 2 y 3.4
    end
end

let test_make_segment () = begin
  print_test "make_segment";
  let p1 = make_point 1.0 3.4 in
  let p2 = make_point (-1.0) 43.0 in
  let s = make_segment p1 p2 in
  let (p1', p2') = get_points s in
    begin
      check_within_points eps 1 p1' p1;
      check_within_points eps 2 p2' p2
    end
end

let test_segment_length () = begin
  print_test "segment_length";
  check_within eps 1 (segment_length s1) 10.0;
  check_within eps 2 (segment_length s2) 10.0;
  check_within 0.00001 3 (segment_length s3) 14.14213
end

let test_midpoint_segment () = begin
  print_test "midpoint_segment";
  let (x, y) = get_coords (midpoint_segment s3) in
    check_within eps 1 x 5.0;
    check_within eps 2 y 5.0
end

let test_make_rectangle () = begin
  print_test "make_rectangle";
  let p1  = make_point (-1.0) 3.4 in
  let p2  = make_point 1.0 43.0 in
  let r   = make_rectangle p1 p2 in
  let rl  = rectangle_lower_segment r in
  let ru  = rectangle_upper_segment r in
  let rlf = rectangle_left_segment  r in
  let rrt = rectangle_right_segment r in
  let rp  = rectangle_perimeter r in
  let ra  = rectangle_area r in
    begin
      check_within eps 1 (segment_length rl) 2.0;
      check_within eps 2 (segment_length ru) 2.0;
      check_within eps 3 (segment_length rlf) 39.6;
      check_within eps 4 (segment_length rrt) 39.6;
      check_within eps 5 rp 83.2;
      check_within eps 6 ra 79.2
    end
end

let test_make_rectangle2 () = begin
  print_test "make_rectangle2";
  let x1  = -1.0 in
  let x2  = 1.0 in
  let y1  = 3.4 in
  let y2  = 43.0 in
  let r   = make_rectangle2 x1 y1 x2 y2 in
  let rl  = rectangle_lower_segment2 r in
  let ru  = rectangle_upper_segment2 r in
  let rlf = rectangle_left_segment2  r in
  let rrt = rectangle_right_segment2 r in
  let rp  = rectangle_perimeter2 r in
  let ra  = rectangle_area2 r in
    begin
      check_within eps 1 (segment_length rl) 2.0;
      check_within eps 2 (segment_length ru) 2.0;
      check_within eps 3 (segment_length rlf) 39.6;
      check_within eps 4 (segment_length rrt) 39.6;
      check_within eps 5 rp 83.2;
      check_within eps 6 ra 79.2
    end
end

let test_integer_pairs () = begin
  print_test "integer_pairs";
  assert_int_equal 1 (pow 5 7) 78125;
  assert_int_equal 2 (pow 7 5) 16807;
  assert_int_equal 3 (int_log 5 78125) 7;
  assert_int_equal 4 (int_log 7 16807) 5;
  assert_int_equal 5 (make_pairi 5 7) 69984;
  assert_int_equal 6 (firsti (make_pairi 5 7)) 5;
  assert_int_equal 7 (secondi (make_pairi 5 7)) 7;
  assert_int_equal 8 (make_pairi 7 5) 31104;
  assert_int_equal 9 (firsti (make_pairi 7 5)) 7;
  assert_int_equal 10 (secondi (make_pairi 7 5)) 5
end

let test_unary_integers () = begin
  print_test "unary_integer";
  assert_unit_list_equal 1
    (prev [()]) [];
  assert_unit_list_equal 2
    (prev [(); (); (); (); ()]) [(); (); (); ()];
  assert_unit_list_equal 3
    (integer_to_unary 0) [];
  assert_unit_list_equal 4
    (integer_to_unary 1) [()];
  assert_unit_list_equal 5
    (integer_to_unary 10) [(); (); (); (); (); (); (); (); (); ()];
  assert_int_equal 6
    (unary_to_integer [(); (); (); (); (); (); (); (); ()]) 9;
  assert_int_equal 7
    (unary_to_integer [(); (); ()]) 3;
  assert_int_equal 8
    (unary_to_integer [()]) 1;
  assert_int_equal 9
    (unary_to_integer []) 0;
  assert_unit_list_equal 10
    (unary_add [(); (); ()] []) [(); (); ()];
  assert_unit_list_equal 11
    (unary_add [] [(); (); ()]) [(); (); ()];
  assert_unit_list_equal 12
    (unary_add [(); ()] [(); (); ()]) [(); (); (); (); ()];
  assert_int_equal 13
    (unary_to_integer
      (unary_add (integer_to_unary 1001) (integer_to_unary 65535))) 66536;
end

let test_unary_integers_2 () = begin
  print_test "unary_integers_2";
  assert_nat_equal 1
    (prev' (Succ Zero)) Zero;
  assert_nat_equal 2
    (prev' (Succ (Succ (Succ (Succ (Succ Zero))))))
      (Succ (Succ (Succ (Succ Zero))));
  assert_nat_equal 3
    (integer_to_unary' 0) Zero;
  assert_nat_equal 4
    (integer_to_unary' 1) (Succ Zero);
  assert_nat_equal 5
    (integer_to_unary' 10)
    (Succ (Succ (Succ (Succ (Succ
      (Succ (Succ (Succ (Succ (Succ Zero))))))))));
  assert_int_equal 6
    (unary_to_integer'
      (Succ (Succ (Succ (Succ (Succ
        (Succ (Succ (Succ (Succ Zero)))))))))) 9;
  assert_int_equal 7
    (unary_to_integer' (Succ (Succ (Succ Zero)))) 3;
  assert_int_equal 8
    (unary_to_integer' (Succ Zero)) 1;
  assert_int_equal 9
    (unary_to_integer' Zero) 0;
  assert_nat_equal 10
    (unary_add' (Succ (Succ (Succ Zero))) Zero)
      (Succ (Succ (Succ Zero)));
  assert_nat_equal 11
    (unary_add' Zero (Succ (Succ (Succ Zero))))
      (Succ (Succ (Succ Zero)));
  assert_nat_equal 12
    (unary_add' (Succ (Succ Zero)) (Succ (Succ (Succ Zero))))
      (Succ (Succ (Succ (Succ (Succ Zero)))));
  assert_int_equal 13
    (unary_to_integer'
      (unary_add' (integer_to_unary' 1001) (integer_to_unary' 65535))) 66536;
end

let test_left_branch () = begin
   print_test "left_branch";
   assert_branch_equal 1 (left_branch m0) (Weight (1, 1));
   assert_branch_equal 2 (left_branch m1) (Weight (3, 4));
   assert_branch_equal 3 (left_branch m2) (Weight (1, 400));
   assert_branch_equal 4 (left_branch m3) (Weight (1, 601));
end

let test_right_branch () = begin
   print_test "right_branch";
   assert_branch_equal 1 (right_branch m0) (Weight (1, 1));
   assert_branch_equal 2
     (right_branch m1)
     (Structure (4, Mobile (Weight (1, 2), Weight (2, 1))));
   assert_branch_equal 3
     (right_branch m2)
     (Structure (10, Mobile (Weight (100, 1), Weight (1, 200))));
   assert_branch_equal 4
     (right_branch m3)
     (Structure (1,
       Mobile (Weight (1, 400),
         Structure (10, Mobile (Weight (100, 1), Weight (1, 200))))));
end

let test_branch_length () = begin
   print_test "branch_length";
   assert_int_equal 1 (branch_length (left_branch m0)) 1;
   assert_int_equal 2 (branch_length (right_branch m0)) 1;
   assert_int_equal 3 (branch_length (left_branch m1)) 3;
   assert_int_equal 4 (branch_length (right_branch m1)) 4;
   assert_int_equal 5 (branch_length (left_branch m2)) 1;
   assert_int_equal 6 (branch_length (right_branch m2)) 10;
   assert_int_equal 7 (branch_length (left_branch m3)) 1;
   assert_int_equal 8 (branch_length (right_branch m3)) 1;
end

let test_branch_structure () = begin
   print_test "branch_structure";
   assert_structure_equal 1
     (branch_structure (left_branch m0))
     (`Weight 1);
   assert_structure_equal 2
     (branch_structure (right_branch m0))
     (`Weight 1);
   assert_structure_equal 3
     (branch_structure (left_branch m1))
     (`Weight 4);
   assert_structure_equal 4
     (branch_structure (right_branch m1))
     (`Structure (Mobile (Weight (1, 2), Weight (2, 1))));
   assert_structure_equal 5
     (branch_structure (left_branch m2))
     (`Weight 400);
   assert_structure_equal 6
     (branch_structure (right_branch m2))
     (`Structure (Mobile (Weight (100, 1), Weight (1, 200))));
   assert_structure_equal 7
     (branch_structure (left_branch m3))
     (`Weight 601);
   assert_structure_equal 8
     (branch_structure (right_branch m3))
     (`Structure (Mobile (Weight (1, 400),
        Structure (10, Mobile (Weight (100, 1), Weight (1, 200))))))
end

let test_branch_weight1 () = begin
   print_test "branch_weight1";
   assert_int_equal 1 (branch_weight1 (left_branch m0)) 1;
   assert_int_equal 2 (branch_weight1 (right_branch m0)) 1;
   assert_int_equal 3 (branch_weight1 (left_branch m1)) 4;
   assert_int_equal 4 (branch_weight1 (right_branch m1)) 3;
   assert_int_equal 5 (branch_weight1 (left_branch m2)) 400;
   assert_int_equal 6 (branch_weight1 (right_branch m2)) 201;
   assert_int_equal 7 (branch_weight1 (left_branch m3)) 601;
   assert_int_equal 8 (branch_weight1 (right_branch m3)) 601;
end

let test_total_weight1 () = begin
   print_test "total_weight1";
   assert_int_equal 1 (total_weight1 m0) 2;
   assert_int_equal 2 (total_weight1 m1) 7;
   assert_int_equal 3 (total_weight1 m2) 601;
   assert_int_equal 4 (total_weight1 m3) 1202;
end

let test_branch_weight2 () = begin
   print_test "branch_weight2";
   assert_int_equal 1 (branch_weight2 (left_branch m0)) 1;
   assert_int_equal 2 (branch_weight2 (right_branch m0)) 1;
   assert_int_equal 3 (branch_weight2 (left_branch m1)) 4;
   assert_int_equal 4 (branch_weight2 (right_branch m1)) 3;
   assert_int_equal 5 (branch_weight2 (left_branch m2)) 400;
   assert_int_equal 6 (branch_weight2 (right_branch m2)) 201;
   assert_int_equal 7 (branch_weight2 (left_branch m3)) 601;
   assert_int_equal 8 (branch_weight2 (right_branch m3)) 601;
end

let test_total_weight2 () = begin
   print_test "total_weight2";
   assert_int_equal 1 (total_weight2 m0) 2;
   assert_int_equal 2 (total_weight2 m1) 7;
   assert_int_equal 3 (total_weight2 m2) 601;
   assert_int_equal 4 (total_weight2 m3) 1202;
end

let test_is_balanced () = begin
   print_test "is_balanced";
   assert_bool 1 (is_balanced m0);
   assert_bool 2 (is_balanced m1);
   assert_bool 3 (not (is_balanced m2));
   assert_bool 4 (not (is_balanced m3));
   assert_int_equal 5 (total_weight1 m0) 2;
   assert_int_equal 6 (total_weight1 m1) 7;
   assert_int_equal 7 (total_weight1 m2) 601;
   assert_int_equal 8 (total_weight1 m3) 1202;
   assert_int_equal 9 (total_weight2 m0) 2;
   assert_int_equal 10 (total_weight2 m1) 7;
   assert_int_equal 11 (total_weight2 m2) 601;
   assert_int_equal 12 (total_weight2 m3) 1202;
end

(* TODO: add tests for:
   make_mobile'
   make_weight'
   make_structure'
 *)

let test_left_branch' () = begin
   print_test "left_branch'";
   assert_branch'_equal 1 (left_branch' m0') (Branch' (1, Weight' 1));
   assert_branch'_equal 2 (left_branch' m1') (Branch' (3, Weight' 4));
   assert_branch'_equal 3 (left_branch' m2') (Branch' (1, Weight' 400));
   assert_branch'_equal 4 (left_branch' m3') (Branch' (1, Weight' 601));
end

let test_right_branch' () = begin
   print_test "right_branch'";
   assert_branch'_equal 1 (right_branch' m0') (Branch' (1, Weight' 1));
   assert_branch'_equal 2
     (right_branch' m1')
     (Branch' (4,
       Structure'
         { left = Branch' (1, Weight' 2);
           right = Branch' (2 , Weight' 1) }));
   assert_branch'_equal 3
     (right_branch' m2')
     (Branch' (10,
       Structure'
         { left = Branch' (100, Weight' 1);
           right = Branch' (1, Weight' 200) }));
   assert_branch'_equal 4
     (right_branch' m3')
     (Branch' (1,
       Structure'
         { left = Branch' (1, Weight' 400);
           right = Branch' (10,
                     Structure'
                       { left = Branch' (100, Weight' 1);
                         right = Branch' (1, Weight' 200) }) }));
end

let test_branch_length' () = begin
   print_test "branch_length'";
   assert_int_equal 1 (branch_length' (left_branch' m0')) 1;
   assert_int_equal 2 (branch_length' (right_branch' m0')) 1;
   assert_int_equal 3 (branch_length' (left_branch' m1')) 3;
   assert_int_equal 4 (branch_length' (right_branch' m1')) 4;
   assert_int_equal 5 (branch_length' (left_branch' m2')) 1;
   assert_int_equal 6 (branch_length' (right_branch' m2')) 10;
   assert_int_equal 7 (branch_length' (left_branch' m3')) 1;
   assert_int_equal 8 (branch_length' (right_branch' m3')) 1;
end

let test_branch_structure' () = begin
   print_test "branch_structure'";
   assert_structure'_equal 1
     (branch_structure' (left_branch' m0'))
     (`Weight 1);
   assert_structure'_equal 2
     (branch_structure' (right_branch' m0'))
     (`Weight 1);
   assert_structure'_equal 3
     (branch_structure' (left_branch' m1'))
     (`Weight 4);
   assert_structure'_equal 4
     (branch_structure' (right_branch' m1'))
     (`Structure 
        { left = Branch' (1, Weight' 2); 
          right = Branch' (2, Weight' 1) });
   assert_structure'_equal 5
     (branch_structure' (left_branch' m2'))
     (`Weight 400);
   assert_structure'_equal 6
     (branch_structure' (right_branch' m2'))
     (`Structure
        { left = Branch' (100, Weight' 1);
          right = Branch' (1, Weight' 200) });
   assert_structure'_equal 7
     (branch_structure' (left_branch' m3'))
     (`Weight 601);
   assert_structure'_equal 8
     (branch_structure' (right_branch' m3'))
     (`Structure
       { left = Branch' (1, Weight' 400); 
         right = Branch' (10, 
                   Structure' 
                     { left = Branch' (100, Weight' 1); 
                       right = Branch' (1, Weight' 200) }) });
end

let test_branch_weight' () = begin
   print_test "branch_weight'";
   assert_int_equal 1 (branch_weight' (left_branch' m0')) 1;
   assert_int_equal 2 (branch_weight' (right_branch' m0')) 1;
   assert_int_equal 3 (branch_weight' (left_branch' m1')) 4;
   assert_int_equal 4 (branch_weight' (right_branch' m1')) 3;
   assert_int_equal 5 (branch_weight' (left_branch' m2')) 400;
   assert_int_equal 6 (branch_weight' (right_branch' m2')) 201;
   assert_int_equal 7 (branch_weight' (left_branch' m3')) 601;
   assert_int_equal 8 (branch_weight' (right_branch' m3')) 601;
end

let test_total_weight' () = begin
   print_test "total_weight'";
   assert_int_equal 1 (total_weight' m0') 2;
   assert_int_equal 2 (total_weight' m1') 7;
   assert_int_equal 3 (total_weight' m2') 601;
   assert_int_equal 4 (total_weight' m3') 1202;
end

let test_is_balanced' () = begin
  print_test "is_balanced'";
  assert_bool 1 (is_balanced' m0');
  assert_bool 2 (is_balanced' m1');
  assert_bool 3 (not (is_balanced' m2'));
  assert_bool 4 (not (is_balanced' m3'));
  assert_int_equal 5 (total_weight' m0') 2;
  assert_int_equal 6 (total_weight' m1') 7;
  assert_int_equal 7 (total_weight' m2') 601;
  assert_int_equal 8 (total_weight' m3') 1202;
end

let test_square_tree () = begin
  print_test "square_tree";
  assert_tree_equal 1 (square_tree (Tree [])) (Tree []);
  assert_tree_equal 2 (square_tree' (Tree [])) (Tree []);
  assert_tree_equal 3 (square_tree tree1) tree2;
  assert_tree_equal 4 (square_tree' tree1) tree2
end

let test_square_tree'' () = begin
  print_test "square_tree''";
  let square_tree'' tree = tree_map (fun n -> n * n) tree in
    begin
      assert_tree_equal 1 (square_tree'' (Tree [])) (Tree []);
      assert_tree_equal 2 (square_tree'' tree1) tree2;
      assert_tree_equal 3 (square_tree'' tree1) (square_tree tree1);
      assert_tree_equal 4 (square_tree'' tree2) (square_tree tree2)
    end
end

let rec simplify expr =
  let e = simplify1 expr in
    if expr = e
      then expr
      else simplify e

let test_simplify () = begin
  print_test "simplify";
  assert_expr_equal 1 (simplify (Int 42)) (Int 42);
  assert_expr_equal 2 (simplify (Var "x")) (Var "x");
  assert_expr_equal 3 (simplify (Add (Int 32, Int 41))) (Int 73);
  assert_expr_equal 4
    (simplify (Add (Add (Int 1, Int 2), Add (Int 3, Int 4))))
    (Int 10);
  assert_expr_equal 5
    (simplify (Add (Mul (Int 1, Int 2), Mul (Int 3, Int 4))))
    (Int 14);
  assert_expr_equal 6
    (simplify (Mul (Mul (Int 1, Int 2), Mul (Int 3, Int 4))))
    (Int 24);
  assert_expr_equal 7
    (simplify (Mul (Add (Int 1, Int 2), Mul (Int 3, Int 4))))
    (Int 36);
  assert_expr_equal 8 (simplify (Pow (Int 0, 0))) (Int 1);
  assert_expr_equal 9 (simplify (Pow (Int 10, 2))) (Int 100);
  assert_expr_equal 10 (simplify (Pow (Add (Int 1, Int 2), 2))) (Int 9);
  assert_expr_equal 11 (simplify (Add (Var "x", Int 0))) (Var "x");
  assert_expr_equal 12 (simplify (Add (Int 0, Var "x"))) (Var "x");
  assert_expr_equal 13 (simplify (Mul (Int 0, Var "y"))) (Int 0);
  assert_expr_equal 14 (simplify (Mul (Var "y", Int 0))) (Int 0);
  assert_expr_equal 15 (simplify (Mul (Int 1, Var "z"))) (Var "z");
  assert_expr_equal 16 (simplify (Mul (Var "z", Int 1))) (Var "z");
  assert_expr_equal 17 (simplify (Pow (Var "x", 0))) (Int 1);
  assert_expr_equal 18 (simplify (Pow (Var "x", 1))) (Var "x");
  assert_expr_equal 19 (simplify (Pow (Add (Var "x", Int 0), 1))) (Var "x");
  assert_expr_equal 20
    (simplify (Add (Add (Var "x", Int 0), Mul (Var "y", Int 0))))
    (Var "x")
end

let derivative var expr =
  let e = simplify expr in
  let d = deriv var e in
    simplify d

let test_derivative () = begin
  print_test "test_derivative";
  assert_expr_equal 1 (derivative "x" (Int 10)) (Int 0);
  assert_expr_equal 2 (derivative "x" (Var "x")) (Int 1);
  assert_expr_equal 3 (derivative "x" (Var "y")) (Int 0);
  assert_expr_equal 4 (derivative "x" (Add (Var "x", Var "x"))) (Int 2);
  assert_expr_equal 5
    (derivative "x" (Add (Add (Var "x", Var "x"), Var "x")))
    (Int 3);
  assert_expr_equal 6
    (derivative "x" (Mul (Var "x", Int 42)))
    (Int 42);
  assert_expr_equal 7
    (derivative "x" (Mul (Var "x", Var "y")))
    (Var "y");
  assert_expr_equal 8
    (derivative "z" (Mul (Var "x", Var "y")))
    (Int 0);
  assert_expr_equal 9
    (derivative "x" (Mul (Pow (Var "x", 2), Mul (Int 3, Var "x"))))
    (Add (Mul (Mul (Int 2, Var "x"), Mul (Int 3, Var "x")),
          Mul (Pow (Var "x", 2), Int 3)));
  assert_expr_equal 10 (derivative "x" (Pow (Var "y", 1))) (Int 0);
  assert_expr_equal 11 (derivative "x" (Pow (Var "x", 1))) (Int 1);
  assert_expr_equal 12
    (derivative "x" (Pow (Var "x", 2)))
    (Mul ((Int 2), (Var "x")));
  assert_expr_equal 13
    (derivative "x" (Pow (Mul (Int 3, Var "x"), 3)))
    (Mul
      (Mul
        (Int 3,
          Pow (Mul (Int 3, Var "x"), 2)),
        Int 3));
  assert_expr_equal 14
    (derivative "x"
      (Add (Mul (Int 4, Pow (Var "x", 3)), Mul (Int 6, Pow (Var "x", 2)))))
    (Add (Mul (Int 4, Mul (Int 3, Pow (Var "x", 2))),
          Mul (Int 6, Mul (Int 2, Var "x"))))
end

let _ =
  (* NOTE: Comment out calls to test functions
     that correspond to functions you haven't yet written: *)
  begin
    test_make_point ();
    test_make_segment ();
    test_segment_length ();
    test_midpoint_segment ();
    test_make_rectangle ();
    test_make_rectangle2 ();
    test_integer_pairs ();
    test_unary_integers ();
    test_left_branch ();
    test_right_branch ();
    test_branch_length ();
    test_branch_structure ();
    test_branch_weight1 ();
    test_total_weight1 ();
    test_branch_weight2 ();
    test_total_weight2 ();
    test_is_balanced ();
    test_left_branch' ();
    test_right_branch' ();
    test_branch_length' ();
    test_branch_structure' ();
    test_branch_weight' ();
    test_total_weight' ();
    test_is_balanced' ();
    test_square_tree ();
    test_simplify ();
    test_derivative ();

    (* Print results: *)
    test_results ()
  end
