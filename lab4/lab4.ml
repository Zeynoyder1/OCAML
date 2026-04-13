(* Part A.1 *)
type point = {x: float; y: float}
type segment = {startp: point; endp: point}

let midpoint_segment {startp; endp} = 
  let x = (startp.x +. endp.x) /. 2. 
    in let y = (startp.y +. endp.y) /. 2.
      in {x; y}

let segment_length {startp; endp} = 
  let x2 = abs_float (startp.x -. endp.x)
    in let y2 = abs_float (startp.y -. endp.y)
      in sqrt (x2 *. x2 +. y2 *. y2)

let print_point {x; y} = 
  Printf.printf "(%g, %g)\n" x y

let make_point x y = 
  {x; y}

let get_coords {x; y} = 
  (x, y)

let make_segment startp endp = 
  {startp; endp}

let get_points {startp; endp} = 
  (startp, endp)

(* Part A.2 *)
let get_x p = let (x, _) = get_coords p in x
let get_y p = let (_, y) = get_coords p in y

type rectangle = {ll: point; ur: point}

let make_rectangle ll ur = {ll; ur}

let rectangle_lower_segment {ll; ur} =
  make_segment ll (make_point (get_x ur) (get_y ll))

let rectangle_upper_segment {ll; ur} =
  make_segment (make_point (get_x ll) (get_y ur)) ur

let rectangle_left_segment {ll; ur} =
  make_segment (make_point (get_x ll) (get_y ur)) ll

let rectangle_right_segment {ll; ur} =
  make_segment (make_point (get_x ur) (get_y ll)) ur

let rectangle_perimeter rect =
  (segment_length (rectangle_left_segment rect) +.
   segment_length (rectangle_lower_segment rect)) *. 2.0

let rectangle_area rect =
  segment_length (rectangle_left_segment rect) *.
  segment_length (rectangle_lower_segment rect)

type rectangle2 = {lx: float; ly: float; ux: float; uy: float}

let make_rectangle2 lx ly ux uy = {lx; ly; ux; uy}

let rectangle_lower_segment2 {lx; ly; ux; _} =
  make_segment (make_point lx ly) (make_point ux ly)

let rectangle_upper_segment2 {lx; ux; uy; _} =
  make_segment (make_point lx uy) (make_point ux uy)

let rectangle_left_segment2 {lx; ly; uy; _} =
  make_segment (make_point lx uy) (make_point lx ly)

let rectangle_right_segment2 {ly; ux; uy; _} =
  make_segment (make_point ux ly) (make_point ux uy)

let rectangle_perimeter2 rect =
  (segment_length (rectangle_left_segment2 rect) +.
   segment_length (rectangle_lower_segment2 rect)) *. 2.0

let rectangle_area2 rect =
  segment_length (rectangle_left_segment2 rect) *.
  segment_length (rectangle_lower_segment2 rect)

(* Part A.3 *)
let make_pair x y = fun m -> m x y
(* Or, equivalently: let make_pair x y m = m x y *)
let first z = z (fun x _ -> x)
let second z = z (fun _ y -> y)

(*
  We can start by expanding the make_pair function:
    first (make_pair x y) -> first (fun m -> m x y)
  Then, we can expand the first function:
    first (fun m -> m x y) -> (fun m -> m x y) (fun x _ -> x)
  Then, we can replace m with our passed in function (first):
    (fun m -> m x y) (fun x _ -> x) -> (fun x _ -> x) x y
  Then, we can evaluate our function for our inputs.
    (fun x _ -> x) x y -> x


  let second z = z (fun _ y -> y)

  Desugar this into: 
   let second z = fun z -> (z (fun _ y -> y)

  Bind the name "second" to the value:
    fun z -> (z (fun _ y -> y)

  Evaluate second (make_pair 1 2)
  evaluate make_pair 1 2)
    evaluate 1 -> 1
    evaluate 2 -> 2
    evaluate make_pair -> fun x y -> (fun m -> m x y)
    apply fun x y -> (fun m -> m x y) to 1 2
      substitute 1 for x, 2 for y in (fun m -> m x y)
        -> fun m -> m 1 2
      evaluate fun m -> m 1 2
    evaluate second -> fun z -> (z (fun _ y -> y)
    apply fun z -> (z (fun _ y -> y) to (fun m -> m 1 2)
      substitute (fun m -> m 1 2) for z in fun z -> (z (fun _ y -> y)
        -> (fun m -> m 1 2) (fun _ y -> y)
      evaluate (fun m -> m 1 2) (fun _ y -> y)
        evaluate (fun _ y -> y) -> (fun _ y -> y)
        evaluate (fun m -> m 1 2) -> (fun m -> m 1 2)
        apply (fun m -> m 1 2) to (fun _ y -> y)
          substitute (fun _ y -> y) for m in (m 1 2)
            -> (fun _ y -> y) 1 2
          evaluate _ -> _
          evaluate 2 -> 2
          evaluate (fun _ y -> y) -> (fun _ y -> y)
            apply (fun _ y -> y) to 1 2
              substitute 1 for _, 2 for y in (fun _ y -> y)
                -> 2
    result: 2 
*)

(* Part A.4 *)
let rec pow a b = 
  match b with 
    | 0 -> 1
    | _ -> a * (pow a (b - 1))

let rec int_log a b = 
  match b with 
    | 1 -> 0
    | _ when b mod a <> 0 -> 0
    | _ -> 1 + int_log a (b / a)

let make_pairi a b = (pow 2 a) * (pow 3 b)

let firsti a = int_log 2 a 

let secondi b = int_log 3 b

(* Part A.5 *)
let zero = []

let is_zero = function
  | [] -> true
  | () :: _ -> false

let succ u = () :: u

let prev u = 
  match u with 
    | () :: t -> t
    | _ -> invalid_arg "cannot input unary zero"

let rec integer_to_unary i = 
  if i > 0 then succ (integer_to_unary (i - 1))
  else zero
    
let rec unary_to_integer u = 
  if is_zero u then 0
  else 1 + (unary_to_integer (prev u))

let rec unary_add u1 u2 = 
  if is_zero u2 then u1
  else unary_add (succ u1) (prev u2)

type nat = Zero | Succ of nat

let zero' = Zero

let is_zero' = function
  | Zero -> true
  | Succ _ -> false

let succ' u = Succ u

let prev' u = 
  match u with 
    | Succ t -> t
    | Zero -> invalid_arg "cannot input unary zero"

let rec integer_to_unary' i = 
  if i > 0 then succ' (integer_to_unary' (i - 1))
  else zero'
    
let rec unary_to_integer' u = 
  if is_zero' u then 0
  else 1 + (unary_to_integer' (prev' u))

let rec unary_add' u1 u2 = 
  if is_zero' u2 then u1
  else unary_add' (succ' u1) (prev' u2)

(*
  No, the other definitions do not have to change from their definitions in the 
  previous representation (other than obvious name changes).
*)

(* Part A.6 *)
(* zerof = "functional zero"; we call it this so as not to be confused with
   zero or zero' previously defined. *)

let zerof = fun _ -> fun z -> z
  (* or equivalently: let zerof = fun s z -> z *)
  (* or equivalently: let zerof s z = z *)

let add1 n = fun s -> fun z -> s (n s z)
  (* or equivalently: let add1 n = fun s z -> s (n s z) *)
  (* or equivalently: let add1 n s z = s (n s z) *)

let add m n s z =  m s (n s z)

let church_to_integer n = n (fun x -> x + 1) 0

let one = fun s -> fun z -> s z
let two = fun s -> fun z -> s (s z)
let three = fun s -> fun z -> s (s (s z))
let four  = fun s -> fun z -> s (s (s (s z)))
let five  = fun s -> fun z -> s (s (s (s (s z))))
let six  = fun s -> fun z -> s (s (s (s (s (s z)))))
let seven  = fun s -> fun z -> s (s (s (s (s (s (s z))))))
let eight = fun s -> fun z -> s (s (s (s (s (s (s (s z)))))))
let nine = fun s -> fun z -> s (s (s (s (s (s (s (s (s z))))))))
let ten = fun s -> fun z -> s (s( s (s (s (s (s (s (s (s z)))))))))

(* Part A.7 *)
(* 
  val zerof: 'a -> 'b -> 'b
  This will desugar to: 
    'a -> ('b -> 'b)

	valf one: ('a -> 'b) -> 'a -> 'b
  This will desugar to:
    ('a -> 'b) -> ('a -> 'b)

  val church_to_integer : ((int -> int) -> int -> 'c) -> 'c
  This will desugar to:
    ((int -> int) -> (int -> 'c)) -> 'c

  church_to_integer zerof:
    'a must correspond to (int -> int)
    ('b -> 'b) must correspond to (int -> 'c)
      'b must correspond to int
    'c must correspond to int
      the ouptut is an int
    
	church_to_integer one:
    ('a -> 'b) must correspond to (int -> int)
      'a must correspond to int
      'b must correspond to int
    ('a -> 'b) must correspond to (int -> 'c)
      'c must correspond to int
        the output is an int
*)

(* Part B.1 *)
type mobile = Mobile of branch * branch  (* left and right branches *)
and branch =
  | Weight    of int * int     (* length and weight *)
  | Structure of int * mobile  (* length and sub-mobile *)

let make_mobile l r = Mobile (l, r)
let make_weight l w = Weight (l, w)
let make_structure l m = Structure (l, m)

let left_branch = function 
  | Mobile (l, _) -> l

let right_branch = function 
  | Mobile (_, r) -> r

let branch_length = function
  | Weight (l, _) -> l
  | Structure (l, _) -> l

let branch_structure = function
  | Weight (_, w) -> `Weight w
  | Structure (_, m) -> `Structure m

let rec branch_weight1 = function
  | Weight (_, w) -> w
  | Structure (_, m) -> total_weight1 m
  and total_weight1 = function
    | Mobile (l, r) -> (branch_weight1 l) + (branch_weight1 r)

let rec branch_weight2 b =
  match branch_structure b with 
    | `Weight w -> w
    | `Structure m -> total_weight2 m
  and total_weight2 m = 
   (branch_weight2 (left_branch m)) + (branch_weight2 (right_branch m))

let rec is_balanced branch = 
  let branch_balanced b =  
    match branch_structure b with 
      | `Weight _ -> true
      | `Structure m -> is_balanced m
  in let l = left_branch branch in
  let r = right_branch branch in
    if (branch_length l) * (branch_weight2 l) = (branch_length r) * (branch_weight2 r)
      then (branch_balanced l) && (branch_balanced r) 
    else false

type mobile'  = { left: branch'; right: branch' }
and  branch'  = Branch' of int * contents
and  contents = Weight' of int | Structure' of mobile'

let make_mobile' left right = {left; right}
let make_weight' l w = Branch' (l, Weight' w)
let make_structure' l m = Branch' (l, Structure' m)

let left_branch' {left; _} = left

let right_branch' {right; _} = right

let branch_length' (Branch' (l, _)) = l

let branch_structure' (Branch' (_, b)) = 
  match b with 
    | Weight' w -> `Weight w
    | Structure' s -> `Structure s

let rec branch_weight' b =
  match branch_structure' b with 
    | `Weight w -> w
    | `Structure m -> total_weight' m
  and total_weight' m = 
   (branch_weight' (left_branch' m)) + (branch_weight' (right_branch' m))

let rec is_balanced' m = 
  let branch_balanced' b =  
    match branch_structure' b with 
      | `Weight _ -> true
      | `Structure m -> is_balanced' m
  in let l = left_branch' m in
  let r = right_branch' m in
    if (branch_length' l) * (branch_weight' l) = (branch_length' r) * (branch_weight' r)
      then (branch_balanced' l) && (branch_balanced' r) 
    else false

(* Part B.2 *)
type tree = Tree of elem list
and elem =
  | Num of int
  | Sub of tree

let rec square_tree (Tree l) = 
  let rec square = function
    | [] -> []
    | Sub h :: t -> Sub (square_tree h) :: (square t)
    | Num h :: t -> Num (h * h) :: (square t)
in Tree (square l)

let rec square_tree' (Tree l) = 
  let square' = function
    | Sub h -> Sub (square_tree' h)
    | Num h -> Num (h * h)
in Tree (List.map square' l)

(* Part B.3 *)
let rec tree_map f (Tree l)  =
  let helper = function
    | Sub h -> Sub (tree_map f h)
    | Num h -> Num (f h)
in Tree (List.map helper l)
  
let square_tree'' tree = tree_map (fun n -> n * n) tree

(* Part C.1 *)
type expr =
  | Int of int           (* constant *)
  | Var of string        (* variable *)
  | Add of expr * expr   (* expr1 + expr2 *)
  | Mul of expr * expr   (* expr1 * expr2 *)
  | Pow of expr * int    (* expr^n *)

let rec simplify expr =
  let e = simplify1 expr in 
    if expr = e
      then expr
      else simplify e
  and simplify1 = function 
    | Int a -> Int a 
    | Var a -> Var a
    | Add (Int a, Int b) -> Int(a + b)
    | Mul (Int a, Int b) -> Int(a * b)
    | Pow (Int a, b) -> Int(pow a b)
    | Add (Int 0, b) -> b
    | Add (a, Int 0) -> a
    | Mul (Int 0, _) -> Int(0)
    | Mul (_, Int 0) -> Int(0)
    | Mul (Int 1, b) -> b
    | Mul (a, Int 1) -> a 
    | Pow (_, 0) -> Int(1)
    | Pow (a, 1) -> a
    | Add (a, b) -> Add (simplify a, simplify b)
    | Mul (a, b) -> Mul (simplify a, simplify b)
    | Pow (a, b) -> Pow (simplify a, b)
  
(* Part C.2 *)

let rec derivative var expr =
  let e = simplify expr in
  let d = deriv var e in
    simplify d
  and deriv var = function
    | Int _ -> Int(0)
    | Var a when a = var -> Int(1)
    | Var _ -> Int(0)
    | Add (a, b) -> Add (deriv var a, deriv var b)
    | Mul (a, b) -> Add (Mul (deriv var a, b), Mul (a, deriv var b))
    | Pow (a, b) -> Mul ( Mul (Int b, Pow (a, b - 1)), deriv var a)