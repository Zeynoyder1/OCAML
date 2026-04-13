(* Part A.1 *)
let fibonacci n = 
  let step = ref 1 in
  let start = ref 0 in
  let ncopy = ref n in
    begin 
      while !ncopy > 0 do
        let curr = ref !start in
        start := !start + !step;
        step := !curr;
        ncopy := !ncopy - 1
      done;
      !start
    end

let fibonacci2 n = 
  let step = ref 1 in
  let start = ref 0 in
    begin 
      for _ = n downto 1 do
        let curr = ref !start in
        start := !start + !step;
        step := !curr;
      done;
      !start
    end

(* Part A.2 *)
let selection_sort arr =
  let len = Array.length arr in
  if len < 2 then
    ()
  else
    for i = 0 to len - 1 do
      let mini = ref i in
      for j = i + 1 to len - 1 do
        if arr.(j) < arr.(!mini) then 
          mini := j
      done;
      let temp = arr.(i) in
      arr.(i) <- arr.(!mini);
      arr.(!mini) <- temp
    done

(* Part B.1 *)
let meters_per_foot = 0.3048

let get_meters len =
  match len with
    | `Meter m -> m
    | `Foot f -> f *. meters_per_foot
    | `Inch i -> i *. meters_per_foot /. 12.

let length_add a b = `Meter (get_meters a +. get_meters b)

(* Part B.2 *)
let grams_per_slug = 14593.903203

let get_grams mass =
  match mass with
    | `Gram g -> g
    | `Kilo k -> k  *. 1000.
    | `Slug s -> s *. grams_per_slug

let mass_add a b = `Gram (get_grams a +. get_grams b)

let get_seconds time =
  match time with
    | `Second s -> s
    | `Minute m -> m *. 60.
    | `Hour h -> h *. 3600.
    | `Day d -> d *. 86400.

let time_add a b = `Second (get_seconds a +. get_seconds b)

(* Part B.3 *)
let unit_add a b =
  match (a, b) with
    | (`Length a, `Length b) -> `Length (length_add a b)
    | (`Mass a, `Mass b) -> `Mass (mass_add a b)
    | (`Time a, `Time b) -> `Time (time_add a b)
    | _ -> failwith "data values are not compatible"
(*
  We do not get into a combinatorial explosion when adding more unit classes, 
  as long as we create a corresponding unit addition function to perform the
  additiobn for those units. In the end, our last case "_" takes care of all
  other invalid combinations of units being added, so once we add a one line
  match statement for the new unit so that our unit_add can successfully handle
  another unit class.
*)

module type STACK =
  sig
    (* The type of stacks. *)
    type 'a t

    (* Create a new, empty stack. *)
    val make : unit -> 'a t

    (* Push a value to a stack, returning a new stack. *)
    val push : 'a -> 'a t -> 'a t

    (* Pop a value from a stack, returning either
       - the value popped, plus the remaining stack
       - None (to indicate that the stack was empty) *)
    val pop : 'a t -> ('a * 'a t) option
  end

type expr =
  | Int of int           (* constant *)
  | Var of string        (* variable *)
  | Add of expr * expr   (* expr1 + expr2 *)
  | Mul of expr * expr   (* expr1 * expr2 *)
  | Pow of expr * int    (* expr^n *)

type inst =
  | Push_int of int      (* push an integer onto a stack *)
  | Push_var of string   (* push the value of a variable onto a stack *)
  | Op_add               (* add the top two values on the stack *)
  | Op_mul               (* multiply the top two values on the stack *)
  | Op_pow               (* take the power of the top two stack values *)

(* Part C.1 *)
module Fstack : STACK =
  struct
    type 'a t = 'a list

    let make () = []

    let push v s = v :: s

    let pop s =
      match s with
      | [] -> None
      | zg :: o -> Some (zg, o)
  end

(* Part C.2 *)
module Istack : STACK =
  struct
    type 'a t = 'a list ref

    let make () = ref []

    let push v s =
      s := v :: !s;
      s

    let pop s =
      match !s with
      | [] -> None
      | zg :: o -> 
          s := o; 
          Some (zg, s)
  end

(* Part C.3 *)
module MakeCompiler (S : STACK) =
struct
  let to_list (s : 'a S.t) : 'a list =
    let rec helper acc stack =
      match S.pop stack with
      | None -> acc
      | Some (v, rest) -> helper (v :: acc) rest
    in
    helper [] s

(* Part C.4 *)
  let compile (e : expr) : inst list =
    let rec iter in_s out_s =
      match S.pop in_s with
      | None -> to_list out_s
      | Some (i, in_s') ->
          match i with
          | `Expr (Int n) -> iter in_s' (S.push (Push_int n) out_s)
          | `Expr (Var x) -> iter in_s' (S.push (Push_var x) out_s)
          | `Expr (Add (e1, e2)) ->
              let next_in = in_s' 
                |> S.push `Add 
                |> S.push (`Expr e1)  
                |> S.push (`Expr e2)  
              in
              iter next_in out_s
          | `Expr (Mul (e1, e2)) ->
              let next_in = in_s' 
                |> S.push `Mul 
                |> S.push (`Expr e1) 
                |> S.push (`Expr e2) in
              iter next_in out_s
          | `Expr (Pow (e1, n)) ->
              let next_in = in_s' 
                |> S.push `Pow 
                |> S.push (`Expr e1) 
                |> S.push (`Int n) in
              iter next_in out_s
          | `Add -> iter in_s' (S.push Op_add out_s)
          | `Mul -> iter in_s' (S.push Op_mul out_s)
          | `Pow -> iter in_s' (S.push Op_pow out_s)
          | `Int n -> iter in_s' (S.push (Push_int n) out_s)
    in
    let input_stack = S.push (`Expr e) (S.make ()) in
    let output_stack = S.make () in
    iter input_stack output_stack
end
module Fcompiler = MakeCompiler (Fstack)
module Icompiler = MakeCompiler (Istack)

(* Part D *)
let y =
  fun f ->
    (fun z -> z (`Roll z))
    (fun (`Roll w) -> f (fun x -> w (`Roll w) x))

(* D.1 *)
let sum : int list -> int =
  let almost_sum rec_sum =
    fun x ->
      match x with
      | [] -> 0
      | z :: g -> z + rec_sum g
  in
  y almost_sum

(* D.2 *)
let factorial_y_2 (n : int) : int =
  let almost_iter rec_iter =
    fun (n, r) ->
      if n = 0
      then r
      else rec_iter (n - 1, n * r)
  in
  let iter = y almost_iter in
  iter (n, 1)

  