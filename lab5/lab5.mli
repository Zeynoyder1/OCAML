(* A *)

val fibonacci : int -> int
val fibonacci2 : int -> int
val selection_sort : 'a array -> unit

(* B *)

val meters_per_foot : float

val get_meters :
  [< `Foot of float | `Inch of float | `Meter of float ] -> float

val length_add :
  [< `Foot of float | `Inch of float | `Meter of float ] ->
  [< `Foot of float | `Inch of float | `Meter of float ] ->
  [> `Meter of float ]

val grams_per_slug : float

val get_grams :
  [< `Gram of float | `Kilo of float | `Slug of float ] -> float

val mass_add :
  [< `Gram of float | `Kilo of float | `Slug of float ] ->
  [< `Gram of float | `Kilo of float | `Slug of float ] ->
  [> `Gram of float ]

val get_seconds :
  [< `Day of float | `Hour of float | `Minute of float | `Second of float ] ->
  float

val time_add :
  [< `Day of float | `Hour of float | `Minute of float | `Second of float ] ->
  [< `Day of float | `Hour of float | `Minute of float | `Second of float ] ->
  [> `Second of float ]

val unit_add :
  [> `Length of [< `Foot of float | `Inch of float | `Meter of float ]
   | `Mass of [< `Gram of float | `Kilo of float | `Slug of float ]
   | `Time of
       [< `Day of float
        | `Hour of float
        | `Minute of float
        | `Second of float ] ] ->
  [> `Length of [< `Foot of float | `Inch of float | `Meter of float ]
   | `Mass of [< `Gram of float | `Kilo of float | `Slug of float ]
   | `Time of
       [< `Day of float
        | `Hour of float
        | `Minute of float
        | `Second of float ] ] ->
  [> `Length of [> `Meter of float ]
   | `Mass of [> `Gram of float ]
   | `Time of [> `Second of float ] ]

(* C *)

module type STACK =
  sig
    type 'a t
    val make : unit -> 'a t
    val push : 'a -> 'a t -> 'a t
    val pop : 'a t -> ('a * 'a t) option
  end

module Fstack : STACK
module Istack : STACK

type expr =
  | Int of int
  | Var of string
  | Add of expr * expr
  | Mul of expr * expr
  | Pow of expr * int

type inst =
  | Push_int of int
  | Push_var of string
  | Op_add
  | Op_mul
  | Op_pow

module MakeCompiler :
  (S : STACK) ->
    sig val to_list : 'a S.t -> 'a list val compile : expr -> inst list end

module Fcompiler :
  sig val to_list : 'a Fstack.t -> 'a list val compile : expr -> inst list end

module Icompiler :
  sig val to_list : 'a Istack.t -> 'a list val compile : expr -> inst list end

(* D *)

val sum : int list -> int

val factorial_y_2 : int -> int
