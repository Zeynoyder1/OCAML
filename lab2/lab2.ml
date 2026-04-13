open Num
let ni = num_of_int

(* Part A.1 *)
(*
The time and space complexity are both O(log n) because the
input n is divided by 2 at each recursive step. So, 
the number of steps needed to reach the base case (1) grows 
logarithmically with n. And each recursive call adds one frame 
to the call stack, so the space complexity is also O(log n).

*)

(* Part A.2 *)
(*
   The space complexity for this function will be O(n). 
   This is because we will evaluate for each fib n, we 
   will first evaluate fib (n - 1) and then, once that has 
   executed, evaluate fib (n - 2). This means that at any
   given time we will only need at most space for fib (n), 
   which means the function has O(n) space complexity. 
   This is different from time complexity because time 
   complexity focuses on finding out how computational time
   will change based on the size of the input, while space 
   complexity focuses on finding out how much more space
   will be needed with a change in the input size.
*)

(* Part A.3 *)
(*
    1. sine 12.15
        p (sine 4.05)
          p (sine 1.34999999999999987) is about p (sine 1.35) 
            p (sine 0.449999999999999956) is about p (sine 0.45)
              p (sine 0.15)
                p (sine 0.0499999999999999958) is about p (sine 0.05)
      p will be applied 5 times.
   2. The space and time complexity of the sine function are both 
      O(log(a)). This is because the number of iterations n is dependent 
      on the equation a/(3^n) < 0.1, which is equal to 3^n > 10a or 
      n > log_3(10a). This means that the time complexity is O(log(a)). 
      We also know that the pending number of operations is equal to 
      the total number of operations, so the space complexity is also
      O(log(a)).
*)

(* Part A.4.a *)
let rec fast_expt b n =
  let is_even m = m mod 2 = 0 in
  let square m = m * m in
    match n with
      | 0 -> 1
      | _ when is_even n -> square (fast_expt b (n / 2))
      | _ -> b * fast_expt b (n - 1)

(* Part A.4.b *)
let ifast_expt b n =
  let is_even n = n mod 2 = 0 in
  let square n = n * n in
  let rec iter b n a = 
    match n with
      | 0 -> a
      | _ when is_even n -> iter (square b) (n / 2) a 
      | _ -> iter b (n - 1) (a * b)
  in iter b n 1

  (* Part A.5 *)
let rec fast_mult b n =
  let is_even n = n mod 2 = 0 in
  let double n = n + n in
  let halve n = n / 2 in
    match n with
      | 0 -> 0
      | _ when is_even n -> double (fast_mult b (halve n))
      | _ -> b + fast_mult b (n - 1)

(* Part A.6 *)
let ifast_mult b n =
  let is_even m = m mod 2 = 0 in
  let double m = m + m in
  let halve m = m / 2 in
  let rec iter b n a = 
    match n with
      | 0 -> a
      | _ when is_even n -> iter (double b) (halve n) a 
      | _ -> iter b (n - 1) (a + b)
  in iter b n 0

  (* Part A.7 *)
(*
  The space and time complexity of the foo function are O(log(n)) and 
  O(n) respectively. This is because the number of iterations n is dependent 
  on the equation n/(2^x) < 1, which is equal to 2^x > n or x > log_2(n). 
  Because the space complexity is dependent on this or the depth of the call,
  we know that the space complexity is O(log(n)). We also know that the recursive 
  call is made twice for each iteration, which means that the total time for all
  of the operations is resembles 2^(pending operations), so the time complexity is 
  O(2^log(n)) or O(n).
*)

(* Part A.8 *)
(*
  1. This process is linear recursive because for every iteration of the 
     function last_two, there is one recursive call made (this function is 
     recursively called (n + 1) times). Since we know that the number of 
     remaining operations is proportional to n, we know that there is a 
     linear space requirement, which indicates this is a recursive and not 
     iterative processes.
  2. The time complexity for this function will be O(n) because we will call 
     the last_two function n times (once for every number from 1 to n), and each 
     of these calls takes constant time. We also know that the pending number of 
     operations is equal to the total number of operations, so the space complexity 
     is also O(n).
*)

(* Part B.1 *)
(*
  a. (fun x y -> x * (2 + y)) 20 (2 * 4)
  b. (fun a b c -> b *. b -. 4.0 *. a *. c) 1.0 20.0 3.0
  c. (fun x -> (fun y -> (fun z -> x * y * z) 3) 2) 1 
  d. (fun x -> (fun x -> (fun x -> x * x * x) 3) 2) 1
*)

(* Part B.2 *)
(*
  let x = 2 * 10
  and y = 3 + 4
  in 
    let y = 14 in
    let z = 22 in
      x * y * z

  Desugar this into: 
  (fun x y -> let y = 14 in let z = 22 in x * y * z) (2 * 10) (3 + 4)

  Desugar this into: 
  (fun x y (fun y -> let z = 22 in x * y * z) 14)  (2 * 10) (3 + 4)

  Desugar this into: 
  (fun x y (fun y -> (fun z -> x * y * z) 22) 14)  (2 * 10) (3 + 4)

  Evaluate (fun x y (fun y -> (fun z -> x * y * z) 22) 14)  (2 * 10) (3 + 4)
  evaluate (2 * 10) -> 20
  evaluate (3 + 4) -> 7
  evaluate fun x y (fun y -> (fun z -> x * y * z) 22) 14
    evaluate 14 -> 14
    evaluate fun y -> (fun z -> x * y * z) 22
      evaluate 22 -> 22
      evaluate fun z -> x * y * z
      apply (fun z -> x * y * z) to 22
      substitute 22 for z in (x * y * z) -> (x * y * 22)
      evaluate (x * y * 22) -> (x * y * 22)
    apply (fun y -> (x * y * 22)) to 14
    substitute 14 for y in (x * y * 22) -> (x * 14 * 22)
    evaluate (x * 14 * 22) -> (x * 14 * 22)
  apply (fun x y -> (x * 14 * 22)) to 20, 7
  substitute 20 for x, 7 for y in (fun x y -> (x * 14 * 22)) -> (20 * 14 * 22)
  evaluate (20 * 14 * 22) -> (20 * 14 * 22)
  evaluate (20 * 14 * 22) -> 6160
  result: 6160
*)

(* Part B.3 *)
(*
  let x = 10 
  and y = x * 2
  and z = y + 3
  in x + y + z

  Desugar this into: 
  (fun x y z -> x + y + z) 10 (x * 2) (y + 3)

  Evaluate (fun x y z -> x + y + z) 10 (x * 2) (y + 3)
  evaluate 10 -> 10
  evaluate (x * 2) -> x has not been bound to a value when this is evaluated, 
                      which will cause an error

It uses applicative-order evaluation here. It evaluates the arguments (10, x * 2, and y + 3) 
before applying the function. x * 2 and y + 3 causes an “unbound value” error because x and y 
are not bounded to a value yet.

  One way to fix this code:

  let x = 10 in
  let y = x * 2 in
  let z = y + 3 in
    x + y + z

*)

(* Part C.1 *)
let rec foldn op init =
  fun n ->
    if n = 0 then
      init
    else
      op n ((foldn op init) (n - 1))

let isum term a next b =
  let rec iter a result =
    if a >/ b
       then result
       else iter (next a) (result +/ (term a))
  in
    iter a (ni 0)

(* Part C.2 *)
let rec product_rec term a next b = 
  if a >/ b then ni 1
  else term a */ (product_rec term (next a) next b)

let product_iter term a next b =
  let rec iter a result =
    if a >/ b
       then result
       else iter (next a) (result */ (term a))
  in
    iter a (ni 1)

let factorial_rec n = 
  product_rec (fun x -> x) (ni 1) (fun x -> x +/ (ni 1)) n

let factorial_iter n = 
  product_iter (fun x -> x) (ni 1) (fun x -> x +/ (ni 1)) n

(* pi = 4 * ((2/3 * 4/5 * 6/7 ... * n/(n+1)) * (4/3 * 6/5 * ... * (n+2)/(n+1)) *)

let pi_product n =
  let term k =
    let two_k = (ni 2) */ k in
    (two_k // (two_k -/ (ni 1))) */ (two_k // (two_k +/ (ni 1)))
  in
  (ni 2) */ (product_iter term (ni 1) (fun k -> k +/ (ni 1)) n)

let pi_approx = 
  float_of_num (pi_product (ni 1000))

(* Part C.3 *)
let rec accumulate_rec combiner null_value term a next b = 
  if a >/ b
     then null_value
     else combiner (term a) (accumulate_rec combiner null_value term (next a) next b)

let accumulate_iter combiner null_value term a next b = 
  let rec iter a result =
    if a >/ b
       then result
       else iter (next a) (combiner result (term a))
  in
    iter a null_value

let sum term a next b = 
  accumulate_iter (+/) (ni 0) term a next b

let product term a next b = 
  accumulate_iter ( */ ) (ni 1) term a next b

(* Part C.4 *)
let compose f g = 
  fun x -> f (g x)

(* Part C.5 *)
let rec repeated f n = 
  if n = 0 
    then (fun x -> x)
    else compose f (repeated f (n - 1))

(* Part C.6 *)
let smooth dx f = 
  fun x -> ((f (x -. dx)) +. (f x) +. (f (x +. dx))) /. 3.0

let nsmoothed dx f n = 
  (repeated (smooth dx) n) f

(* Part D.1 *)
let is_prime n = 
  if n < 2 
    then false
  else 
    let rec iter a =
      match a with
        | _ when a * a > n -> true
        | _ when n mod a = 0 -> false
        | _ -> iter (a + 1)
    in
      iter 2

let smallest_prime_factor n = 
  match n with 
    | _ when n < 2 -> invalid_arg "number too small"
    | _ when is_prime n = true -> invalid_arg "input should not be prime"
    | _ -> let rec iter a =
             match a with 
               | _ when is_prime a && n mod a = 0 -> a
               | _ -> iter (a + 1)
           in
             iter 2
