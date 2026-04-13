(* Part A.0 *)
let rec sum_squares_to n = 
  if n = 0 then 0
  else n * n + sum_squares_to(n-1)
;;

(* Part A.1 *)
(*
1) 10
- : int = 10
2) 10.
- : float = 10.
3) 5 + 3 + 4
- : int = 12
4) 3.2 + 4.2
Error: The constant 3.2 has type float but an expression was expected of type
         int
5) 3 +. 4
Error: The constant 3 has type int but an expression was expected of type float
Hint: Did you mean 3.?
6) 3 + 4.2
Error: The constant 4.2 has type float but an expression was expected of type
         int
7) 3 +. 4.2
Error: The constant 3 has type int but an expression was expected of type float
Hint: Did you mean 3.?
8) 3.0 +. 4.2
- : float = 7.2
9) 9 - 3 - 1
- : int = 5
10) 9 - (3 - 1)
- : int = 7
11) let a = 3
val a : int = 3
12) let b = a + 1
val b : int = 4
13) a = b
- : bool = false
14) [1; 2; 3] = [1; 2; 3]
- : bool = true
15) [1; 2; 3] == [1; 2; 3]
- : bool = false
The single equal sign "=" compares the values of the two sides, while 
the double equal sign "==" compares the addresses of the objects of either side.
16) [(1, 2, 3)]
- : (int * int * int) list = [(1, 2, 3)]
17)[1, 2, 3]
- : (int * int * int) list = [(1, 2, 3)]
Because we used commas instead of semicolons, we end up with a list with one tuple 
instead of a list of three numbers due to OCaml adding implicit parentheses.
18) if b > a && b < a * b then b else a
- : int = 4
19) if b > a and b < a * b then b else a
Error: Syntax error
20) 2 + if b > a then b else a;;
- : int = 6
21) if b > a then b else a + 2
- : int = 4
Explain
22) (if b > a then b else a) + 2
- : int = 6
23)if b > a then b
Error: The value b has type int but an expression was expected of type 
       unit because it is in the result of a conditional with no else branch
If there is no else in a conditional, OCaml assumes the else branch to have a type unit,
and since all the types of a conditional have to match up, we get a type error.
*)

(* Part A.2 *)
let sum_of_squares_of_two_largest a b c =
  if a <= b && a <= c then b*b + c*c
  else if b <= a && b <= c then a*a + c*c
  else a*a + b*b
;;

(* Part A.3 *)
(*
If the second parameter passed in (b) is positive, then it is added to the first parameter (a);
otherwise, if b is not positive, then it is substracted from a. So, the function basically adds
the absolute value of b to a. 
*)

(* Part B.1 *)
(*
If applicative order is used the parameters passed in to the function test will be evaluated
before running the contents of the function. This means that "0" and "p()" will be evaluated.
"p()" will cause an infinite loop with the way that the function was defined, the output of 
applicative order will be infinite recursion. Normal order evalution means that only things
that need to be evaluate will be evaluated. When running "test", the value of "p ()" only
matters if the if statement is false and the then statement (y) is reached. However, since
x has the value 0, the if statement will be true and 0 will be outputted.
*)

(* Part B.2 *)
(*
If Alyssa attempts to use this to compute square roots, she will end up with infinite recursion.
This is because functions use applicative order, meaning that all their parameters will be
calculated before the function is called. This means that the "sqrt_iter" function will
infinitely call itself when ever its trying to evaluate the parameters for the new_if funtion.
However, the "if" is computed using normal order evaluatuon, so the conditional will be checked
and any other values will be calculated only if necessary (so the "sqrt_iter" function will not
  be called unless it needs to be). 
*)

(* Part B.3.1 *)
(* 
  Recursive processes requires space that is also linear in size of input, while iterative 
  processes requires constant space. Essentially iterative processes can reuse a stack frame 
  which is a "tail call". The "add_a" function is a recursive process because as it continues 
  through the code it needs the results of its recursive calls to continue evaluating and as 
  it is waiting its storage space is going linearly. The "add_b" function is a iterative process 
  because there are no pending operations, so the storage is a constant space. 
*)

(* Part B.3.2 *)
(*
let rec add_a a b =
  if a = 0
     then b
     else inc (add_a (dec a) b)

Desugar this to:

let rec add_a =
  fun a b ->
    if a = 0
       then b
       else inc (add_a (dec a) b)

Bind the name "add_a" to the value:

  fun a b ->
    if a = 0
       then b
       else inc (add_a (dec a) b)

Evaluate (add_a 2 5)
  evaluate 2 -> 2
  evaluate 5 -> 5
  evaluate add_a -> fun a b
  apply (fun a b -> if ...) to 2, 5
  substitute 2 for a, 5 for b in (if ...)
    -> if 2 = 0 then 5 else inc (add_a (dec 2) 5)
  evaluate (if 2 = 0 then 5 else inc (add_a (dec 2) 5))
    if is a special form, so evaluate the first operand:
      evaluate (2 = 0)
        evaluate 2 -> 2
        evaluate 0 -> 0
        evaluate = -> =
        apply = to 2, 0 -> false
    first argument of if is false, so evaluate the third operand:
      evaluate (inc (add_a (dec 2) 5))
        evaluate (add_a (dec 2) 5)
          evaluate (dec 2)
            evaluate 2 -> 2
            evaluate dec -> dec
            apply dec to 2 -> 1
          evaluate 5 -> 5
          evaluate add_a -> fun a b
          apply (fun a b -> if ...) to 1, 5
          substitute 1 for a, 5 for b in (if ...)
            -> if 1 = 0 then 5 else inc (add_a (dec 1) 5))
          evaluate (if 1 = 0 then 5 else inc (add_a (dec 1) 5))
            if is a special form, so evaluate the first operand:
              evaluate (1 = 0)
                evaluate 1 -> 1
                evaluate 0 -> 0
                evaluate = -> =
                apply = to 1, 0 -> false
            first argument of if is false, so evaluate the third operand:
              evaluate (inc (add_a (dec 1) 5))
                evaluate (add_a (dec 1) 5)
                  evaluate (dec 1)
                    evaluate 1 -> 1
                    evaluate dec -> dec
                    apply dec to 1 -> 0
                  evaluate 5 -> 5
                  evaluate add_a -> fun a b
                  apply (fun a b -> if ...) to 0, 5
                  substitute 0 for a, 5 for b in (if ...)
                    -> if 0 = 0 then 5 else inc (add_a (dec 0) 5))
                  evaluate (if 0 = 0 then 5 else inc (add_a (dec 0) 5))
                    if is a special form, so evaluate the first operand:
                      evaluate (0 = 0)
                        evaluate 0 -> 0
                        evaluate 0 -> 0
                        evaluate = -> =
                        apply = to 0, 0 -> true 
                    first argument of if is true, so evaluate the second operand:
                      evaluate 5 -> 5 
              evaluate inc -> inc
              apply inc to 5 -> 6
      evaluate inc -> inc
      apply inc to 6 -> 7
      result: 7
*)

(* Part B.3.3 *)
(*
let rec add_b a b =
  if a = 0
     then b
     else add_b (dec a) (inc b)

Desugar this to:

let rec add_b =
  fun a b ->
    if a = 0
       then b
       else add_b (dec a) (inc b)

Bind the name "add_b" to the value:

  fun a b ->
    if a = 0
       then b
       else add_b (dec a) (inc b)

Evaluate (add_b 2 5)
  >>>evaluate 2 -> 2
  >>>evaluate 5 -> 5
  >>>evaluate add_b -> fun a b
  apply (fun a b -> if ...) to 2, 5
  substitute 2 for a, 5 for b in (if ...)
    -> if 2 = 0 then 5 else add_b (dec 2) (inc 5)
  evaluate (if 2 = 0 then 5 else add_b (dec 2) (inc 5))
    if is a special form, so evaluate the first operand:
      evaluate (2 = 0)
        >>>evaluate 2 -> 2
        >>>evaluate 0 -> 0
        >>>evaluate = -> =
        apply = to 2, 0 -> false
    first argument of if is false, so evaluate the third operand:
      evaluate (add_b (dec 2) (inc 5))
        evaluate (dec 2)
          >>>evaluate 2 -> 2
          >>>evaluate dec -> dec
          apply dec to 2 -> 1
        evaluate (inc 5)
          >>>evaluate 5 -> 5
          >>>evaluate inc -> inc
          apply inc to 5 -> 6
        >>>evaluate add_b -> fun a b
        apply (fun a b -> if ...) to 1, 6
        substitute 1 for a, 6 for b in (if ...)
          -> if 1 = 0 then 6 else add_b (dec 1) (inc 6)
        evaluate (if 1 = 0 then 6 else add_b (dec 1) (inc 6))
          if is a special form, so evaluate the first operand:
            evaluate (1 = 0)
              >>>evaluate 1 -> 1
              >>>evaluate 0 -> 0
              >>>evaluate = -> =
              apply = to 1, 0 -> false
          first argument of if is false, so evaluate the third operand:
            evaluate (add_b (dec 1) (inc 6))
              evaluate (dec 1)
                >>>evaluate 1 -> 1
                >>>evaluate dec -> dec 
                apply dec to 1 -> 0
              evaluate (inc 6)
                >>>evaluate 6 -> 6
                >>>evaluate inc -> inc
                apply inc to 6 -> 7
              >>>evaluate add_b -> fun a b
              apply (fun a b -> if ...) to 0, 7
              substitute 0 for a, 7 for b in (if ...)
                -> if 0 = 0 then 7 else add_b (dec 0) (inc 7)
              evaluate (if 0 = 0 then 7 else add_b (dec 0) (inc 7))
                if is a special form, so evaluate the first operand:
                  evaluate (0 = 0)
                    >>>evaluate 0 -> 0
                    >>>evaluate 0 -> 0
                    >>>evaluate = -> =
                    apply = to 0, 0 -> true
                first argument of if is true, so evaluate the second operand:
                    >>>evaluate 7 -> 7
                    result: 7
*)

(* Part C.1 *)
let rec factorial n =
  if n = 0 then 1 else n * factorial (n - 1)

(* Part C.1.a *)
let e_term n = 
  1. /. float_of_int (factorial n)

(* Part C.1.b *)
let rec e_approximation n = 
  if n = 0 then (e_term(0))
  else (e_term n) +. (e_approximation(n - 1))

(* Part C.1.c *)
(*
  output of e_approximation 20: float = 2.71828182845904553
  output of exp 1.0           : float = 2.71828182845904509
*)

(* Part C.1.d *)
(*
  output of e_approximation 100: float = infinity
  As the number passed into the function gets larger and larger, the value of its
  factorial becomes extremely large and evaluates to 0 instead of its actual value 
  due to space complications. This means that 1./0. (which is infinity) is added to 
  the total, ending up with a final result of infinity.
*)

(* Part C.2 *)
let rec is_even n =
  if n = 0 then true
  else is_odd(n-1)
and is_odd n =
  if n = 0 then false
  else is_even(n-1)

(* Part C.3 *)
let rec f_rec n =
  if n < 3 then n
  else f_rec(n-1) + 2 * f_rec(n-2) + 3 * f_rec(n-3)

let rec helper n n1 n2 n3 curr =
  if curr = n then n3 + 2 * n2 + 3 * n1
  else helper n n2 n3 (n3 + 2 * n2 + 3 * n1) (curr + 1) 

let f_iter n = 
  if n < 3 then n
  else helper n 0 1 2 3

(* Part C.4 *)
let rec pascal_coefficient row index = 
  match (row, index) with
    | _ when index < 1 || row < 1 || index > row -> failwith "invalid arguments"
    | (1,1) -> 1
    | (_,1) -> 1
    | _ when index = row -> 1
    | _ -> pascal_coefficient (row -1) (index -1) + pascal_coefficient (row -1) index




