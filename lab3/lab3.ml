(* Part A.1 *)
let rec range m n =
  if m > n then
    []
  else
    m :: range (m + 1) n

let irange m n =
  let rec helper curr =
    if curr > n then []
    else curr :: helper (curr + 1)
  in
  helper m

(* Part A.2 *)
let rec last_sublist = function
  | [] -> invalid_arg "last_sublist: empty list"
  | [n] -> [n]
  | h :: t -> last_sublist t

(* Part A.3 *)
let reverse list = 
  let rec iter list revs = 
    match list with
      | [] -> revs
      | h :: t -> iter t (h :: revs)
  in iter list []

(* Part A.4 *)
let rec square_list = function
  | [] -> []
  | h :: t -> (h * h) :: (square_list t)

let square_list2 items = List.map (fun x -> x * x) items

(* Part A.5 *)
(*
  The first square_list function that Louis Reasoner writes
  fails because for each iteration of the iter function, the 
  squared value of the desired element of the list is appended 
  to the front of the result list. This means that the square
  of the last element of the array will be added to the front 
  of the returned array. The returned list is why the produced
  answer list is in reverse order.

  When Louis tries to fix his bug, the new function does not 
  work either. This is because the '::' operator requires a 
  single element to be the first argument before the operator 
  and a list to be the second argument after the operator.

  let square_list items =
    let rec iter things answer =
      match things with
        | [] -> answer
        | h :: t -> iter t (answer @ [h * h])
    in iter items []

  The resulting function would not be more efficient because
  the '@' operator is much less time efficient than the '::' 
  operator. The '@' operator has a time complexity of O(n) 
  while the '::' operator has a time complexity of O(1).
*)

(* Part A.6 *)
let rec count_negative_numbers list = 
  match list with
    | [] -> 0
    | h :: t -> count_negative_numbers t + if h < 0 then 1 else 0

(* Part A.7 *)
let rec power_of_two_list n = 
  let rec two_pow n = 
    match n with 
      | 0 -> 1
      | _ -> 2 * two_pow (n - 1) 
  in let rec iter n powers = 
    match n with 
      | 0 -> powers
      | _ -> iter (n - 1) (two_pow (n - 1) :: powers)
    in iter n []

(* Part A.8 *)
let rec prefix_sum list = 
  let rec iter list sum = 
    match list with 
      | [] -> list
      | h :: t -> (h + sum) :: (iter t (h + sum))
    in iter list 0

(* Part A.9 *)
let deep_reverse list = 
  let rec iter list revs = 
    match list with
      | [] -> revs
      | h :: t -> iter t ((reverse h) :: revs)
  in iter list []

(* Part A.10 *)
type 'a nested_list =
  | Value of 'a
  | List of 'a nested_list list

let rec deep_reverse_nested list = 
  match list with 
    | Value list -> Value list
    | List list -> let rec iter ls revs = 
                    match ls with
                      | [] -> revs
                      | h :: t -> iter t ((deep_reverse_nested h) :: revs)
                    in List (iter list [])

(* Part B.1 *)
let rec filter predicate sequence =
  match sequence with
    | [] -> []
    | h :: t when predicate h -> h :: filter predicate t
    | _ :: t -> filter predicate t
    
let rec quicksort cmp list = 
  match list with
    | [] -> []
    | h :: t -> (quicksort cmp (List.filter (fun x -> not (cmp h x)) t)) @ [h] @ 
                (quicksort cmp (List.filter (fun x -> cmp h x) t))

(* Part B.2 *)
(*
  The quicksort function is an example of generative recursion and not 
  structural recursion because the recursive call is not simply made on 
  a subset of the original data. Instead, the recursive call is made on 
  data that had to be computed by the original data (the filtered lists).
*)

(* Part B.3 *)
(*
  The original mergesort function works the following way: 
    1. It first checks if the list has a length of 0 or 1. If this is 
       the case it returns the list itself because the list is sorted.
    2. Otherwise, the function splits the list into an odd half (which 
       is the first element and every other element after it) and an even
       half (which is the second element and every other element after it),
       runs the mergesort algorithm on these two parts, and then combines 
       the two lists in the correct order using the merge_in_order function.
  Ben's version of the mergesort function with only 1 base case instead 
  of two would not work. If a list of length 1 is ever passed into
  his mergesort function, without the additional base case, just the one 
  element would be put into the odd half list. Then, the merge sort would be
  run on this odd half array again, which will again try to split this new 
  array still with a size of 1 into an odd half and even half, resulting in 
  the one element being put in the odd half array again and running the mergesort 
  on this new odd half array. As seen, this pattern will continue forever, so 
  without the base case for lists of length 1, Ben will run into infinite 
  recursion.
*)

(* Part B.4 *)
let rec insert_in_order cmp new_result a_list =
  match a_list with
    | [] -> [new_result]
    | h :: t when cmp new_result h -> new_result :: a_list
    | h :: t ->  h :: insert_in_order cmp new_result t

let rec insertion_sort cmp a_list=
  match a_list with
    | [] -> []
    | h :: t -> insert_in_order cmp h (insertion_sort cmp t)
(*
  This function represents structural recursion because the recursive call is 
  made on the tail of the function for every iteration. The insert_in_order 
  function is the last operation and is called afterwards (tail order recursion).
*)

(* Part C.1 *)
let rec subsets = function
  | [] -> [[]]
  | h :: t -> let rest = subsets t in
      rest @ (List.map (fun x -> h :: x) rest)
(*
  This function works by essentially recursively iterating through every 
  element of a list. The first element added is an empty list. Then, for 
  each element encountered after, the set is duplicated to include every
  subset that was already in subsets with the new element appended at the
  front.
  For Example:
    - [] -> []
    - [3] -> [] and [3]]
    - [2; 3] -> [] [3] and [2] [2; 3]
    - [1; 2; 3] -> [] [3] [2] [2; 3] and [1] [1; 3] [1; 2] [1; 2; 3]
*)

(* Part C.2 *)
let rec accumulate op initial sequence =
  match sequence with
    | [] -> initial
    | h :: t -> op h (accumulate op initial t)

let map p sequence =
  accumulate (fun x r -> (p x) :: r) [] sequence

let append seq1 seq2 =
  accumulate (fun x r -> x :: r) seq2 seq1

let length sequence =
  accumulate (fun x r -> 1 + r) 0 sequence

(* Part C.3 *)
let rec accumulate_n op init seqs =
  match seqs with
    | [] -> failwith "empty list"
    | [] :: _ -> []   (* assume all sequences are empty *)
    | h :: t -> accumulate op init (map List.hd seqs) :: accumulate_n op init (map List.tl seqs)
            (*  accumulate op init (List.hd h :: (map List.hd t)) :: accumulate_n op init (List.tl h :: (map List.tl t)) *)

(* Part C.4 *)
let rec map2 f x y =
  match (x, y) with
    | ([], []) -> []
    | ([], _) -> failwith "unequal lists"
    | (_, []) -> failwith "unequal lists"
    | (h1 :: t1, h2 :: t2) -> (f h1 h2) :: (map2 f t1 t2)

let dot_product v w = accumulate (+) 0 (map2 ( * ) v w)

let matrix_times_vector m v = 
  map (fun x -> dot_product v x) m

let transpose mat = 
  accumulate_n (fun x r -> x :: r) [] mat

let matrix_times_matrix m n =
  let cols = transpose n in
     map (matrix_times_vector cols) m
