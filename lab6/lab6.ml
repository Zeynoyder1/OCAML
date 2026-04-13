(* Part A.1 *)
(*
  FRAME 0 (initial environment)
    parent: none
    bindings:
      - : [primitive function -]
      * : [primitive function *]

  FUNCTION 0 (fun n -> let rec iter m r = ...)
    env: FRAME 0
    param: n
    body: let rec iter m r = ...
  
  FRAME 1 (let factorial = FUNCTION 0 in factorial 3)
    parent: FRAME 0
    bindings:
      factorial : FUNCTION 0

  FRAME 2  (FUNCTION 0 applied to 3)
    parent: FRAME 0
    bindings:
      n : 3
  
  FRAME 3 (let rec iter = FUNCTION 1 in iter n 1)
    parent: FRAME 2
    bindings:
      iter: FUNCTION 1
  
  FUNCTION 1 (fun m r -> if m = 0 ...)
    env = FRAME 3
    param: m r
    body: if m = 0...

  FRAME 4  (FUNCTION 1 applied to 3, 1)
    parent: FRAME 3
    bindings:
      m : 3
      r : 1
  
  FRAME 5  (FUNCTION 1 applied to 2, 3)
    parent: FRAME 3
    bindings:
      m : 2
      r : 3

  FRAME 6  (FUNCTION 1 applied to 1, 6)
    parent: FRAME 3
    bindings:
      m : 1
      r : 6
  
  FRAME 7  (FUNCTION 1 applied to 0, 6)
    parent: FRAME 3
    bindings:
      m : 0
      r : 6
*)

(* Part A.2 *)
let factorial =
  let f = ref (fun _ -> 0) in
  f := (fun n ->
    if n = 0 then 1
    else n * (!f (n - 1))
  );
  !f

(* Part B *)
module type PRIORITY_QUEUE =
  sig
    exception Empty

    type elem      (* Abstract type of elements of queue. *)
    type t         (* Abstract type of queue. *)

    val empty      : t                (* The empty queue.         *)
    val is_empty   : t -> bool        (* Check if queue is empty. *)
    val insert     : t -> elem -> t   (* Insert item into queue.  *)
    val find_min   : t -> elem        (* Return minimum element.  *)
    val delete_min : t -> t           (* Delete minimum element.  *)
    val from_list  : elem list -> t   (* Convert list to queue.   *)
  end

(* Part B.1 *)
module PriorityQueue : (PRIORITY_QUEUE with type elem = int) =
  struct
    exception Empty

    type elem = int

    (*
     * Data type: either
     * -- a Leaf, or
     * -- a Node of (rank, item, left heap, right heap).
     *)
    type t = Leaf | Node of int * elem * t * t

    let empty = Leaf
    let is_empty pq = (pq = Leaf)
    let rank pq = 
      match pq with
        | Leaf -> 0
        | Node (r, _, _, _) -> r 
    let new_heap min_elem pq1 pq2 = 
      let rank1 = rank pq1 in 
      let rank2 = rank pq2 in
      if rank1 < rank2 then Node (rank1 + 1, min_elem, pq2, pq1)
      else Node (rank2 + 1, min_elem, pq1, pq2)
    let rec merge pq1 pq2 = 
      match (pq1, pq2) with 
        | (Leaf, _) -> pq2
        | (_, Leaf) -> pq1
        | (Node (_, elem1, l1, r1), Node (_, elem2, l2, r2)) ->
            if elem1 < elem2 then new_heap elem1 l1 (merge r1 pq2)
            else new_heap elem2 l2 (merge r2 pq1)
    let insert pq elem = 
      merge pq (Node(1, elem, Leaf, Leaf))
    let find_min pq = 
      match pq with
        | Leaf -> raise Empty
        | Node (_, elem, _, _) -> elem
    let delete_min pq = 
      match pq with
        | Leaf -> raise Empty
        | Node (_, _, l, r) -> merge l r
    let rec from_list ls = 
      match ls with 
        | [] -> Leaf
        | h :: t -> insert (from_list t) h
  end

let heap_sort ls = 
  let rec iter pq ordered = 
    if PriorityQueue.is_empty pq then List.rev ordered
    else 
      let min_elem = PriorityQueue.find_min pq in
      iter (PriorityQueue.delete_min pq) (min_elem :: ordered)
   in iter (PriorityQueue.from_list ls) []

(* Part B.2 *)
(* Signature for ordered objects. *)
module type ORDERED_TYPE =
  sig
    type t
    val compare : t -> t -> int
  end

module MakePriorityQueue (Elt : ORDERED_TYPE)
  : (PRIORITY_QUEUE with type elem = Elt.t) =
  struct
    exception Empty
    type elem = Elt.t
    type t = Leaf | Node of int * elem * t * t

    let empty = Leaf
    let is_empty pq = (pq = Leaf)
    let rank pq = 
      match pq with
        | Leaf -> 0
        | Node (r, _, _, _) -> r 
    let new_heap min_elem pq1 pq2 = 
      let rank1 = rank pq1 in 
      let rank2 = rank pq2 in
      if rank1 < rank2 then Node (rank1 + 1, min_elem, pq2, pq1)
      else Node (rank2 + 1, min_elem, pq1, pq2)
    let rec merge pq1 pq2 = 
      match (pq1, pq2) with 
        | (Leaf, _) -> pq2
        | (_, Leaf) -> pq1
        | (Node (_, elem1, l1, r1), Node (_, elem2, l2, r2)) ->
            if Elt.compare elem1 elem2 < 0 then new_heap elem1 l1 (merge r1 pq2)
            else new_heap elem2 l2 (merge r2 pq1)
    let insert pq elem = 
      merge pq (Node(1, elem, Leaf, Leaf))
    let find_min pq = 
      match pq with
        | Leaf -> raise Empty
        | Node (_, elem, _, _) -> elem
    let delete_min pq = 
      match pq with
        | Leaf -> raise Empty
        | Node (_, _, l, r) -> merge l r
    let rec from_list ls = 
      match ls with 
        | [] -> Leaf
        | h :: t -> insert (from_list t) h
  end

module OrderedString =
  struct
    type t = string
    let compare x y =
      if x = y then 0 else if x < y then -1 else 1
  end

module StringPQ = MakePriorityQueue(OrderedString)

let heap_sort_2 ls = 
  let rec iter pq ordered = 
    if StringPQ.is_empty pq then List.rev ordered
    else 
      let min_elem = StringPQ.find_min pq in
      iter (StringPQ.delete_min pq) (min_elem :: ordered)
   in iter (StringPQ.from_list ls) []

(* Part C.1 *)
type 'a contents = 
  | Eval of 'a
  | Uneval of (unit -> 'a)

type 'a my_lazy_t = 'a contents ref

let make_lazy e = ref (Uneval e)
let force lz = 
  match !lz with
  | Eval a -> a
  | Uneval a -> 
    let res = a () in
    lz := Eval res;
    res
