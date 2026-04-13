(* klotski.ml: core functionality of the Klotski game. *)

(* ---------------------------------------------------------------------- 
 * Types.
 * ---------------------------------------------------------------------- *)

type loc = int * int
type dir = Up | Down | Left | Right
type move = char * dir * int

module LocM =
  struct
    type t = loc
    let compare = Stdlib.compare
  end

module LocSet : Set.S with type elt = loc = Set.Make(LocM)

(* Sets of LocSets.  Used locally only. *)

module LocSetM =
  struct
    type t = LocSet.t
    let compare = LocSet.compare
  end

module LocSetSet = Set.Make(LocSetM)

module CharM =
  struct
    type t = char
    let compare = Stdlib.compare
  end

module CharMap : Map.S with type key = char = Map.Make(CharM)

type piece = LocSet.t
type t = { pieces : piece CharMap.t ; unoccupied : LocSet.t }

(* ---------------------------------------------------------------------- 
 * Functions.
 * ---------------------------------------------------------------------- *)

(* Create a board from a string. *)
let read s = 
  let rec iter p u r c =
    match () with
      | _ when r = 5 -> { pieces = p; unoccupied = u }
      | _ when c = 4 -> iter p u (r + 1) 0 
      | _ -> 
        let i = r * 4 + c in
        let ch = s.[i] in
          if ch = '.'  (* unoccupied location; add to unoccupied set *)
            then iter p (LocSet.add (r, c) u) r (c + 1)
            else  (* occupied; add to appropriate piece set *)
              try
                let cs  = CharMap.find ch p in     (* old piece set *)
                let cs' = LocSet.add (r, c) cs in  (* add new location *)
                let p'  = CharMap.add ch cs' p in  (* store back into map *)
                  iter p' u r (c + 1)
              with Not_found ->  (* new piece; create a new piece set *)
                let cs = LocSet.singleton (r, c) in
                let p' = CharMap.add ch cs p in
                  iter p' u r (c + 1)
  in
    if String.length s <> 20
      then failwith "read: invalid input string length"
      else iter CharMap.empty LocSet.empty 0 0

(* Convert the board to a string representation suitable for printing. *)
let show b = 
  let string_of_char_list = function
    | [a;b;c;d] -> Printf.sprintf "%c%c%c%c" a b c d
    | _ -> failwith "invalid char list"
  in
  let char_at board loc =
    let rec iter = function
      | [] -> raise Not_found
      | (c, locs) :: t -> 
        if LocSet.mem loc locs then c else iter t
    in
    if LocSet.mem loc board.unoccupied
      then '.'
      else iter (CharMap.bindings board.pieces)
  in
  (String.concat "\n"
     (List.map (fun r ->
        string_of_char_list
          (List.map (char_at b) 
            (List.map (fun c -> (r, c)) [0; 1; 2; 3])))
        [0; 1; 2; 3; 4])) ^ "\n"

let is_solved b = 
  let check_locs = fun _ l -> LocSet.equal l (LocSet.of_list [(3,1); (3,2); (4,1); (4,2)])
    in CharMap.exists check_locs b.pieces

let compare b1 b2 = 
  let comp = LocSet.compare b1.unoccupied b2.unoccupied
  in 
    if comp = 0
      then 
        let helper pieces = 
          let rec iter new_lss map = 
            match map with 
              | [] -> new_lss
              | (_, value) :: t -> iter (LocSetSet.add value new_lss) t
          in iter LocSetSet.empty pieces
        in LocSetSet.compare (helper (CharMap.bindings b1.pieces)) (helper (CharMap.bindings b2.pieces))
    else comp

let remove c ({ pieces = p; unoccupied = u } as b) = 
  if CharMap.mem c p 
    then 
        let new_unoccupied = LocSet.union u (CharMap.find c p)
        in {pieces = CharMap.remove c p; unoccupied = new_unoccupied}
  else b

let add (c, p) { pieces = ps; unoccupied = u } = 
  if not (CharMap.mem c ps) && LocSet.subset p u
    then Some {pieces = CharMap.add c p ps; unoccupied = LocSet.diff u p}
  else None

let make_move_helper c d b = 
  let apply_dir pos = 
    match d with 
      | Up -> LocSet.map (fun (r, c) -> (r - 1, c)) pos
      | Down -> LocSet.map (fun (r, c) -> (r + 1, c)) pos
      | Left -> LocSet.map (fun (r, c) -> (r, c - 1)) pos
      | Right -> LocSet.map (fun (r, c) -> (r, c + 1)) pos
  in 
    apply_dir (CharMap.find c b.pieces)

let make_move (c, d, i) b =
  if i < 1 || not (CharMap.mem c b.pieces)
    then None
  else 
    let rec iter (c', d', i') b' = 
      match i' with 
        | 0 -> Some b'
        | _ -> match add (c', make_move_helper c' d' b') (remove c' b') with
                | None -> None
                | Some board -> iter (c', d', i' - 1) board
    in iter (c, d, i) b

let next b =
  let get_piece_move c d =
    let rec iter c' d' i' = 
      match make_move (c', d', i') b with 
        | None -> []
        | Some board -> board :: iter c' d' (i' + 1)
    in iter c d 1
  in List.concat_map (fun (c, _) -> 
                         List.concat_map (fun d -> get_piece_move c d) [Up; Down; Left; Right]
                     ) 
                     (CharMap.bindings b.pieces)


(* Function to interactively test the "next" function. 
 * Useful for debugging. *)
let _test_next b =
  let bs = next b in
    begin
      print_string (show b ^ "\n");
      List.iter 
        (fun b -> print_string ("----\n\n" ^ show b ^ "\n"))
        bs
    end

