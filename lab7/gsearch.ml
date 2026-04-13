(* gsearch.ml: generic searching over a domain *)

module type Storage =
  sig
    type 'a t
    exception Empty

    val create : unit -> 'a t
    val push : 'a -> 'a t -> unit
    val pop : 'a t -> 'a
    val is_empty : 'a t -> bool
  end

module type Domain =
  sig
    type t
    val show : t -> string
    val is_solved : t -> bool
    val compare : t -> t -> int
    val next : t -> t list
  end

module Search (S : Storage) (D : Domain) =
  struct
    module DS = Set.Make(D)

    let search init = 
      let storage = S.create () in
      let history = [init] in 
        S.push history storage;
      let visited_boards = DS.empty in
      let rec iter visited = 
        if S.is_empty storage
          then raise Not_found
        else 
          let check_history = S.pop storage in
          let most_recent_board = List.hd check_history in
          if DS.mem most_recent_board visited
            then iter visited
          else 
            if D.is_solved most_recent_board 
              then check_history
            else 
              let add_recent_board = DS.add most_recent_board visited in
              begin
                List.iter (fun hd -> S.push (hd :: check_history) storage) (D.next most_recent_board);
                iter add_recent_board
              end
      in iter visited_boards

    let show_history hist =
      (String.concat "\n----\n\n" (List.map D.show (List.rev hist))) ^ "\n"
  end

