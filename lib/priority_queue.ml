(* A minimal priority queue backed by an association list. Every operation
   is O(n) in the number of pending entries — nowhere near as fast as a
   binary heap, but simple and easy to get right by hand.

   A binary-heap version would turn Dijkstra/A* from O(|E| * |V|) into the
   textbook O(|E| * log|V|); left as a possible improvement. *)

type 'a t = (float * 'a) list ref

let create () : 'a t = ref []

(* Inserts (priority, item), or updates the priority if the item is
   already queued and the new priority is better. *)
let insert (priority : float) (item : 'a) (q : 'a t) : unit =
  match !q with
  | [] -> q := [ (priority, item) ]
  | _ ->
      if List.exists (fun (_, x) -> x = item) !q then
        let rec update = function
          | [] -> []
          | (p, x) :: rest when x = item -> (min p priority, x) :: rest
          | entry :: rest -> entry :: update rest
        in
        q := update !q
      else q := (priority, item) :: !q

(* Removes and returns the entry with the lowest priority.
   Raises Failure on an empty queue. *)
let extract_min (q : 'a t) : float * 'a =
  match !q with
  | [] -> failwith "priority queue is empty"
  | (p0, x0) :: rest ->
      let rec aux entries best_p best_x kept =
        match entries with
        | [] -> (best_p, best_x, kept)
        | (p, x) :: tail ->
            if p < best_p then aux tail p x ((best_p, best_x) :: kept)
            else aux tail best_p best_x ((p, x) :: kept)
      in
      let best_p, best_x, kept = aux rest p0 x0 [] in
      q := kept;
      (best_p, best_x)

let is_empty (q : 'a t) : bool = !q = []
