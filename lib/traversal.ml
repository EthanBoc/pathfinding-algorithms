open Graph

(* Depth-first traversal, visiting each reachable vertex once.
   Complexity: O(|V| + |E|). *)
let dfs (g : graph) (start : vertex) : vertex list =
  let n = number_of_vertices g in
  let visited = Array.make n false in
  let order = ref [] in
  let rec visit u =
    if not visited.(u) then (
      visited.(u) <- true;
      order := u :: !order;
      List.iter (fun (_, i) -> visit i) (successors g u))
  in
  visit start;
  List.rev !order

(* Breadth-first traversal: same reachability as dfs, different order.
   Complexity: O(|V| + |E|). *)
let bfs (g : graph) (start : vertex) : vertex list =
  let n = number_of_vertices g in
  let visited = Array.make n false in
  let order = ref [] in
  let q = Queue.create () in
  Queue.add start q;
  while not (Queue.is_empty q) do
    let u = Queue.pop q in
    if not visited.(u) then (
      visited.(u) <- true;
      order := u :: !order;
      List.iter (fun (_, i) -> Queue.add i q) (successors g u))
  done;
  List.rev !order
