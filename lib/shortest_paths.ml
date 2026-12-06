open Graph

(* Dijkstra's algorithm: single-source shortest paths on a graph with
   non-negative weights. Returns (distances, predecessors).
   Complexity: O(|E| * |V|) with this list-based priority queue. *)
let dijkstra (g : graph) (source : vertex) : weight array * vertex array * int =
  let n = number_of_vertices g in
  let visited = Array.make n false in
  let dist = Array.make n Float.infinity in
  let pred = Array.make n source in
  let q = Priority_queue.create () in
  let visited_count = ref 0 in
  let relax d u =
    dist.(u) <- d;
    Priority_queue.insert d u q
  in
  relax 0. source;
  while not (Priority_queue.is_empty q) do
    let d, u = Priority_queue.extract_min q in
    if not visited.(u) then (
      visited.(u) <- true;
      incr visited_count;
      List.iter
        (fun (w, i) ->
          let candidate = d +. w in
          if candidate < dist.(i) then (
            relax candidate i;
            pred.(i) <- u))
        (successors g u))
  done;
  (dist, pred, !visited_count)

(* A*: like Dijkstra, but the priority queue is ordered by f(n) = g(n) + h(n)
   instead of just g(n), which lets an informative heuristic steer the
   search straight toward the target instead of expanding outward equally
   in every direction.

   The heuristic must never overestimate the true remaining distance
   (admissibility) for the result to be guaranteed optimal — straight-line
   distance is admissible whenever edge weights are real distances, which is
   the case for the `cities` graph.

   Important: `dist` always stores g(n), the real accumulated cost — never
   f(n). Only the priority queue mixes in h(n), purely to decide visit
   order. Conflating the two (adding h(n) directly into the accumulated
   cost) breaks optimality: it no longer computes real shortest-path
   distances, and can return a longer path than Dijkstra would. *)
let a_star (g : graph) (source : vertex) (target : vertex) (heuristic : float array) :
    weight array * vertex array * int =
  let n = number_of_vertices g in
  let visited = Array.make n false in
  let dist = Array.make n Float.infinity in
  let pred = Array.make n source in
  let q = Priority_queue.create () in
  let visited_count = ref 0 in
  let relax g_cost u =
    dist.(u) <- g_cost;
    Priority_queue.insert (g_cost +. heuristic.(u)) u q
  in
  relax 0. source;
  let stop = ref false in
  while (not (Priority_queue.is_empty q)) && not !stop do
    let _, u = Priority_queue.extract_min q in
    if not visited.(u) then (
      visited.(u) <- true;
      incr visited_count;
      if u = target then stop := true
      else
        List.iter
          (fun (w, i) ->
            let candidate = dist.(u) +. w in
            if candidate < dist.(i) then (
              relax candidate i;
              pred.(i) <- u))
          (successors g u))
  done;
  (dist, pred, !visited_count)

(* All-pairs shortest paths. Correct for any edge weights, including
   negative ones (as long as there is no negative cycle) — unlike Dijkstra
   and A*, which both require non-negative weights.
   Complexity: O(|V|^3), independent of how sparse the graph is. *)
let adjacency_matrix (g : graph) : float array array =
  let n = Array.length g in
  let m = Array.make_matrix n n Float.infinity in
  Array.iteri (fun i row -> Array.set m.(i) i 0.; List.iter (fun (w, j) -> m.(i).(j) <- w) row) g;
  m

let floyd_warshall (g : graph) : float array array =
  let n = Array.length g in
  let d = adjacency_matrix g in
  for k = 0 to n - 1 do
    for i = 0 to n - 1 do
      for j = 0 to n - 1 do
        if d.(i).(k) +. d.(k).(j) < d.(i).(j) then d.(i).(j) <- d.(i).(k) +. d.(k).(j)
      done
    done
  done;
  d
