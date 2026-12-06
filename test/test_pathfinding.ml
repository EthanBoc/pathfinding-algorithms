open Pathfinding

let check name condition =
  if condition then Printf.printf "OK   %s\n" name
  else (
    Printf.printf "FAIL %s\n" name;
    exit 1)

let () =
  (* Dijkstra and A* must agree on every distance: A* only prunes the
     search, it must never change the answer. *)
  let dist_d, _, _ = Shortest_paths.dijkstra Graph.cities 1 in
  let dist_a, _, _ =
    Shortest_paths.a_star Graph.cities 1 13 Graph.heuristic_to_strasbourg
  in
  check "A* matches Dijkstra on the target distance" (dist_d.(13) = dist_a.(13));

  (* Dijkstra and Floyd-Warshall must also agree, since both compute exact
     shortest paths, just with different algorithms. *)
  let all_pairs = Shortest_paths.floyd_warshall Graph.cities in
  check "Dijkstra matches Floyd-Warshall from city 1" (dist_d.(13) = all_pairs.(1).(13));

  (* A* must never visit more cities than Dijkstra: a good heuristic should
     only prune the search, never expand it. *)
  let _, _, visited_d = Shortest_paths.dijkstra Graph.cities 1 in
  let _, _, visited_a =
    Shortest_paths.a_star Graph.cities 1 13 Graph.heuristic_to_strasbourg
  in
  check "A* visits no more cities than Dijkstra" (visited_a <= visited_d);

  (* DFS and BFS must visit exactly the same set of reachable vertices,
     just in a different order. *)
  let sorted l = List.sort_uniq compare l in
  check "DFS and BFS reach the same vertices"
    (sorted (Traversal.dfs Graph.small 0) = sorted (Traversal.bfs Graph.small 0));

  (* On an unweighted-equivalent graph (all weights equal), Floyd-Warshall's
     distance from a vertex to itself must be zero. *)
  let self_distances = Shortest_paths.floyd_warshall Graph.small in
  check "distance from a vertex to itself is 0"
    (Array.for_all (fun i -> self_distances.(i).(i) = 0.) (Array.init 7 (fun i -> i)));

  print_endline "All tests passed."
