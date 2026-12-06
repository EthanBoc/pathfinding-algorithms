open Pathfinding

let print_traversal label order =
  Printf.printf "%s: %s\n" label (String.concat " -> " (List.map string_of_int order))

let print_city_path label dist pred visited_count source target =
  let path = Graph.path_from_predecessors pred source target in
  let names = List.map (fun v -> Graph.city_names.(v)) path in
  Printf.printf "%s: distance = %.0f km, %d cities visited, path = %s\n" label dist.(target)
    visited_count (String.concat " -> " names)

let () =
  print_endline "=== DFS / BFS on a small graph ===";
  print_traversal "DFS from 0" (Traversal.dfs Graph.small 0);
  print_traversal "BFS from 0" (Traversal.bfs Graph.small 0);
  print_newline ();

  print_endline "=== Dijkstra vs A* on the French cities graph ===";
  let source = 1 (* Bordeaux *) and target = 13 (* Strasbourg *) in
  let dist_d, pred_d, visited_d = Shortest_paths.dijkstra Graph.cities source in
  let dist_a, pred_a, visited_a =
    Shortest_paths.a_star Graph.cities source target Graph.heuristic_to_strasbourg
  in
  print_city_path "Dijkstra" dist_d pred_d visited_d source target;
  print_city_path "A*      " dist_a pred_a visited_a source target;
  Printf.printf "Same distance: %b -- A* visited %d fewer cities before stopping\n"
    (dist_d.(target) = dist_a.(target))
    (visited_d - visited_a);
  print_newline ();

  print_endline "=== Floyd-Warshall on a small graph ===";
  let all_pairs = Shortest_paths.floyd_warshall Graph.small in
  Array.iteri
    (fun i row ->
      Printf.printf "from %d: %s\n" i
        (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%5.1f") row))))
    all_pairs
