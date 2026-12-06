(* A graph is stored as an adjacency list: for each vertex, the list of
   (edge weight, neighbour) pairs reachable from it. Vertices are plain
   integers indexing into the array. *)

type vertex = int
type weight = float
type graph = (weight * vertex) list array

(* A few small graphs used across the demos and tests *)

let toy : graph =
  [|
    [ (6., 1); (2., 2) ];
    [ (6., 0); (5., 2); (3., 3) ];
    [ (2., 0); (5., 1); (1., 3); (4., 4) ];
    [ (3., 1); (1., 2); (11., 4) ];
    [ (4., 2); (11., 3) ];
  |]

let disconnected : graph =
  [| [ (1., 1) ]; [ (1., 4); (1., 5) ]; [ (1., 1) ]; [ (1., 0); (1., 2) ]; [ (1., 2) ]; [ (1., 2) ] |]

let small : graph =
  [|
    [ (1., 1); (2., 2) ];
    [ (1., 0); (2., 3); (3., 5) ];
    [ (2., 0); (3., 3); (4., 4) ];
    [ (2., 1); (3., 2); (2., 4); (3., 5); (3., 6) ];
    [ (4., 2); (2., 3); (5., 6) ];
    [ (3., 1); (3., 3); (4., 6) ];
    [ (3., 3); (5., 4); (4., 5) ];
  |]

(* 17 French cities, used as a realistic weighted graph for Dijkstra/A*.
   Weights are road distances in kilometres. *)
let city_names =
  [|
    "Auxerre"; "Bordeaux"; "Bourges"; "Chateauroux"; "Clermont-Ferrand";
    "Colmar"; "Dijon"; "Lyon"; "Nancy"; "Nantes"; "Orleans"; "Paris";
    "Rennes"; "Strasbourg"; "Toulouse"; "Tours"; "Troyes";
  |]

let cities : graph =
  [|
    [ (75., 16); (306., 8); (485., 13); (409., 5); (150., 6); (145., 2); (170., 10) ];
    [ (347., 9); (348., 15); (340., 3); (408., 4); (246., 14) ];
    [ (124., 10); (145., 0); (259., 6); (191., 4); (67., 3) ];
    [ (339., 1); (111., 15); (148., 10); (67., 2); (207., 4); (408., 14) ];
    [ (207., 3); (191., 2); (329., 6); (164., 7); (375., 14); (369., 1) ];
    [ (75., 13); (410., 0); (259., 6); (419., 7) ];
    [ (150., 0); (257., 5); (192., 7); (331., 4); (246., 2) ];
    [ (416., 5); (192., 6); (165., 4); (538., 14) ];
    [ (247., 16); (306., 0); (156., 13) ];
    [ (106., 12); (214., 15); (347., 1) ];
    [ (117., 15); (131., 11); (210., 16); (170., 0); (124., 2); (147., 3) ];
    [ (347., 12); (237., 15); (131., 10); (178., 16) ];
    [ (253., 15); (348., 11); (107., 9) ];
    [ (157., 8); (485., 0); (77., 5) ];
    [ (246., 1); (410., 3); (376., 4); (537., 7) ];
    [ (348., 1); (214., 9); (252., 12); (237., 11); (118., 10); (110., 3) ];
    [ (247., 8); (74., 0); (210., 10); (178., 11) ];
  |]

(* Straight-line distances to Strasbourg (city 13), used as the A* heuristic.
   It is admissible: none of these can overestimate the real road distance. *)
let heuristic_to_strasbourg =
  [| 321.; 759.; 433.; 494.; 634.; 63.; 246.; 384.; 116.; 710.; 439.; 397.; 557.; 0.; 737.; 542.; 273. |]

let successors (g : graph) (v : vertex) : (weight * vertex) list = g.(v)
let number_of_vertices (g : graph) : int = Array.length g

let number_of_edges_directed (g : graph) : int =
  Array.fold_left (fun total neighbours -> total + List.length neighbours) 0 g

(* Every edge is stored on both endpoints, so an undirected edge count
   halves the directed one. *)
let number_of_edges_undirected (g : graph) : int = number_of_edges_directed g / 2

(* Reconstructs the path from `source` to `target` out of a predecessor
   array, such as the one returned by dijkstra or a_star. *)
let path_from_predecessors (pred : vertex array) (source : vertex) (target : vertex) : vertex list =
  let rec aux v acc = if v = source then v :: acc else aux pred.(v) (v :: acc) in
  aux target []
