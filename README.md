# Pathfinding Algorithms

DFS, BFS, Dijkstra, A*, and Floyd-Warshall in OCaml, built as a proper Dune project with a small test suite. Written during my CPGE MPI coursework (Lycée Montaigne, 2024–2025), restructured into modules for this portfolio.

## What's here

| Module | Contains |
|---|---|
| `graph.ml` | Graph type, sample graphs, and a real one: 17 French cities with road distances |
| `traversal.ml` | DFS and BFS — O(V+E) |
| `priority_queue.ml` | A minimal list-based priority queue used by Dijkstra and A* |
| `shortest_paths.ml` | Dijkstra, A*, Floyd-Warshall |

Run the demo:
```bash
dune exec bin/main.exe
```

Run the tests:
```bash
dune test
```

## Dijkstra vs A*, on 17 French cities

Both find the shortest road route from Bordeaux to Strasbourg:

```
Dijkstra: distance = 998 km, 17 cities visited, path = Bordeaux -> Chateauroux -> Bourges -> Dijon -> Colmar -> Strasbourg
A*      : distance = 998 km, 13 cities visited, path = Bordeaux -> Chateauroux -> Bourges -> Dijon -> Colmar -> Strasbourg
```

Same distance, same path — A* only prunes *which* cities get examined, using the straight-line distance to Strasbourg as a lower bound on the remaining trip. It stops as soon as the target is popped from the priority queue, guaranteed optimal because the heuristic never overestimates. Here that means 4 fewer cities visited than Dijkstra, which has to consider all 17.

## Complexity

| Algorithm | Complexity | Notes |
|---|---|---|
| DFS / BFS | O(V + E) | |
| Dijkstra | O(E · V) | with this list-based priority queue; O(E log V) with a binary heap |
| A* | O(E · V) worst case | in practice expands fewer vertices than Dijkstra, given a good heuristic |
| Floyd-Warshall | O(V³) | all-pairs, works with negative weights (no negative cycles) |

## Known limitation

The priority queue is a plain list (`priority_queue.ml`), so `insert`/`extract_min` are O(n) instead of O(log n). Fine for the graphs here (a few dozen vertices); a binary heap would be the next step for anything larger.
