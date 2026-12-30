(* roguelike.sig

   Roguelike building blocks that sit ON TOP of existing sjqtentacles libraries
   rather than re-implementing them. This library deliberately does NOT provide
   FOV (see sml-fov), BSP dungeon generation (sml-bsp), generic pathfinding
   (sml-astar), an ECS (sml-ecs) or noise (sml-noise). It reuses sml-astar's
   `Grid` (passability + 4-neighbours) and `Dijkstra`, and adds the genuinely
   missing pieces:

     * Flow / influence ("Dijkstra") maps, Brogue-style: multi-source distance
       fields, map scaling/addition, safety/"fleeing" maps, and downhill rolling.
     * Autotiling: 4-bit and 8-bit neighbour bitmasks (via Word) and a tile/
       glyph lookup (16-entry box-drawing set).
     * Deterministic procedural placement driven by an INJECTED integer seed and
       a small inline pure PRNG (mixed LCG over Word32): same seed -> same layout under
       both MLton and Poly/ML. No environment, clock or FFI randomness.

   Everything is pure and deterministic. Distances are integers; `infinity`
   marks unreachable / impassable cells. *)

signature ROGUELIKE =
sig
  (* ---- Flow / influence maps (Brogue-style Dijkstra maps) ---- *)
  structure Flow :
  sig
    type flowmap
    val infinity : int
    exception DimensionMismatch

    val width       : flowmap -> int
    val height      : flowmap -> int
    val get         : flowmap -> (int * int) -> int  (* infinity if oob/unreachable *)
    val isReachable : flowmap -> (int * int) -> bool
    val toLists     : flowmap -> int list list       (* rows of distances *)

    (* multi-source BFS distance field over passable cells (4-connected) *)
    val compute : Grid.grid -> (int * int) list -> flowmap
    (* single-source distances via astar's Dijkstra (reuse + cross-check);
       all `infinity` if the start is a wall or off the grid *)
    val dijkstraFrom : Grid.grid -> (int * int) -> flowmap

    val scale : int -> flowmap -> flowmap   (* multiply finite cells (keep inf) *)
    val add   : flowmap -> flowmap -> flowmap (* cellwise sum; inf is absorbing.
                                 Raises DimensionMismatch if the sizes differ *)
    (* lower-scan normaliser: each passable cell becomes <= min neighbour + 1.
       Raises DimensionMismatch if the map is not the size of the grid
       (so does `fleeing`) *)
    val rescan : Grid.grid -> flowmap -> flowmap
    (* Brogue safety/fleeing map: scale a desire map by a (negative) coeff then
       rescan into a proper gradient that leads AWAY from the original goals *)
    val fleeing : Grid.grid -> int -> flowmap -> flowmap

    (* one step toward the lowest-valued orthogonal neighbour (NONE at a min) *)
    val stepDownhill : flowmap -> (int * int) -> (int * int) option
    (* follow downhill from a start cell to a local minimum (start included) *)
    val rollDownhill : flowmap -> (int * int) -> (int * int) list
  end

  (* ---- Autotiling / bitmask tile resolution ---- *)
  structure Tile :
  sig
    (* 4-bit orthogonal mask: N=1, E=2, S=4, W=8 *)
    val mask4 : ((int * int) -> bool) -> (int * int) -> word
    (* 8-bit mask incl. diagonals: N=1,NE=2,E=4,SE=8,S=16,SW=32,W=64,NW=128 *)
    val mask8 : ((int * int) -> bool) -> (int * int) -> word
    (* 16-entry Wang tile id for a 4-bit mask (identity, 0..15) *)
    val tile4 : word -> int
    (* box-drawing glyph for a 4-bit connection mask *)
    val glyph4 : word -> string
    (* autotiled box-drawing rendering of a w*h wall predicate; walls outside
       the rectangle are ignored *)
    val render : ((int * int) -> bool) -> int -> int -> string
  end

  (* ---- inline pure PRNG (mixed LCG over Word32) ---- *)
  structure Rng :
  sig
    type rng
    val make    : int -> rng                  (* seed *)
    val int     : rng -> int -> int * rng      (* uniform in [0, n) *)
    val shuffle : rng -> 'a list -> 'a list * rng
  end

  (* ---- deterministic procedural placement ---- *)
  structure Place :
  sig
    val passableCells : Grid.grid -> (int * int) list  (* row-major order *)
    (* up to `count` passable, non-overlapping cells; Chebyshev spacing >=
       `spacing` (0 = unconstrained). Deterministic for a given seed. *)
    val items : Grid.grid -> Rng.rng -> {count : int, spacing : int}
                -> (int * int) list * Rng.rng
    (* weighted random pick from (weight, item) pairs (weights > 0) *)
    val weightedPick : Rng.rng -> (int * 'a) list -> ('a * Rng.rng) option
    (* the `count` passable cells farthest from a flow map's sources
       (ties broken by lowest y then lowest x) *)
    val farFromSources : Flow.flowmap -> int -> (int * int) list
  end
end
