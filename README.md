# sml-roguelike

[![CI](https://github.com/sjqtentacles/sml-roguelike/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-roguelike/actions/workflows/ci.yml)

Roguelike building blocks in pure Standard ML that sit **on top of** existing
sjqtentacles libraries rather than re-implementing them. Everything is pure and
deterministic — same input (and same injected seed) → same output under both
**MLton** and **Poly/ML**. No FFI, threads, clock, or environment randomness.

## What it reuses vs. what it adds

This library deliberately does **not** re-implement things that already exist in
the ecosystem:

- field-of-view → [`sml-fov`](https://github.com/sjqtentacles/sml-fov)
- BSP dungeon generation → [`sml-bsp`](https://github.com/sjqtentacles/sml-bsp)
- A\*/Dijkstra pathfinding & the grid → [`sml-astar`](https://github.com/sjqtentacles/sml-astar)
- entity-component-system → [`sml-ecs`](https://github.com/sjqtentacles/sml-ecs)
- value noise → [`sml-noise`](https://github.com/sjqtentacles/sml-noise)

It **vendors `sml-astar`** (which in turn carries `sml-pqueue`) and **reuses**
its `Grid` (passability + 4-neighbours) and `Dijkstra` (single-source SSSP,
used to cross-check the flow fields). On top of that it adds the genuinely
missing pieces:

- **`Roguelike.Flow`** — Brogue-style flow / influence ("Dijkstra") maps:
  multi-source BFS distance fields, `scale`/`add` map combination, a
  safety/`fleeing` map (multiply a desire map by a negative coefficient and
  re-scan), and `rollDownhill`/`stepDownhill` to follow a field toward (or, on
  a fleeing map, away from) its goals.
- **`Roguelike.Tile`** — autotiling: 4-bit and 8-bit neighbour bitmasks via
  `Word`, a 16-entry Wang tile id, and box-drawing glyph lookup / `render`.
- **`Roguelike.Rng`** + **`Roguelike.Place`** — deterministic procedural
  placement driven by an injected integer seed and a small inline pure PRNG (an
  LCG over `Word32` with a mixing step, so wrap-around is identical on both compilers): place N
  non-overlapping, optionally spaced items; weighted random pick; and pick the
  cells farthest from a flow map's sources.

## API

```sml
structure Roguelike : sig
  structure Flow : sig
    type flowmap
    val infinity : int
    exception DimensionMismatch     (* add, rescan, fleeing: sizes differ *)
    val width  : flowmap -> int
    val height : flowmap -> int
    val get         : flowmap -> (int * int) -> int
    val isReachable : flowmap -> (int * int) -> bool
    val toLists     : flowmap -> int list list
    val compute      : Grid.grid -> (int * int) list -> flowmap   (* multi-source BFS *)
    val dijkstraFrom : Grid.grid -> (int * int) -> flowmap         (* reuses astar Dijkstra *)
    val scale   : int -> flowmap -> flowmap
    val add     : flowmap -> flowmap -> flowmap
    val rescan  : Grid.grid -> flowmap -> flowmap
    val fleeing : Grid.grid -> int -> flowmap -> flowmap
    val stepDownhill : flowmap -> (int * int) -> (int * int) option
    val rollDownhill : flowmap -> (int * int) -> (int * int) list
  end
  structure Tile : sig
    val mask4  : ((int * int) -> bool) -> (int * int) -> word   (* N=1,E=2,S=4,W=8 *)
    val mask8  : ((int * int) -> bool) -> (int * int) -> word
    val tile4  : word -> int
    val glyph4 : word -> string
    val render : ((int * int) -> bool) -> int -> int -> string
  end
  structure Rng : sig
    type rng
    val make    : int -> rng
    val int     : rng -> int -> int * rng
    val shuffle : rng -> 'a list -> 'a list * rng
  end
  structure Place : sig
    val passableCells  : Grid.grid -> (int * int) list
    val items          : Grid.grid -> Rng.rng -> {count : int, spacing : int}
                         -> (int * int) list * Rng.rng
    val weightedPick   : Rng.rng -> (int * 'a) list -> ('a * Rng.rng) option
    val farFromSources : Flow.flowmap -> int -> (int * int) list
  end
end
```

`Grid` is reused from the vendored `sml-astar`: `Grid.make w h isWalkable`,
`Grid.isWalkable`, `Grid.neighbors4`. Cells are `(x, y)` with `x` the column.

## Example

```sml
val grid = Grid.make 5 5 (fn _ => true)
val fm   = Roguelike.Flow.compute grid [(0,0)]          (* BFS distance field *)
val 8    = Roguelike.Flow.get fm (4,4)
val path = Roguelike.Flow.rollDownhill fm (4,4)          (* (4,4) … (0,0) *)

val flee = Roguelike.Flow.fleeing grid ~1 fm             (* Brogue safety map *)

val mask = Roguelike.Tile.mask4 isWall (2,2)             (* 4-bit neighbour mask *)
val tid  = Roguelike.Tile.tile4 mask                     (* 0..15 Wang index *)

val (spots, _) =                                          (* deterministic per seed *)
  Roguelike.Place.items grid (Roguelike.Rng.make 42) {count=3, spacing=0}
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Dungeon map (# wall, . floor):

#########
#...#...#
#...#...#
#.......#
#.......#
#########

Flow map toward goal (7,4) (# = wall/unreachable):

  #  #  #  #  #  #  #  #  #
  #  9  8  7  #  5  4  3  #
  #  8  7  6  #  4  3  2  #
  #  7  6  5  4  3  2  1  #
  #  6  5  4  3  2  1  0  #
  #  #  #  #  #  #  #  #  #

Downhill path from (1,1) to the goal:
  (1,1) -> (2,1) -> (3,1) -> (3,2) -> (3,3) -> (4,3) -> (5,3) -> (6,3) -> (7,3) -> (7,4)

Autotiled walls (box drawing):

┌───┬───┐
│   │   │
│   ╵   │
│       │
│       │
└───────┘

Seeded item placement (seed 1234, 4 items, spacing 2):
  (7,4) (5,3) (7,1) (3,4)

Weighted loot pick (seed 1234) from [(1,gold),(5,potion),(2,scroll)]:
  potion
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-roguelike
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-roguelike/roguelike.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).
The vendored `sml-astar` and `sml-pqueue` sources are checked in under
`lib/github.com/sjqtentacles/` and listed first in `sources.mlb`.

## Layout

```
sml.pkg                                       smlpkg manifest (requires sml-astar, sml-pqueue)
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/
  sml-pqueue/   pqueue.sig pqueue.sml          vendored (dep of sml-astar)
  sml-astar/    astar.sig astar.sml dijkstra.sml grid.sml   vendored (reused)
  sml-roguelike/
    roguelike.sig  ROGUELIKE signature
    roguelike.sml  Flow / Tile / Rng / Place
    sources.mlb    ordered source list (deps first)
    roguelike.mlb  public basis
examples/
  demo.sml       dungeon + flow map + autotiling + placement
test/
  harness.sml    shared assertion harness
  test.sml       flow / autotiling / placement vectors (57 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

57 deterministic checks on small hand-verified grids: single- and two-goal flow
fields (= Manhattan/BFS distances), `scale`/`add`/`rescan`, `rollDownhill` to a
goal and a `fleeing` map that leads away from it, wall-blocking with the
`dijkstraFrom` (astar Dijkstra) field cross-checked against the BFS field;
4-bit/8-bit autotiling masks and box-drawing render for a plus and a corner; and
deterministic seeded placement with exact locked coordinate sets, reproducibility
under the same seed, and enforced passability / no-overlap / spacing. Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
