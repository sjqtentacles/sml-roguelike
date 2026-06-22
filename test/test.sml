(* Tests for sml-roguelike.

   Hand-checked vectors on small grids:
     * flow maps = BFS/Manhattan distances on an open 5x5 grid (single and
       two goal), cross-checked against astar's Dijkstra (reused) on a walled
       grid;
     * autotiling bitmasks for a plus and a corner arrangement, with the
       resulting tile ids / box-drawing glyphs;
     * deterministic seeded placement (exact coordinate sets locked from a first
       run; re-running the same seed reproduces them; passability + no overlap +
       spacing are enforced).
   All integer / Word32 based, so output is identical under both compilers. *)

structure Tests =
struct
  open Harness
  structure F = Roguelike.Flow
  structure T = Roguelike.Tile
  structure R = Roguelike.Rng
  structure P = Roguelike.Place

  fun runAll () =
    let
      val open5 = Grid.make 5 5 (fn _ => true)

      val () = section "Flow: single-goal BFS distances"
      val fm = F.compute open5 [(0,0)]
      val () = checkInt "width" (5, F.width fm)
      val () = checkInt "height" (5, F.height fm)
      val () =
        check "single-goal = Manhattan from (0,0)"
          (F.toLists fm = [[0,1,2,3,4],[1,2,3,4,5],[2,3,4,5,6],[3,4,5,6,7],[4,5,6,7,8]])
      val () = checkInt "get (4,4)" (8, F.get fm (4,4))
      val () = checkInt "get oob -> infinity" (F.infinity, F.get fm (~1,0))
      val () = checkBool "isReachable (4,4)" (true, F.isReachable fm (4,4))
      val () = checkBool "isReachable oob" (false, F.isReachable fm (5,5))

      val () = section "Flow: two-goal BFS distances"
      val fm2 = F.compute open5 [(0,0),(4,4)]
      val () =
        check "two-goal = min distance to either goal"
          (F.toLists fm2 = [[0,1,2,3,4],[1,2,3,4,3],[2,3,4,3,2],[3,4,3,2,1],[4,3,2,1,0]])

      val () = section "Flow: scale / add / rescan"
      val () = checkInt "scale 2 at (2,2)" (8, F.get (F.scale 2 fm) (2,2))
      val () = checkInt "scale keeps oob infinite" (F.infinity, F.get (F.scale 2 fm) (9,9))
      val () = checkInt "add self at (2,2)" (8, F.get (F.add fm fm) (2,2))
      val () = checkBool "rescan idempotent on BFS map"
                 (true, F.toLists (F.rescan open5 fm) = F.toLists fm)

      val () = section "Flow: rollDownhill reaches the goal"
      val () =
        checkBool "roll from (4,4) reaches (0,0)"
          (true, F.rollDownhill fm (4,4)
                 = [(4,4),(4,3),(4,2),(4,1),(4,0),(3,0),(2,0),(1,0),(0,0)])
      val () = checkBool "stepDownhill at goal is NONE" (true, F.stepDownhill fm (0,0) = NONE)

      val () = section "Flow: fleeing (Brogue safety map)"
      val flee = F.fleeing open5 ~1 fm
      val () = checkInt "flee value at goal corner (0,0)" (0, F.get flee (0,0))
      val () = checkInt "flee value at far corner (4,4)" (~8, F.get flee (4,4))
      val () =
        checkBool "fleeing leads AWAY from goal, to far corner"
          (true, F.rollDownhill flee (0,0)
                 = [(0,0),(1,0),(2,0),(3,0),(4,0),(4,1),(4,2),(4,3),(4,4)])

      val () = section "Flow: walls block, Dijkstra reuse cross-checks BFS"
      (* wall column x=2 for y=0..3, with a gap at (2,4) *)
      val walled = Grid.make 5 5 (fn (x,y) => not (x = 2 andalso y < 4))
      val wbfs = F.compute walled [(0,0)]
      val () = checkInt "wall cell unreachable" (F.infinity, F.get wbfs (2,0))
      val () = checkInt "right side routed via gap" (11, F.get wbfs (3,0))
      val () = checkBool "dijkstraFrom matches BFS exactly"
                 (true, F.toLists (F.dijkstraFrom walled (0,0)) = F.toLists wbfs)

      val () = section "Tile: 4-bit / 8-bit masks + glyphs"
      val plus = [(2,2),(2,1),(2,3),(1,2),(3,2)]
      fun isWallPlus c = List.exists (fn w => w = c) plus
      val () = checkInt "plus center mask4 = 15" (15, T.tile4 (T.mask4 isWallPlus (2,2)))
      val () = checkInt "plus top arm mask4 = 4 (S only)" (4, T.tile4 (T.mask4 isWallPlus (2,1)))
      val () = checkInt "plus left arm mask4 = 2 (E only)" (2, T.tile4 (T.mask4 isWallPlus (1,2)))
      val () = checkInt "plus center mask8 = 85 (orthogonal only)" (85, Word.toInt (T.mask8 isWallPlus (2,2)))
      val () = checkString "glyph of full cross" ("\226\148\188", T.glyph4 (T.mask4 isWallPlus (2,2)))
      (* L corner at (0,0),(1,0),(0,1) *)
      val corner = [(0,0),(1,0),(0,1)]
      fun isWallCorner c = List.exists (fn w => w = c) corner
      val () = checkInt "corner mask4 = 6 (E+S)" (6, T.tile4 (T.mask4 isWallCorner (0,0)))
      val () = checkString "render plus (autotiled box drawing)"
                 ("     \n  \226\149\183  \n \226\149\182\226\148\188\226\149\180 \n  \226\149\181  \n     \n",
                  T.render isWallPlus 5 5)

      val () = section "Rng: determinism & uniform pick"
      val () = checkBool "same seed -> same first int"
                 (true, #1 (R.int (R.make 99) 1000) = #1 (R.int (R.make 99) 1000))
      val () = checkBool "weightedPick deterministic for a seed"
                 (true, Option.map #1 (P.weightedPick (R.make 5) [(1,"a"),(3,"b"),(2,"c")])
                        = Option.map #1 (P.weightedPick (R.make 5) [(1,"a"),(3,"b"),(2,"c")]))
      val () = checkBool "weightedPick of a singleton always that item"
                 (true, Option.map #1 (P.weightedPick (R.make 123) [(7,"only")]) = SOME "only")
      val () = checkBool "weightedPick of empty -> NONE"
                 (true, not (isSome (P.weightedPick (R.make 1) ([] : (int * string) list))))

      val () = section "Place: deterministic seeded placement"
      val (c3, _) = P.items open5 (R.make 42) {count=3, spacing=0}
      val () = checkBool "seed 42, count 3, spacing 0 (locked)"
                 (true, c3 = [(4,0),(3,0),(4,2)])
      val (c3b, _) = P.items open5 (R.make 42) {count=3, spacing=0}
      val () = checkBool "same seed reproduces placement" (true, c3 = c3b)
      val (c4, _) = P.items open5 (R.make 42) {count=4, spacing=2}
      val () = checkBool "seed 42, count 4, spacing 2 (locked)"
                 (true, c4 = [(4,0),(4,2),(1,1),(2,4)])
      val () =
        check "spacing 2 respected (Chebyshev)"
          (let
             fun pairsOk [] = true
               | pairsOk ((x,y)::rest) =
                   List.all (fn (cx,cy) => Int.max (Int.abs (x-cx), Int.abs (y-cy)) >= 2) rest
                   andalso pairsOk rest
           in pairsOk c4 end)

      val () = section "Place: respects passability & no overlap"
      val (wc, _) = P.items walled (R.make 7) {count=5, spacing=0}
      val () = checkInt "placed exactly 5" (5, List.length wc)
      val () = checkBool "no wall cell placed"
                 (true, List.all (fn p => Grid.isWalkable walled p) wc)
      val () =
        check "no duplicate coordinates"
          (List.length wc
           = List.length (List.foldr (fn (c,acc) => if List.exists (fn d => d = c) acc then acc else c::acc) [] wc))

      val () = section "Place: farFromSources"
      val () = checkBool "3 cells farthest from (0,0)"
                 (true, P.farFromSources fm 3 = [(4,4),(4,3),(3,4)])
    in
      Harness.run ()
    end

  val run = runAll
end
