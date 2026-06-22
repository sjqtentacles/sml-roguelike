(* demo.sml - a tiny dungeon: print the map, a flow (Dijkstra) field toward a
   goal, an autotiled box-drawing rendering of the walls, and deterministic
   seeded item placement. Identical output on every run and both compilers. *)

structure F = Roguelike.Flow
structure T = Roguelike.Tile
structure R = Roguelike.Rng
structure P = Roguelike.Place

val w = 9 and h = 6

(* walls: the outer border, plus a stub wall jutting in from the top *)
fun isWall (x, y) =
  x = 0 orelse y = 0 orelse x = w - 1 orelse y = h - 1
  orelse (x = 4 andalso (y = 1 orelse y = 2))

val grid = Grid.make w h (fn p => not (isWall p))

fun padNum n =
  let val s = if n >= F.infinity then "#" else Int.toString n
  in (if String.size s >= 3 then s else String.extract ("   " ^ s, String.size s, NONE)) end

val () = print "Dungeon map (# wall, . floor):\n\n"
val () =
  print (String.concatWith "\n"
    (List.tabulate (h, fn y =>
      String.concat (List.tabulate (w, fn x => if isWall (x, y) then "#" else "."))))
    ^ "\n")

val goal = (w - 2, h - 2)
val fm = F.compute grid [goal]
val () = print ("\nFlow map toward goal " ^ "(" ^ Int.toString (#1 goal)
                ^ "," ^ Int.toString (#2 goal) ^ ") (# = wall/unreachable):\n\n")
val () =
  print (String.concatWith "\n"
    (List.tabulate (h, fn y =>
      String.concat (List.tabulate (w, fn x => padNum (F.get fm (x, y))))))
    ^ "\n")

val () = print "\nDownhill path from (1,1) to the goal:\n  "
val () = print (String.concatWith " -> "
                  (map (fn (x,y) => "(" ^ Int.toString x ^ "," ^ Int.toString y ^ ")")
                       (F.rollDownhill fm (1,1))) ^ "\n")

val () = print "\nAutotiled walls (box drawing):\n\n"
val () = print (T.render isWall w h)

val () = print "\nSeeded item placement (seed 1234, 4 items, spacing 2):\n  "
val (items, _) = P.items grid (R.make 1234) {count = 4, spacing = 2}
val () = print (String.concatWith " "
                  (map (fn (x,y) => "(" ^ Int.toString x ^ "," ^ Int.toString y ^ ")") items)
                ^ "\n")

val () = print "\nWeighted loot pick (seed 1234) from [(1,gold),(5,potion),(2,scroll)]:\n  "
val () = print (case P.weightedPick (R.make 1234) [(1,"gold"),(5,"potion"),(2,"scroll")] of
                  SOME (item, _) => item ^ "\n" | NONE => "(none)\n")
