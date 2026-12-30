(* roguelike.sml

   Implementation of ROGUELIKE on top of the vendored sml-astar `Grid` and
   `Dijkstra`. Bit operations use `word`; the PRNG uses `Word32` so its
   wrap-around is identical under MLton (32-bit word) and Poly/ML (63-bit
   word). All distances are plain `int`. *)

structure Roguelike :> ROGUELIKE =
struct

  structure Flow =
  struct
    type flowmap = { w : int, h : int, dist : int array }
    val infinity = 1000000000
    exception DimensionMismatch

    fun width  ({ w, ... } : flowmap) = w
    fun height ({ h, ... } : flowmap) = h

    fun inBounds (w, h) (x, y) = x >= 0 andalso y >= 0 andalso x < w andalso y < h

    fun get ({ w, h, dist } : flowmap) (x, y) =
      if inBounds (w, h) (x, y) then Array.sub (dist, y * w + x) else infinity

    fun isReachable fm p = get fm p < infinity

    fun toLists ({ w, h, dist } : flowmap) =
      List.tabulate (h, fn y => List.tabulate (w, fn x => Array.sub (dist, y * w + x)))

    fun gridW (g : Grid.grid) = #w g
    fun gridH (g : Grid.grid) = #h g

    (* multi-source BFS distance field over 4-connected passable cells *)
    fun compute (grid : Grid.grid) goals =
      let
        val w = gridW grid and h = gridH grid
        val dist = Array.array (w * h, infinity)
        fun ix (x, y) = y * w + x
        val seeds = List.filter (fn p => Grid.isWalkable grid p) goals
        val () = List.app (fn p => Array.update (dist, ix p, 0)) seeds
        fun step [] = ()
          | step frontier =
              let
                val nextRef = ref ([] : (int * int) list)
                fun visit (p as (x, y)) =
                  let val d = Array.sub (dist, ix p)
                  in
                    List.app
                      (fn ((nx, ny), _) =>
                         if Array.sub (dist, ix (nx, ny)) > d + 1 then
                           (Array.update (dist, ix (nx, ny), d + 1);
                            nextRef := (nx, ny) :: !nextRef)
                         else ())
                      (Grid.neighbors4 grid (x, y))
                  end
                val () = List.app visit frontier
              in
                step (List.rev (!nextRef))
              end
        val () = step seeds
      in
        { w = w, h = h, dist = dist }
      end

    (* single source via astar's Dijkstra; distances are exact integers *)
    fun dijkstraFrom (grid : Grid.grid) start =
      let
        val w = gridW grid and h = gridH grid
        val dist = Array.array (w * h, infinity)
        (* sssp expands the start whatever it is, so a wall must not reach it *)
        val res = if Grid.isWalkable grid start
                  then Dijkstra.sssp (fn p => Grid.neighbors4 grid p)
                                     (fn a => fn b => a = b) start
                  else []
        val () = List.app (fn ((x, y), d) => Array.update (dist, y * w + x, Real.round d)) res
      in
        { w = w, h = h, dist = dist }
      end

    fun scale c ({ w, h, dist } : flowmap) =
      { w = w, h = h,
        dist = Array.tabulate (w * h,
                 fn i => let val v = Array.sub (dist, i)
                         in if v = infinity then infinity else c * v end) }

    fun add (a : flowmap) (b : flowmap) =
      let
        val w = #w a and h = #h a
        val () = if w = #w b andalso h = #h b then () else raise DimensionMismatch
      in
        { w = w, h = h,
          dist = Array.tabulate (w * h,
                   fn i => let val va = Array.sub (#dist a, i)
                               val vb = Array.sub (#dist b, i)
                           in if va = infinity orelse vb = infinity then infinity
                              else va + vb end) }
      end

    (* Dijkstra lower-scan: relax every passable cell to min(self, minNbr+1),
       iterated to a fixpoint. Idempotent on proper BFS maps. *)
    fun rescan (grid : Grid.grid) ({ w, h, dist } : flowmap) =
      let
        val () = if w = gridW grid andalso h = gridH grid then ()
                 else raise DimensionMismatch
        val d = Array.tabulate (w * h, fn i => Array.sub (dist, i))
        fun ix (x, y) = y * w + x
        val cells = List.concat
                      (List.tabulate (h, fn y => List.tabulate (w, fn x => (x, y))))
        val passable = List.filter (fn p => Grid.isWalkable grid p) cells
        fun onePass () =
          let
            val changed = ref false
            fun relax (p as (x, y)) =
              let
                val self = Array.sub (d, ix p)
                val mn = List.foldl
                           (fn (((nx, ny), _), acc) => Int.min (acc, Array.sub (d, ix (nx, ny))))
                           infinity (Grid.neighbors4 grid (x, y))
              in
                if mn <> infinity andalso mn + 1 < self then
                  (Array.update (d, ix p, mn + 1); changed := true)
                else ()
              end
            val () = List.app relax passable
          in !changed end
        fun loop () = if onePass () then loop () else ()
        val () = loop ()
      in
        { w = w, h = h, dist = d }
      end

    fun fleeing grid coeff fm = rescan grid (scale coeff fm)

    fun stepDownhill fm (x, y) =
      let
        val cur = get fm (x, y)
        val cand = [(x, y - 1), (x + 1, y), (x, y + 1), (x - 1, y)]  (* N,E,S,W *)
        fun better (best, bestv) c =
          let val v = get fm c in if v < bestv then (SOME c, v) else (best, bestv) end
        val (best, _) = List.foldl (fn (c, acc) => better acc c) (NONE, cur) cand
      in best end

    fun rollDownhill fm start =
      let
        fun go (cur, acc) =
          case stepDownhill fm cur of
            NONE => List.rev (cur :: acc)
          | SOME nxt => go (nxt, cur :: acc)
      in go (start, []) end
  end

  structure Tile =
  struct
    fun bit cond b = if cond then b else 0w0 : word

    fun mask4 isWall (x, y) =
      Word.orb
        (Word.orb (bit (isWall (x, y - 1)) 0w1, bit (isWall (x + 1, y)) 0w2),
         Word.orb (bit (isWall (x, y + 1)) 0w4, bit (isWall (x - 1, y)) 0w8))

    fun mask8 isWall (x, y) =
      List.foldl Word.orb 0w0
        [ bit (isWall (x,     y - 1)) 0w1,
          bit (isWall (x + 1, y - 1)) 0w2,
          bit (isWall (x + 1, y    )) 0w4,
          bit (isWall (x + 1, y + 1)) 0w8,
          bit (isWall (x,     y + 1)) 0w16,
          bit (isWall (x - 1, y + 1)) 0w32,
          bit (isWall (x - 1, y    )) 0w64,
          bit (isWall (x - 1, y - 1)) 0w128 ]

    fun tile4 m = Word.toInt m

    fun glyph4 m =
      case Word.toInt m of
        0  => "\226\151\139"          (* circle (isolated) *)
      | 1  => "\226\149\181"          (* up *)
      | 2  => "\226\149\182"          (* right *)
      | 3  => "\226\148\148"          (* up-right corner *)
      | 4  => "\226\149\183"          (* down *)
      | 5  => "\226\148\130"          (* vertical *)
      | 6  => "\226\148\140"          (* down-right corner *)
      | 7  => "\226\148\156"          (* vertical-right tee *)
      | 8  => "\226\149\180"          (* left *)
      | 9  => "\226\148\152"          (* up-left corner *)
      | 10 => "\226\148\128"          (* horizontal *)
      | 11 => "\226\148\180"          (* up tee *)
      | 12 => "\226\148\144"          (* down-left corner *)
      | 13 => "\226\148\164"          (* vertical-left tee *)
      | 14 => "\226\148\172"          (* down tee *)
      | 15 => "\226\148\188"          (* cross *)
      | _  => "?"

    fun render isWall w h =
      let
        (* cells outside the drawn rectangle do not connect *)
        fun isWall' (p as (x, y)) =
          x >= 0 andalso y >= 0 andalso x < w andalso y < h andalso isWall p
        fun rowStr y =
          String.concat
            (List.tabulate (w, fn x =>
               if isWall' (x, y) then glyph4 (mask4 isWall' (x, y)) else " "))
      in
        String.concatWith "\n" (List.tabulate (h, rowStr)) ^ "\n"
      end
  end

  structure Rng =
  struct
    type rng = Word32.word
    fun make seed = Word32.xorb (Word32.fromInt seed, 0wx9E3779B9)
    fun bump s = Word32.+ (Word32.* (s, 0w1664525), 0w1013904223)
    (* The low bits of an LCG state repeat with a short period, so the output is
       the state passed through a bijective mixer (MurmurHash3's fmix32). *)
    fun mix s =
      let
        fun shift (x, k) = Word32.xorb (x, Word32.>> (x, k))
        val x = Word32.* (shift (s, 0w16), 0wx85EBCA6B)
        val x = Word32.* (shift (x, 0w13), 0wxC2B2AE35)
      in shift (x, 0w16) end
    fun int s n =
      if n <= 0 then (0, s)
      else
        let
          val m = Word32.fromInt n
          (* 2^32 mod n: drawing again below it leaves a multiple of n values *)
          val least = Word32.mod (Word32.- (0w0, m), m)
          fun draw s =
            let val s' = bump s
                val x = mix s'
            in if x < least then draw s' else (Word32.toInt (Word32.mod (x, m)), s') end
        in draw s end
    fun shuffle s xs =
      let
        val arr = Array.fromList xs
        val n = Array.length arr
        fun loop i st =
          if i <= 0 then st
          else
            let
              val (j, st') = int st (i + 1)
              val tmp = Array.sub (arr, i)
            in
              Array.update (arr, i, Array.sub (arr, j));
              Array.update (arr, j, tmp);
              loop (i - 1) st'
            end
        val st' = loop (n - 1) s
      in
        (Array.foldr (op ::) [] arr, st')
      end
  end

  structure Place =
  struct
    fun allCells (grid : Grid.grid) =
      let val w = #w grid and h = #h grid
      in List.concat (List.tabulate (h, fn y => List.tabulate (w, fn x => (x, y)))) end

    fun passableCells grid =
      List.filter (fn p => Grid.isWalkable grid p) (allCells grid)

    fun items grid rng { count, spacing } =
      let
        val (shuffled, rng') = Rng.shuffle rng (passableCells grid)
        fun farEnough (x, y) chosen =
          spacing <= 0 orelse
          List.all (fn (cx, cy) => Int.max (Int.abs (x - cx), Int.abs (y - cy)) >= spacing)
                   chosen
        fun pick [] acc = List.rev acc
          | pick (c :: rest) acc =
              if List.length acc >= count then List.rev acc
              else if farEnough c acc then pick rest (c :: acc)
              else pick rest acc
      in
        (pick shuffled [], rng')
      end

    fun weightedPick rng pairs =
      let
        val pairs' = List.filter (fn (w, _) => w > 0) pairs
        val total = List.foldl (fn ((w, _), a) => a + w) 0 pairs'
      in
        if total <= 0 then NONE
        else
          let
            val (r, rng') = Rng.int rng total
            fun go _ [] = NONE
              | go acc ((w, item) :: rest) =
                  if r < acc + w then SOME (item, rng') else go (acc + w) rest
          in go 0 pairs' end
      end

    fun farFromSources fm count =
      let
        val w = Flow.width fm and h = Flow.height fm
        val cells = List.filter (fn p => Flow.isReachable fm p)
                      (List.concat
                         (List.tabulate (h, fn y => List.tabulate (w, fn x => (x, y)))))
        fun cmp (a as (ax, ay)) (b as (bx, by)) =
          case Int.compare (Flow.get fm b, Flow.get fm a) of  (* distance desc *)
            EQUAL =>
              (case Int.compare (ay, by) of
                 EQUAL => Int.compare (ax, bx)
               | ord => ord)
          | ord => ord
        fun split xs =
          let
            fun go (a, b, []) = (a, b)
              | go (a, b, [x]) = (x :: a, b)
              | go (a, b, x :: y :: rest) = go (x :: a, y :: b, rest)
          in go ([], [], xs) end
        fun merge [] ys = ys
          | merge xs [] = xs
          | merge (x :: xs) (y :: ys) =
              (case cmp x y of GREATER => y :: merge (x :: xs) ys
                             | _ => x :: merge xs (y :: ys))
        fun msort [] = []
          | msort [x] = [x]
          | msort xs = let val (a, b) = split xs in merge (msort a) (msort b) end
        val sorted = msort cells
      in
        List.take (sorted, Int.max (0, Int.min (count, List.length sorted)))
      end
  end
end
