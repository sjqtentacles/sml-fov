structure Fov :> FOV =
struct
  type grid = {w: int, h: int, opaque: bool Array.array}

  fun gridMake w h isOp =
    if w < 0 orelse h < 0 then raise Size
    else
      { w = w
      , h = h
      , opaque = Array.tabulate (w * h, fn idx =>
          let val gx = idx mod w
              val gy = idx div w
          in isOp (gx, gy) end)
      }

  fun inBounds (g : grid) (x, y) =
    x >= 0 andalso y >= 0 andalso x < #w g andalso y < #h g

  fun gridSetOpaque (g : grid) (x, y) b =
    if not (inBounds g (x, y)) then raise Subscript
    else
      let val gw = #w g
          val gh = #h g
          val src = #opaque g
          val newArr = Array.tabulate (gw * gh, fn i => Array.sub (src, i))
      in
        Array.update (newArr, y * gw + x, b);
        {w = gw, h = gh, opaque = newArr}
      end

  datatype metric = Euclidean | Chebyshev | Manhattan

  fun cellOpaque (g : grid) (x, y) =
    inBounds g (x, y) andalso Array.sub (#opaque g, y * #w g + x)

  (* Bresenham line-of-sight.
     Source cell is never treated as a blocker.
     Returns true if the destination is reachable without hitting an opaque cell
     (the destination itself IS allowed to be opaque - the wall is visible). *)
  fun los (g : grid) (x0, y0) (x1, y1) =
    if x0 = x1 andalso y0 = y1 then true
    else
      let
        val dx = abs (x1 - x0)
        val dy = abs (y1 - y0)
        val sx = if x0 < x1 then 1 else ~1
        val sy = if y0 < y1 then 1 else ~1
        (* Walk from (x0,y0) toward (x1,y1).
           Block on any opaque cell that is NOT the source and NOT the destination. *)
        fun step x y err =
          if x = x1 andalso y = y1 then true
          else if cellOpaque g (x, y) andalso not (x = x0 andalso y = y0) then false
          else
            let val e2 = 2 * err
                val (nx, ne1) =
                  if e2 > ~dy then (x + sx, err - dy) else (x, err)
                val (ny, ne2) =
                  if e2 < dx  then (y + sy, ne1 + dx) else (y, ne1)
            in step nx ny ne2 end
      in
        step x0 y0 (dx - dy)
      end

  (* Is (dx,dy) within `radius` under the chosen metric? The squares are taken
     as reals: they are exact there, and would overflow a 32-bit int. *)
  fun withinRadius Euclidean (dx, dy) r =
        real dx * real dx + real dy * real dy <= real r * real r
    | withinRadius Chebyshev (dx, dy) r = Int.max (abs dx, abs dy) <= r
    | withinRadius Manhattan (dx, dy) r = abs dx + abs dy <= r

  val big = IntInf.fromInt

  (* Cut `radius` down to the Manhattan distance of the farthest grid cell. That
     reaches every cell under each metric, so the result does not change. *)
  fun clampRadius (g : grid) (ox, oy) radius =
    let
      fun far (n, c) =
        IntInf.max (IntInf.abs (big c), IntInf.abs (big n - 1 - big c))
    in
      IntInf.toInt (IntInf.min (big radius, far (#w g, ox) + far (#h g, oy)))
    end

  (* compute: return every cell in [radius] of origin that has line-of-sight.
     Iterates the part of the bounding box that lies in the grid, filters by a
     Euclidean disk, then tests LOS via Bresenham. Simple and correct; kept for
     back-compat. *)
  fun compute (g : grid) (ox, oy) radius =
    let
      val radius = clampRadius g (ox, oy) radius

      fun tryCell (x, y) =
        if withinRadius Euclidean (x - ox, y - oy) radius
           andalso los g (ox, oy) (x, y)
        then [(x, y)]
        else []

      fun range lo hi = if lo > hi then [] else lo :: range (lo + 1) hi
      fun span (c, n) =
        range (Int.max (0, c - radius)) (Int.min (n - 1, c + radius))
      val ys = span (oy, #h g)
    in
      if radius < 0 then []
      else
        List.concat (List.map (fn x =>
          List.concat (List.map (fn y => tryCell (x, y)) ys))
          (span (ox, #w g)))
    end

  (* --- symmetric shadowcasting ---

     Albert Ford's algorithm. The plane around the origin is divided into 4
     quadrants. Each is swept row by row (depth = distance along its axis),
     tracking a [start, end] window of slopes col/depth. An opaque cell splits
     the window. A transparent cell is visible only if its centre lies inside
     the window, which is what makes two transparent cells see each other or
     not at all; an opaque cell is visible if any part of it does.

     Slopes are exact fractions (numerator, denominator > 0). Cells outside the
     grid are transparent and never reported. They are not visited one by one:
     each row is clipped to the grid. *)

  (* Quadrant-local (depth, col) -> world delta, as (xd, xc, yd, yc):
     dx = depth * xd + col * xc, dy = depth * yd + col * yc. *)
  val quadrants =
    [ (0, 1, ~1, 0), (0, 1, 1, 0), (1, 0, 0, 1), (~1, 0, 0, 1) ]

  fun computeWith metric (g : grid) (ox, oy) radius =
    let
      val r = clampRadius g (ox, oy) radius
      val visible = ref []
      fun mark p = visible := p :: !visible

      fun scanQuadrant (xd, xc, yd, yc) =
        let
          (* the grid's extent along the depth axis and along the col axis *)
          fun extent (n, c) = (~ (big c), big n - 1 - big c)
          val (alongX, alongY) = (extent (#w g, ox), extent (#h g, oy))
          val ((axLo, axHi), (colLo, colHi)) =
            if xd = 0 then (alongY, alongX) else (alongX, alongY)
          val (depthLo, depthHi) =
            if xd + yd > 0 then (axLo, axHi) else (~axHi, ~axLo)
          val lastDepth = IntInf.min (big r, depthHi)

          fun scan (depth, start as (sn, sd), stop as (en, ed)) =
            if depth > lastDepth then ()
            else
              let
                (* first and last col with any part inside the window *)
                val minCol = (2 * depth * sn + sd) div (2 * sd)
                val maxCol = ~ ((ed - 2 * depth * en) div (2 * ed))
                (* first and last col whose centre is inside the window *)
                val symLo = ~ ((~ depth * sn) div sd)
                val symHi = (depth * en) div ed
                val firstCol = IntInf.max (minCol, colLo)
                val lastCol = IntInf.min (maxCol, colHi)
                fun edge col = (2 * col - 1, 2 * depth)
                val d = IntInf.toInt depth

                (* prev: NONE before the first cell, else SOME (is it opaque?) *)
                fun cells (col, start, prev) =
                  if col > lastCol then
                    if lastCol < maxCol then
                      (* transparent cells outside the grid follow *)
                      scan (depth + 1,
                            if prev = SOME true then edge col else start, stop)
                    else if prev = SOME false then scan (depth + 1, start, stop)
                    else ()
                  else
                    let
                      val c = IntInf.toInt col
                      val dx = d * xd + c * xc
                      val dy = d * yd + c * yc
                      val p = (ox + dx, oy + dy)
                      val wall = cellOpaque g p
                      val () =
                        if (wall orelse (symLo <= col andalso col <= symHi))
                           andalso withinRadius metric (dx, dy) r
                        then mark p else ()
                      val () =
                        if wall andalso prev = SOME false
                        then scan (depth + 1, start, edge col) else ()
                      val start =
                        if not wall andalso prev = SOME true
                        then edge col else start
                    in
                      cells (col + 1, start, SOME wall)
                    end
              in
                if firstCol > lastCol then scan (depth + 1, start, stop)
                else cells (firstCol, start,
                            if minCol < firstCol then SOME false else NONE)
              end
        in
          (* rows before depthLo hold no grid cell, so they block nothing *)
          scan (IntInf.max (1, depthLo), (~1, 1), (1, 1))
        end
    in
      if radius < 0 then []
      else
        ( if inBounds g (ox, oy) then mark (ox, oy) else ()
        ; List.app scanQuadrant quadrants
        ; (* de-duplicate via sorted insertion *)
          let
            fun ins (p, []) = [p]
              | ins (p as (px, py), (q as (qx, qy)) :: rest) =
                  if p = q then q :: rest
                  else if px < qx orelse (px = qx andalso py < qy)
                  then p :: q :: rest
                  else q :: ins (p, rest)
          in List.foldl ins [] (!visible) end )
    end

  fun computeShadow g origin radius = computeWith Euclidean g origin radius

  fun isVisible g origin radius target =
    List.exists (fn p => p = target) (computeShadow g origin radius)

  (* --- explored / "seen" memory layer --- *)
  type seen = (int * int) list   (* kept sorted, de-duplicated *)

  val seenEmpty = []

  fun markSeen s (x, y) =
    let
      fun ins [] = [(x, y)]
        | ins ((p as (px, py)) :: rest) =
            if (px, py) = (x, y) then p :: rest
            else if px < x orelse (px = x andalso py < y) then p :: ins rest
            else (x, y) :: p :: rest
    in ins s end

  fun markAllSeen s ps = List.foldl (fn (p, acc) => markSeen acc p) s ps

  fun isSeen s p = List.exists (fn q => q = p) s

  fun seenList s = s
end
