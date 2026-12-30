structure FovTests =
struct
  fun run () =
    let
      val openGrid = Fov.gridMake 5 5 (fn _ => false)
      val visFromCenter = Fov.compute openGrid (2, 2) 3
    in
      Harness.section "FOV open field";
      Harness.check "origin visible" (List.exists (fn p => p = (2, 2)) visFromCenter);
      let
        val wallGrid = Fov.gridMake 5 5 (fn (x, y) => x = 2 andalso y = 3)
        val visWithWall = Fov.compute wallGrid (2, 2) 5
      in
        Harness.check "wall cell itself visible"
          (List.exists (fn p => p = (2, 3)) visWithWall);
        Harness.check "cell behind wall not visible"
          (not (List.exists (fn p => p = (2, 4)) visWithWall))
      end;
      Harness.section "LOS";
      let
        val gOpen = Fov.gridMake 10 10 (fn _ => false)
        val gWall = Fov.gridMake 10 10 (fn (x, y) => x = 5 andalso y = 5)
      in
        Harness.check "los open" (Fov.los gOpen (0, 0) (9, 9));
        Harness.check "los to self" (Fov.los gOpen (3, 3) (3, 3));
        Harness.check "los blocked by wall"
          (not (Fov.los gWall (0, 0) (9, 9)))
      end;
      Harness.section "gridSetOpaque";
      let
        val g0 = Fov.gridMake 3 3 (fn _ => false)
        val g1 = Fov.gridSetOpaque g0 (1, 1) true
        val visOpen   = Fov.compute g0 (0, 0) 4
        val visWalled = Fov.compute g1 (0, 0) 4
      in
        Harness.check "center transparent before set"
          (List.exists (fn p => p = (1, 1)) visOpen);
        Harness.check "center opaque after set"
          (List.exists (fn p => p = (1, 1)) visWalled);
        (* (2,2) is behind (1,1) diagonal - should be blocked *)
        Harness.check "corner behind wall blocked"
          (not (List.exists (fn p => p = (2, 2)) visWalled))
      end;

      Harness.section "shadowcasting basics";
      let
        val g = Fov.gridMake 7 7 (fn _ => false)
        val vis = Fov.computeShadow g (3, 3) 3
        fun seesS p = List.exists (fn q => q = p) vis
      in
        Harness.check "origin visible" (seesS (3, 3));
        Harness.check "adjacent visible" (seesS (3, 4));
        Harness.check "edge of radius visible" (seesS (3, 6));
        Harness.check "no duplicates"
          (List.length vis = List.length (
             List.foldl (fn (p, acc) =>
               if List.exists (fn q => q = p) acc then acc else p :: acc) [] vis));
        Harness.check "isVisible agrees with list" (Fov.isVisible g (3, 3) 3 (3, 6));
        Harness.check "isVisible false out of radius"
          (not (Fov.isVisible g (3, 3) 1 (3, 6)))
      end;

      Harness.section "shadowcasting symmetry";
      let
        (* open field: symmetric visibility. A sees B <=> B sees A. *)
        val g = Fov.gridMake 11 11 (fn _ => false)
        val r = 4
        val a = (5, 5)
        val visA = Fov.computeShadow g a r
        fun symOk () =
          List.all (fn b => Fov.isVisible g b r a) visA
      in
        Harness.check "open-field FOV is symmetric" (symOk ())
      end;

      Harness.section "shadowcasting blocks shadow";
      let
        (* a single pillar should cast a shadow directly behind it *)
        val g = Fov.gridMake 11 11 (fn (x, y) => x = 6 andalso y = 5)
        val vis = Fov.computeShadow g (5, 5) 5
        fun seesS p = List.exists (fn q => q = p) vis
      in
        Harness.check "pillar itself visible" (seesS (6, 5));
        Harness.check "cell just behind pillar hidden" (not (seesS (8, 5)));
        Harness.check "cell off the shadow axis visible" (seesS (8, 8))
      end;

      Harness.section "radius metrics";
      let
        val g = Fov.gridMake 11 11 (fn _ => false)
        val orig = (5, 5)
        fun sees metric p =
          List.exists (fn q => q = p) (Fov.computeWith metric g orig 3)
      in
        (* Manhattan disk excludes the far diagonal corner (|2|+|2|=4 > 3) *)
        Harness.check "manhattan excludes diagonal corner"
          (not (sees Fov.Manhattan (7, 7)));
        (* Chebyshev includes it (max(2,2)=2 <= 3) *)
        Harness.check "chebyshev includes diagonal corner"
          (sees Fov.Chebyshev (7, 7));
        (* Euclidean: dx=2,dy=2 -> 8 <= 9, included *)
        Harness.check "euclidean includes near diagonal"
          (sees Fov.Euclidean (7, 7));
        (* Chebyshev includes a straight cell at distance 3 *)
        Harness.check "chebyshev includes straight edge"
          (sees Fov.Chebyshev (8, 5))
      end;

      Harness.section "explored/seen memory";
      let
        val g = Fov.gridMake 11 11 (fn _ => false)
        val frame1 = Fov.computeShadow g (2, 2) 2
        val frame2 = Fov.computeShadow g (8, 8) 2
        val s0 = Fov.markAllSeen Fov.seenEmpty frame1
        val s1 = Fov.markAllSeen s0 frame2
      in
        Harness.check "seen remembers frame1 cell" (Fov.isSeen s1 (2, 2));
        Harness.check "seen remembers frame2 cell" (Fov.isSeen s1 (8, 8));
        Harness.check "unseen cell not remembered" (not (Fov.isSeen s1 (5, 0)));
        Harness.check "markSeen idempotent"
          (List.length (Fov.seenList (Fov.markSeen s1 (2, 2)))
             = List.length (Fov.seenList s1));
        Harness.check "seenList sorted/deduped"
          (let val l = Fov.seenList s1
           in List.length l =
              List.length (List.foldl (fn (p, acc) =>
                if List.exists (fn q => q = p) acc then acc else p :: acc) [] l)
           end)
      end;

      Harness.section "grid bounds";
      let
        val g = Fov.gridMake 3 3 (fn _ => false)
        fun sets p = (ignore (Fov.gridSetOpaque g p true); "no exception")
                     handle Subscript => "Subscript" | _ => "other"
        fun makes (w, h) = (ignore (Fov.gridMake w h (fn _ => false)); "no exception")
                           handle Size => "Size" | _ => "other"
      in
        List.app (fn (name, p) =>
            Harness.checkString ("gridSetOpaque " ^ name) ("Subscript", sets p))
          [("x = width", (3, 0)), ("x < 0", (~1, 1)), ("y = height", (0, 3)),
           ("y < 0", (0, ~1))];
        Harness.checkString "gridSetOpaque last cell" ("no exception", sets (2, 2));
        Harness.checkString "gridMake both negative" ("Size", makes (~2, ~3));
        Harness.checkString "gridMake negative height" ("Size", makes (2, ~3));
        Harness.checkString "gridMake empty" ("no exception", makes (0, 0))
      end;

      Harness.section "symmetry with walls";
      let
        fun mem p l = List.exists (fn q => q = p) l
        val one = Fov.gridMake 5 5 (fn p => p = (0, 1))
        val () = Harness.checkBool "one wall: (0,0) and (1,3) agree"
                   (mem (1, 3) (Fov.computeShadow one (0, 0) 4),
                    mem (0, 0) (Fov.computeShadow one (1, 3) 4))
        (* fixed pseudo-random 8x8 maps, about one cell in five opaque *)
        fun rands (n, seed) =
          if n = 0 then [] else
          let val s = (seed * 137 + 59) mod 7919 in s :: rands (n - 1, s) end
        val cells = List.tabulate (64, fn i => (i mod 8, i div 8))
        fun symmetric metric radius seed =
          let
            val v = Vector.fromList (List.map (fn s => s mod 5 = 0) (rands (64, seed)))
            fun wall (x, y) = Vector.sub (v, y * 8 + x)
            val g = Fov.gridMake 8 8 wall
            val floors = List.filter (not o wall) cells
            val seen = List.map (fn p => (p, Fov.computeWith metric g p radius)) floors
          in
            List.all (fn (a, va) =>
              List.all (fn (b, vb) => mem b va = mem a vb) seen) seen
          end
        val seeds = [1, 22, 333, 4444, 5555]
      in
        Harness.check "random maps, euclidean 20"
          (List.all (symmetric Fov.Euclidean 20) seeds);
        Harness.check "random maps, euclidean 4"
          (List.all (symmetric Fov.Euclidean 4) seeds);
        Harness.check "random maps, manhattan 5"
          (List.all (symmetric Fov.Manhattan 5) seeds);
        Harness.check "random maps, chebyshev 3"
          (List.all (symmetric Fov.Chebyshev 3) seeds)
      end;
      let
        (* every wall of a closed room is seen from every floor cell *)
        fun wall (x, y) = x = 0 orelse y = 0 orelse x = 6 orelse y = 4
        val g = Fov.gridMake 7 5 wall
        val inside = List.tabulate (15, fn i => (1 + i mod 5, 1 + i div 5))
      in
        Harness.check "closed room: all 35 cells from anywhere"
          (List.all (fn p => List.length (Fov.computeShadow g p 10) = 35) inside)
      end;

      Harness.section "large radius";
      let
        val g = Fov.gridMake 10 10 (fn _ => false)
        val huge = 1000000000
        fun count metric = List.length (Fov.computeWith metric g (5, 5) huge)
        val corridor = Fov.gridMake 50000 1 (fn (x, _) => x = 3)
      in
        Harness.checkInt "euclidean radius 50000 on 10x10"
          (100, List.length (Fov.computeShadow g (5, 5) 50000));
        Harness.checkInt "euclidean radius 10^9" (100, count Fov.Euclidean);
        Harness.checkInt "chebyshev radius 10^9" (100, count Fov.Chebyshev);
        Harness.checkInt "manhattan radius 10^9" (100, count Fov.Manhattan);
        Harness.checkInt "compute radius 10^9"
          (100, List.length (Fov.compute g (5, 5) huge));
        Harness.check "long corridor, wall at 3"
          (Fov.computeShadow corridor (0, 0) 50000 = [(0,0),(1,0),(2,0),(3,0)]);
        Harness.check "negative radius sees nothing"
          (null (Fov.computeShadow g (5, 5) ~1) andalso null (Fov.compute g (5, 5) ~1));
        Harness.check "radius 0 sees the origin"
          (Fov.computeShadow g (5, 5) 0 = [(5, 5)])
      end;

      Harness.section "origin outside the grid";
      let
        val g = Fov.gridMake 3 3 (fn _ => false)
      in
        Harness.check "outside origin is not reported"
          (Fov.computeShadow g (~1, 1) 2 = [(0,0),(0,1),(0,2),(1,1)]);
        Harness.check "far outside sees nothing"
          (null (Fov.computeShadow g (~9, ~9) 2));
        Harness.check "outside origin, radius 0"
          (null (Fov.computeShadow g (3, 0) 0))
      end;
      ()
    end
end
