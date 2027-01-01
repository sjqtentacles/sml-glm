(* test_api.sml -- pins the original API: every exported function that the
   Vec/Mat/Quat suites never call, non-commuting matrix products with
   hand-computed results, and full-matrix versions of checks that looked at a
   few entries only.

   `toString` is pinned on non-integral values only. `Real.fmt (GEN (SOME 6))`,
   which it is built on, prints integral values differently under the two
   compilers (MLton "1", "1024", "0" for ~0.0; Poly/ML "1.0", "1024.0",
   "~0.0"), and large ones too (MLton "123457000", Poly/ML "1.23457E8"), so
   those cannot appear in a test whose output must be byte-identical. *)

structure ApiTests =
struct
  structure G = Glm
  open Support

  val checkBool = Harness.checkBool
  val v2 = G.Vec2.v
  val v3 = G.Vec3.v
  val v4 = G.Vec4.v

  fun rows2 (a, b) = G.Mat2.fromRows (v2 a, v2 b)
  fun rows3 (a, b, c) = G.Mat3.fromRows (v3 a, v3 b, v3 c)
  fun rows4 (a, b, c, d) = G.Mat4.fromRows (v4 a, v4 b, v4 c, v4 d)

  fun listClose (xs, ys) =
    List.length xs = List.length ys andalso ListPair.all close (xs, ys)
  fun checkList name (ex, ac) = Harness.check name (listClose (ex, ac))

  fun scalars () =
    let
      val _ = Harness.section "scalars"
      val () = checkClose "pi" (3.141592653589793, G.pi)
      val () = checkClose "radians 180 = pi" (G.pi, G.radians 180.0)
      val () = checkClose "degrees pi = 180" (180.0, G.degrees G.pi)
      val () = checkClose "degrees (radians 37.5)" (37.5, G.degrees (G.radians 37.5))
      val () = checkClose "clamp below" (1.0, G.clamp (~3.0, 1.0, 2.0))
      val () = checkClose "clamp above" (2.0, G.clamp (7.0, 1.0, 2.0))
      val () = checkClose "clamp inside" (1.5, G.clamp (1.5, 1.0, 2.0))
      val () = checkClose "lerp 0.25" (2.5, G.lerp (2.0, 4.0, 0.25))
      val () = checkClose "lerp extrapolates" (6.0, G.lerp (2.0, 4.0, 2.0))
    in () end

  fun vectors () =
    let
      val _ = Harness.section "Vec2/3/4 uncovered"
      val () = checkVec2 "Vec2.mulc" (v2 (3.0, ~8.0), G.Vec2.mulc (v2 (1.5, 2.0), v2 (2.0, ~4.0)))
      val () = checkClose "Vec2.dist" (5.0, G.Vec2.dist (v2 (1.0, 1.0), v2 (4.0, 5.0)))
      val () = checkList "Vec2.toList" ([1.5, ~2.0], G.Vec2.toList (v2 (1.5, ~2.0)))
      val () = checkBool "Vec2.equal same" (true, G.Vec2.equal (v2 (1.0, 2.0), v2 (1.0, 2.0)))
      val () = checkBool "Vec2.equal differs" (false, G.Vec2.equal (v2 (1.0, 2.0), v2 (1.0, 2.5)))
      val () = checkBool "Vec2.equal 0 = ~0" (true, G.Vec2.equal (v2 (0.0, 1.0), v2 (~0.0, 1.0)))
      val nan = 0.0 / 0.0
      val () = checkBool "Vec2.equal NaN <> NaN" (false, G.Vec2.equal (v2 (nan, 1.0), v2 (nan, 1.0)))
      val () = Harness.checkString "Vec2.toString" ("(1.5, ~0.25)", G.Vec2.toString (v2 (1.5, ~0.25)))

      val a = v3 (1.0, 2.0, 3.0)
      val b = v3 (4.0, ~5.0, 6.0)
      val () = checkVec3 "Vec3.sub" (v3 (~3.0, 7.0, ~3.0), G.Vec3.sub (a, b))
      val () = checkVec3 "Vec3.mulc" (v3 (4.0, ~10.0, 18.0), G.Vec3.mulc (a, b))
      val () = checkVec3 "Vec3.scale" (v3 (2.0, 4.0, 6.0), G.Vec3.scale (2.0, a))
      val () = checkVec3 "Vec3.neg" (v3 (~1.0, ~2.0, ~3.0), G.Vec3.neg a)
      val () = checkVec3 "Vec3.lerp" (v3 (1.75, 0.25, 3.75), G.Vec3.lerp (a, b, 0.25))
      val () = checkClose "Vec3.lengthSq" (14.0, G.Vec3.lengthSq a)
      val () = checkClose "Vec3.x/y/z" (123.0, 100.0 * G.Vec3.x a + 10.0 * G.Vec3.y a + G.Vec3.z a)
      val () = checkList "Vec3.toList" ([1.0, 2.0, 3.0], G.Vec3.toList a)
      val () = checkBool "Vec3.equal same" (true, G.Vec3.equal (a, v3 (1.0, 2.0, 3.0)))
      val () = checkBool "Vec3.equal differs" (false, G.Vec3.equal (a, b))
      val () = checkVec3 "Vec3.cross anticommutes"
                 (G.Vec3.neg (G.Vec3.cross (a, b)), G.Vec3.cross (b, a))
      val () = checkVec3 "Vec3.cross known" (v3 (27.0, 6.0, ~13.0), G.Vec3.cross (a, b))
      val () = Harness.checkString "Vec3.toString"
                 ("(0.5, ~2.25, 1024.5)", G.Vec3.toString (v3 (0.5, ~2.25, 1024.5)))

      val p = v4 (1.0, 2.0, 3.0, 4.0)
      val q = v4 (0.5, ~1.0, 2.0, 8.0)
      val () = checkClose "Vec4.x" (1.0, G.Vec4.x p)
      val () = checkClose "Vec4.y" (2.0, G.Vec4.y p)
      val () = checkClose "Vec4.z" (3.0, G.Vec4.z p)
      val () = checkClose "Vec4.w" (4.0, G.Vec4.w p)
      val () = checkVec4 "Vec4.sub" (v4 (0.5, 3.0, 1.0, ~4.0), G.Vec4.sub (p, q))
      val () = checkVec4 "Vec4.mulc" (v4 (0.5, ~2.0, 6.0, 32.0), G.Vec4.mulc (p, q))
      val () = checkVec4 "Vec4.scale" (v4 (~2.0, ~4.0, ~6.0, ~8.0), G.Vec4.scale (~2.0, p))
      val () = checkVec4 "Vec4.neg" (v4 (~1.0, ~2.0, ~3.0, ~4.0), G.Vec4.neg p)
      val () = checkVec4 "Vec4.lerp" (v4 (0.75, 0.5, 2.5, 6.0), G.Vec4.lerp (p, q, 0.5))
      val () = checkClose "Vec4.lengthSq" (30.0, G.Vec4.lengthSq p)
      val () = checkClose "Vec4.dist" (5.0, G.Vec4.dist (p, v4 (1.0, 2.0, 6.0, 8.0)))
      val () = checkList "Vec4.toList" ([1.0, 2.0, 3.0, 4.0], G.Vec4.toList p)
      val () = checkBool "Vec4.equal same" (true, G.Vec4.equal (p, v4 (1.0, 2.0, 3.0, 4.0)))
      val () = checkBool "Vec4.equal differs in w" (false, G.Vec4.equal (p, v4 (1.0, 2.0, 3.0, 4.5)))
      val () = checkBool "Vec4.approx" (true, G.Vec4.approx 0.5 (p, v4 (1.25, 2.0, 3.0, 3.75)))
      val () = Harness.checkString "Vec4.toString"
                 ("(1.5, ~2.5, 0.125, 0.333333)", G.Vec4.toString (v4 (1.5, ~2.5, 0.125, 1.0 / 3.0)))
    in () end

  fun mat2 () =
    let
      val _ = Harness.section "Mat2 products and accessors"
      val a = rows2 ((1.0, 2.0), (3.0, 4.0))
      val b = rows2 ((0.0, 1.0), (5.0, ~2.0))
      (* a*b = (1*0+2*5, 1*1-4; 0+20, 3-8) *)
      val () = checkMat2 "Mat2.mul a*b" (rows2 ((10.0, ~3.0), (20.0, ~5.0)), G.Mat2.mul (a, b))
      (* b*a = (0+3, 0+4; 5-6, 10-8) *)
      val () = checkMat2 "Mat2.mul b*a" (rows2 ((3.0, 4.0), (~1.0, 2.0)), G.Mat2.mul (b, a))
      val () = checkBool "Mat2.mul does not commute"
                 (false, G.Mat2.approx eps (G.Mat2.mul (a, b), G.Mat2.mul (b, a)))
      val () = checkMat2 "Mat2.add" (rows2 ((1.0, 3.0), (8.0, 2.0)), G.Mat2.add (a, b))
      val () = checkMat2 "Mat2.sub" (rows2 ((1.0, 1.0), (~2.0, 6.0)), G.Mat2.sub (a, b))
      val () = checkMat2 "Mat2.scale" (rows2 ((0.5, 1.0), (1.5, 2.0)), G.Mat2.scale (0.5, a))
      val () = checkList "Mat2.toList is column-major" ([1.0, 3.0, 2.0, 4.0], G.Mat2.toList a)
      val () = checkMat2 "Mat2.fromList" (a, G.Mat2.fromList [1.0, 3.0, 2.0, 4.0])
      val () = Harness.checkRaises "Mat2.fromList wrong length raises"
                 (fn () => G.Mat2.fromList [1.0, 2.0, 3.0])
      val () = checkMat2 "Mat2.fromCols" (a, G.Mat2.fromCols (v2 (1.0, 3.0), v2 (2.0, 4.0)))
      val () = checkBool "Mat2.equal same" (true, G.Mat2.equal (a, rows2 ((1.0, 2.0), (3.0, 4.0))))
      val () = checkBool "Mat2.equal differs" (false, G.Mat2.equal (a, b))
      val () = checkVec2 "Mat2.mulV" (v2 (~3.0, ~5.0), G.Mat2.mulV (a, v2 (1.0, ~2.0)))
      val () = Harness.checkString "Mat2.toString"
                 ("Mat2[0.5, 1.5, 2.5, 3.5]", G.Mat2.toString (rows2 ((0.5, 2.5), (1.5, 3.5))))
      val () = (case G.Mat2.inverse a of
                  SOME inv => checkMat2 "Mat2.inverse known"
                                (rows2 ((~2.0, 1.0), (1.5, ~0.5)), inv)
                | NONE => Harness.check "Mat2.inverse known" false)
    in () end

  fun mat3 () =
    let
      val _ = Harness.section "Mat3 products and accessors"
      val c = rows3 ((1.0, 2.0, 0.0), (0.0, 1.0, 3.0), (4.0, 0.0, 1.0))
      val d = rows3 ((2.0, 0.0, 1.0), (1.0, 1.0, 0.0), (0.0, 3.0, 1.0))
      val () = checkMat3 "Mat3.mul c*d"
                 (rows3 ((4.0, 2.0, 1.0), (1.0, 10.0, 3.0), (8.0, 3.0, 5.0)), G.Mat3.mul (c, d))
      val () = checkMat3 "Mat3.mul d*c"
                 (rows3 ((6.0, 4.0, 1.0), (1.0, 3.0, 3.0), (4.0, 3.0, 10.0)), G.Mat3.mul (d, c))
      (* a permutation on the right permutes columns, on the left rows *)
      val a = rows3 ((1.0, 2.0, 3.0), (4.0, 5.0, 6.0), (7.0, 8.0, 10.0))
      val perm = rows3 ((0.0, 1.0, 0.0), (0.0, 0.0, 1.0), (1.0, 0.0, 0.0))
      val () = checkMat3 "Mat3.mul a*perm permutes columns"
                 (rows3 ((3.0, 1.0, 2.0), (6.0, 4.0, 5.0), (10.0, 7.0, 8.0)), G.Mat3.mul (a, perm))
      val () = checkMat3 "Mat3.mul perm*a permutes rows"
                 (rows3 ((4.0, 5.0, 6.0), (7.0, 8.0, 10.0), (1.0, 2.0, 3.0)), G.Mat3.mul (perm, a))
      val () = checkMat3 "Mat3.add"
                 (rows3 ((3.0, 2.0, 1.0), (1.0, 2.0, 3.0), (4.0, 3.0, 2.0)), G.Mat3.add (c, d))
      val () = checkMat3 "Mat3.sub"
                 (rows3 ((~1.0, 2.0, ~1.0), (~1.0, 0.0, 3.0), (4.0, ~3.0, 0.0)), G.Mat3.sub (c, d))
      val () = checkMat3 "Mat3.scale"
                 (rows3 ((2.0, 4.0, 0.0), (0.0, 2.0, 6.0), (8.0, 0.0, 2.0)), G.Mat3.scale (2.0, c))
      val () = checkList "Mat3.toList is column-major"
                 ([1.0, 0.0, 4.0, 2.0, 1.0, 0.0, 0.0, 3.0, 1.0], G.Mat3.toList c)
      val () = checkMat3 "Mat3.fromList" (c, G.Mat3.fromList (G.Mat3.toList c))
      val () = Harness.checkRaises "Mat3.fromList wrong length raises"
                 (fn () => G.Mat3.fromList [1.0])
      val () = checkMat3 "Mat3.fromCols"
                 (c, G.Mat3.fromCols (v3 (1.0, 0.0, 4.0), v3 (2.0, 1.0, 0.0), v3 (0.0, 3.0, 1.0)))
      val () = checkMat3 "Mat3.fromCols = transpose fromRows"
                 (G.Mat3.transpose c,
                  G.Mat3.fromCols (v3 (1.0, 2.0, 0.0), v3 (0.0, 1.0, 3.0), v3 (4.0, 0.0, 1.0)))
      (* det c = 1*(1-0) - 2*(0-12) + 0 = 25 *)
      val () = checkClose "Mat3.det c = 25" (25.0, G.Mat3.det c)
      val () = checkBool "Mat3.equal same" (true, G.Mat3.equal (c, G.Mat3.fromList (G.Mat3.toList c)))
      val () = checkBool "Mat3.equal differs" (false, G.Mat3.equal (c, d))
      val () = Harness.checkString "Mat3.toString"
                 ("Mat3[1.5, 0.5, 4.5, 2.5, 1.5, 0.5, 0.5, 3.5, 1.5]",
                  G.Mat3.toString (G.Mat3.add (c, G.Mat3.fromList (List.tabulate (9, fn _ => 0.5)))))
    in () end

  fun mat4 () =
    let
      val _ = Harness.section "Mat4 products and accessors"
      val t = G.Mat4.translate (v3 (1.0, 2.0, 3.0))
      val s = G.Mat4.scaleM (v3 (2.0, 3.0, 4.0))
      val () = checkMat4 "Mat4.mul translate*scale"
                 (rows4 ((2.0, 0.0, 0.0, 1.0), (0.0, 3.0, 0.0, 2.0),
                         (0.0, 0.0, 4.0, 3.0), (0.0, 0.0, 0.0, 1.0)), G.Mat4.mul (t, s))
      val () = checkMat4 "Mat4.mul scale*translate"
                 (rows4 ((2.0, 0.0, 0.0, 2.0), (0.0, 3.0, 0.0, 6.0),
                         (0.0, 0.0, 4.0, 12.0), (0.0, 0.0, 0.0, 1.0)), G.Mat4.mul (s, t))
      val e = rows4 ((1.0, 2.0, 3.0, 4.0), (5.0, 6.0, 7.0, 8.0),
                     (9.0, 10.0, 11.0, 12.0), (13.0, 14.0, 15.0, 16.0))
      val f = rows4 ((1.0, 0.0, 0.0, 1.0), (0.0, 1.0, 0.0, 0.0),
                     (1.0, 0.0, 1.0, 0.0), (0.0, 0.0, 0.0, 2.0))
      val () = checkMat4 "Mat4.mul e*f"
                 (rows4 ((4.0, 2.0, 3.0, 9.0), (12.0, 6.0, 7.0, 21.0),
                         (20.0, 10.0, 11.0, 33.0), (28.0, 14.0, 15.0, 45.0)), G.Mat4.mul (e, f))
      val () = checkMat4 "Mat4.mul f*e"
                 (rows4 ((14.0, 16.0, 18.0, 20.0), (5.0, 6.0, 7.0, 8.0),
                         (10.0, 12.0, 14.0, 16.0), (26.0, 28.0, 30.0, 32.0)), G.Mat4.mul (f, e))
      val () = checkMat4 "Mat4.add"
                 (rows4 ((2.0, 2.0, 3.0, 5.0), (5.0, 7.0, 7.0, 8.0),
                         (10.0, 10.0, 12.0, 12.0), (13.0, 14.0, 15.0, 18.0)), G.Mat4.add (e, f))
      val () = checkMat4 "Mat4.sub"
                 (rows4 ((0.0, 2.0, 3.0, 3.0), (5.0, 5.0, 7.0, 8.0),
                         (8.0, 10.0, 10.0, 12.0), (13.0, 14.0, 15.0, 14.0)), G.Mat4.sub (e, f))
      val () = checkMat4 "Mat4.scale"
                 (rows4 ((0.5, 0.0, 0.0, 0.5), (0.0, 0.5, 0.0, 0.0),
                         (0.5, 0.0, 0.5, 0.0), (0.0, 0.0, 0.0, 1.0)), G.Mat4.scale (0.5, f))
      val () = checkList "Mat4.toList is column-major"
                 ([1.0, 5.0, 9.0, 13.0, 2.0, 6.0, 10.0, 14.0,
                   3.0, 7.0, 11.0, 15.0, 4.0, 8.0, 12.0, 16.0], G.Mat4.toList e)
      val () = checkMat4 "Mat4.fromList" (e, G.Mat4.fromList (G.Mat4.toList e))
      val () = Harness.checkRaises "Mat4.fromList wrong length raises"
                 (fn () => G.Mat4.fromList [1.0, 2.0, 3.0, 4.0])
      val () = checkMat4 "Mat4.fromCols = transpose fromRows"
                 (G.Mat4.transpose e,
                  G.Mat4.fromCols (v4 (1.0, 2.0, 3.0, 4.0), v4 (5.0, 6.0, 7.0, 8.0),
                                   v4 (9.0, 10.0, 11.0, 12.0), v4 (13.0, 14.0, 15.0, 16.0)))
      val () = checkVec4 "Mat4.mulV"
                 (v4 (4.0, 2.0, 4.0, 2.0), G.Mat4.mulV (f, v4 (3.0, 2.0, 1.0, 1.0)))
      val () = checkClose "Mat4.det id" (1.0, G.Mat4.det G.Mat4.id)
      val () = checkClose "Mat4.det rank-2 = 0" (0.0, G.Mat4.det e)
      (* f is block triangular: det = 1*1*1*2 *)
      val () = checkClose "Mat4.det f = 2" (2.0, G.Mat4.det f)
      val () = checkClose "Mat4.det scale = product" (24.0, G.Mat4.det s)
      val () = checkClose "Mat4.det translate*scale" (24.0, G.Mat4.det (G.Mat4.mul (t, s)))
      val () = checkClose "Mat4.det swaps sign with a row swap" (~2.0,
                 G.Mat4.det (rows4 ((0.0, 1.0, 0.0, 0.0), (1.0, 0.0, 0.0, 1.0),
                                    (1.0, 0.0, 1.0, 0.0), (0.0, 0.0, 0.0, 2.0))))
      val () = checkBool "Mat4.equal same" (true, G.Mat4.equal (e, G.Mat4.fromList (G.Mat4.toList e)))
      val () = checkBool "Mat4.equal differs" (false, G.Mat4.equal (e, f))
      val () = Harness.checkString "Mat4.toString"
                 ("Mat4[0.5, 2.5, 4.5, 6.5, 1.5, 3.5, 5.5, 7.5, 2.5, 4.5, 6.5, 8.5, 3.5, 5.5, 7.5, 9.5]",
                  G.Mat4.toString (G.Mat4.fromList (List.tabulate (16, fn k =>
                    real (k div 4) + 2.0 * real (k mod 4) + 0.5))))
      val () = checkVec3 "Mat4.transformPoint divides by w"
                 (v3 (0.5, 1.0, 1.5),
                  G.Mat4.transformPoint (G.Mat4.scale (2.0, G.Mat4.id), v3 (0.5, 1.0, 1.5)))
    in () end

  (* true if the upper-left 3x3 of m has orthonormal rows and det +1 *)
  fun isRotation m =
    let
      fun r i = G.Vec3.v (List.nth (G.Mat4.toList m, i),
                          List.nth (G.Mat4.toList m, 4 + i),
                          List.nth (G.Mat4.toList m, 8 + i))
      val (a, b, c) = (r 0, r 1, r 2)
    in
      close (1.0, G.Vec3.length a) andalso close (1.0, G.Vec3.length b)
      andalso close (1.0, G.Vec3.length c)
      andalso close (0.0, G.Vec3.dot (a, b)) andalso close (0.0, G.Vec3.dot (a, c))
      andalso close (0.0, G.Vec3.dot (b, c))
      andalso G.Vec3.approx eps (c, G.Vec3.cross (a, b))
    end

  fun views () =
    let
      val _ = Harness.section "projection and view, every entry"
      (* tan 45 deg = 1: x scale 1/aspect, y scale 1, z row (f+n)/(n-f), 2fn/(n-f) *)
      val () = checkMat4 "perspective 90deg, aspect 2, near 1, far 3"
                 (rows4 ((0.5, 0.0, 0.0, 0.0), (0.0, 1.0, 0.0, 0.0),
                         (0.0, 0.0, ~2.0, ~3.0), (0.0, 0.0, ~1.0, 0.0)),
                  G.Mat4.perspective {fovy = G.radians 90.0, aspect = 2.0, near = 1.0, far = 3.0})
      val () = checkMat4 "frustum off-centre, every entry"
                 (rows4 ((0.5, 0.0, 0.5, 0.0), (0.0, 0.5, 0.0, 0.0),
                         (0.0, 0.0, ~2.0, ~3.0), (0.0, 0.0, ~1.0, 0.0)),
                  G.Mat4.frustum {left = ~1.0, right = 3.0, bottom = ~2.0, top = 2.0,
                                  near = 1.0, far = 3.0})
      val orth = G.Mat4.ortho {left = ~2.0, right = 2.0, bottom = ~1.0, top = 3.0,
                            near = 1.0, far = 5.0}
      val () = checkMat4 "ortho, every entry"
                 (rows4 ((0.5, 0.0, 0.0, 0.0), (0.0, 0.5, 0.0, ~0.5),
                         (0.0, 0.0, ~0.5, ~1.5), (0.0, 0.0, 0.0, 1.0)), orth)
      val () = checkVec3 "ortho far corner -> (1,1,1)"
                 (v3 (1.0, 1.0, 1.0), G.Mat4.transformPoint (orth, v3 (2.0, 3.0, ~5.0)))
      val () = checkVec3 "ortho near corner -> (-1,-1,-1)"
                 (v3 (~1.0, ~1.0, ~1.0), G.Mat4.transformPoint (orth, v3 (~2.0, ~1.0, ~1.0)))
      val la = G.Mat4.lookAt {eye = v3 (3.0, 0.0, 0.0), center = v3 (0.0, 0.0, 0.0),
                              up = v3 (0.0, 1.0, 0.0)}
      val () = checkMat4 "lookAt from +x, every entry"
                 (rows4 ((0.0, 0.0, ~1.0, 0.0), (0.0, 1.0, 0.0, 0.0),
                         (1.0, 0.0, 0.0, ~3.0), (0.0, 0.0, 0.0, 1.0)), la)
      val lb = G.Mat4.lookAt {eye = v3 (1.0, 2.0, 3.0), center = v3 (~2.0, 0.5, 7.0),
                              up = v3 (0.3, 1.0, ~0.2)}
      val () = Harness.check "lookAt oblique: rotation part is orthonormal, det +1" (isRotation lb)
      val () = checkVec3 "lookAt oblique: eye -> origin"
                 (G.Vec3.zero, G.Mat4.transformPoint (lb, v3 (1.0, 2.0, 3.0)))
      val dist = G.Vec3.dist (v3 (1.0, 2.0, 3.0), v3 (~2.0, 0.5, 7.0))
      val () = checkVec3 "lookAt oblique: center -> (0,0,-distance)"
                 (v3 (0.0, 0.0, ~dist), G.Mat4.transformPoint (lb, v3 (~2.0, 0.5, 7.0)))
      val upDir = G.Mat4.transformDir (lb, v3 (0.3, 1.0, ~0.2))
      val () = Harness.check "lookAt oblique: up stays in the y-z plane, y > 0"
                 (close (0.0, G.Vec3.x upDir) andalso G.Vec3.y upDir > 0.0)
    in () end

  fun quats () =
    let
      val _ = Harness.section "Quat uncovered"
      val q = G.Quat.quat (1.0, 2.0, 3.0, 4.0)
      val r = G.Quat.quat (0.5, ~1.0, 0.0, 2.0)
      val () = checkClose "Quat.w" (1.0, G.Quat.w q)
      val () = checkClose "Quat.x" (2.0, G.Quat.x q)
      val () = checkClose "Quat.y" (3.0, G.Quat.y q)
      val () = checkClose "Quat.z" (4.0, G.Quat.z q)
      val () = checkList "Quat.toList" ([1.0, 2.0, 3.0, 4.0], G.Quat.toList q)
      val () = checkQuat "Quat.add" (G.Quat.quat (1.5, 1.0, 3.0, 6.0), G.Quat.add (q, r))
      val () = checkQuat "Quat.scale" (G.Quat.quat (2.0, 4.0, 6.0, 8.0), G.Quat.scale (2.0, q))
      val () = checkClose "Quat.dot" (6.5, G.Quat.dot (q, r))
      val () = checkClose "Quat.length" (Math.sqrt 30.0, G.Quat.length q)
      val () = checkBool "Quat.equal same" (true, G.Quat.equal (q, G.Quat.quat (1.0, 2.0, 3.0, 4.0)))
      val () = checkBool "Quat.equal differs" (false, G.Quat.equal (q, r))
      val () = checkQuat "Quat.conj" (G.Quat.quat (1.0, ~2.0, ~3.0, ~4.0), G.Quat.conj q)
      (* Hamilton: i*j = k, j*i = -k *)
      val i = G.Quat.quat (0.0, 1.0, 0.0, 0.0)
      val j = G.Quat.quat (0.0, 0.0, 1.0, 0.0)
      val () = checkQuat "Quat.mul i*j = k" (G.Quat.quat (0.0, 0.0, 0.0, 1.0), G.Quat.mul (i, j))
      val () = checkQuat "Quat.mul j*i = -k" (G.Quat.quat (0.0, 0.0, 0.0, ~1.0), G.Quat.mul (j, i))
      (* (1+2i+3j+4k)(0.5-i+2k) = (0.5+2-8) + (-1+1+6)i + (1.5-4-4)j + (2+2+3)k *)
      val () = checkQuat "Quat.mul known"
                 (G.Quat.quat (~5.5, 6.0, ~6.5, 7.0), G.Quat.mul (q, r))
      val () = Harness.checkString "Quat.toString"
                 ("Quat(1.5, 0.5, ~0.25, 2.5E~7)", G.Quat.toString (G.Quat.quat (1.5, 0.5, ~0.25, 2.5E~7)))

      (* slerp between nearly opposite quaternions takes the short way: qb is
         (almost) the same rotation as qa, so the midpoint is too *)
      val qa = G.Quat.quat (1.0, 0.0, 0.0, 0.0)
      val qb = G.Quat.quat (~1.0, 1E~7, 0.0, 0.0)
      val mid = G.Quat.slerp (qa, qb, 0.5)
      val () = Harness.check "Quat.slerp near-antipodal: still (almost) no rotation"
                 (G.Vec3.approx 1E~6
                    (v3 (0.0, 1.0, 0.0), G.Quat.rotateV (mid, v3 (0.0, 1.0, 0.0))))
      val () = Harness.check "Quat.slerp near-antipodal: stays near qa"
                 (G.Quat.approx 1E~6 (qa, mid))

      (* fromMat3: one input per branch *)
      fun diag (a, b, c) = rows3 ((a, 0.0, 0.0), (0.0, b, 0.0), (0.0, 0.0, c))
      val () = checkQuat "Quat.fromMat3 identity (trace > 0)"
                 (G.Quat.id, G.Quat.fromMat3 G.Mat3.id)
      val () = checkQuat "Quat.fromMat3 half turn about x"
                 (G.Quat.quat (0.0, 1.0, 0.0, 0.0), G.Quat.fromMat3 (diag (1.0, ~1.0, ~1.0)))
      val () = checkQuat "Quat.fromMat3 half turn about y"
                 (G.Quat.quat (0.0, 0.0, 1.0, 0.0), G.Quat.fromMat3 (diag (~1.0, 1.0, ~1.0)))
      val () = checkQuat "Quat.fromMat3 half turn about z"
                 (G.Quat.quat (0.0, 0.0, 0.0, 1.0), G.Quat.fromMat3 (diag (~1.0, ~1.0, 1.0)))
      (* x -> y -> z -> x: a third of a turn about (1,1,1), trace exactly 0 *)
      val cyc = G.Mat3.fromCols (v3 (0.0, 1.0, 0.0), v3 (0.0, 0.0, 1.0), v3 (1.0, 0.0, 0.0))
      val () = checkQuat "Quat.fromMat3 trace 0"
                 (G.Quat.quat (0.5, 0.5, 0.5, 0.5), G.Quat.fromMat3 cyc)
      val () = checkQuat "Quat.fromMat3 trace 0 = fromAxisAngle"
                 (G.Quat.fromAxisAngle (v3 (1.0, 1.0, 1.0), G.radians 120.0), G.Quat.fromMat3 cyc)
    in () end

  fun run () =
    ( scalars (); vectors (); mat2 (); mat3 (); mat4 (); views (); quats () )
end
