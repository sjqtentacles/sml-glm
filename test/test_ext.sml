(* test_ext.sml -- the GLSL built-ins, option-returning forms, matrix
   accessors and conversions, 2D builders, clip-space variants and the
   quaternion additions. Expected values are worked out by hand from the
   definitions in the GLSL 4.60 specification (sections 8.3, 8.5) and the
   OpenGL projection formulas; the comment beside each gives the sum. *)

structure ExtTests =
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

  fun isNone NONE = true | isNone (SOME _) = false
  fun someVec2 name (ex, SOME ac) = checkVec2 name (ex, ac)
    | someVec2 name (_, NONE) = Harness.check name false
  fun someVec3 name (ex, SOME ac) = checkVec3 name (ex, ac)
    | someVec3 name (_, NONE) = Harness.check name false
  fun someVec4 name (ex, SOME ac) = checkVec4 name (ex, ac)
    | someVec4 name (_, NONE) = Harness.check name false
  fun someMat3 name (ex, SOME ac) = checkMat3 name (ex, ac)
    | someMat3 name (_, NONE) = Harness.check name false
  fun someMat4 name (ex, SOME ac) = checkMat4 name (ex, ac)
    | someMat4 name (_, NONE) = Harness.check name false
  fun someQuat name (ex, SOME ac) = checkQuat name (ex, ac)
    | someQuat name (_, NONE) = Harness.check name false

  val nan = 0.0 / 0.0
  val inf = 1.0 / 0.0
  val rt2 = Math.sqrt 2.0

  fun scalars () =
    let
      val _ = Harness.section "GLSL scalars"
      val () = checkClose "fract 2.75" (0.75, G.fract 2.75)
      val () = checkClose "fract ~0.25 = 0.75" (0.75, G.fract ~0.25)
      val () = checkClose "fract 3 = 0" (0.0, G.fract 3.0)
      val () = checkClose "sign positive" (1.0, G.sign 0.001)
      val () = checkClose "sign negative" (~1.0, G.sign ~7.0)
      val () = checkClose "sign zero" (0.0, G.sign 0.0)
      val () = checkClose "sign NaN = 0" (0.0, G.sign nan)
      val () = checkClose "step below edge" (0.0, G.step (2.0, 1.5))
      val () = checkClose "step at edge" (1.0, G.step (2.0, 2.0))
      val () = checkClose "step above edge" (1.0, G.step (2.0, 9.0))
      val () = checkClose "smoothstep below" (0.0, G.smoothstep (1.0, 3.0, 0.0))
      val () = checkClose "smoothstep above" (1.0, G.smoothstep (1.0, 3.0, 4.0))
      val () = checkClose "smoothstep midpoint" (0.5, G.smoothstep (1.0, 3.0, 2.0))
      (* t = 0.25: t^2 (3 - 2t) = 0.0625 * 2.5 *)
      val () = checkClose "smoothstep quarter" (0.15625, G.smoothstep (1.0, 3.0, 1.5))
      val () = checkClose "smoothstep equal edges = step (below)" (0.0, G.smoothstep (2.0, 2.0, 1.0))
      val () = checkClose "smoothstep equal edges = step (above)" (1.0, G.smoothstep (2.0, 2.0, 2.0))
    in () end

  fun vec2 () =
    let
      val _ = Harness.section "Vec2 GLSL functions"
      val a = v2 (1.5, ~2.25)
      val b = v2 (~0.5, 4.0)
      val () = checkVec2 "Vec2.one" (v2 (1.0, 1.0), G.Vec2.one)
      val () = checkVec2 "Vec2.unitX" (v2 (1.0, 0.0), G.Vec2.unitX)
      val () = checkVec2 "Vec2.unitY" (v2 (0.0, 1.0), G.Vec2.unitY)
      val () = someVec2 "Vec2.fromList" (a, G.Vec2.fromList [1.5, ~2.25])
      val () = Harness.check "Vec2.fromList wrong length = NONE"
                 (isNone (G.Vec2.fromList [1.0]) andalso isNone (G.Vec2.fromList [1.0, 2.0, 3.0]))
      val (tx, ty) = G.Vec2.toTuple a
      val () = checkClose "Vec2.toTuple" (1.5 - 2.25, tx + ty)
      val () = checkVec2 "Vec2.min" (v2 (~0.5, ~2.25), G.Vec2.min (a, b))
      val () = checkVec2 "Vec2.max" (v2 (1.5, 4.0), G.Vec2.max (a, b))
      val () = checkVec2 "Vec2.abs" (v2 (1.5, 2.25), G.Vec2.abs a)
      val () = checkVec2 "Vec2.floor" (v2 (1.0, ~3.0), G.Vec2.floor a)
      val () = checkVec2 "Vec2.ceil" (v2 (2.0, ~2.0), G.Vec2.ceil a)
      val () = checkVec2 "Vec2.fract" (v2 (0.5, 0.75), G.Vec2.fract a)
      val () = checkVec2 "Vec2.sign" (v2 (1.0, ~1.0), G.Vec2.sign a)
      val () = checkVec2 "Vec2.clamp" (v2 (1.0, ~1.0),
                 G.Vec2.clamp (a, v2 (~1.0, ~1.0), v2 (1.0, 1.0)))
      val () = checkVec2 "Vec2.map" (v2 (3.0, ~4.5), G.Vec2.map (fn x => 2.0 * x) a)
      val () = someVec2 "Vec2.normalizeOpt" (v2 (0.6, ~0.8), G.Vec2.normalizeOpt (v2 (3.0, ~4.0)))
      val () = Harness.check "Vec2.normalizeOpt zero = NONE" (isNone (G.Vec2.normalizeOpt G.Vec2.zero))
      val () = Harness.check "Vec2.normalizeOpt NaN = NONE" (isNone (G.Vec2.normalizeOpt (v2 (nan, 1.0))))
      val () = Harness.check "Vec2.normalizeOpt infinite = NONE" (isNone (G.Vec2.normalizeOpt (v2 (inf, 1.0))))
      val () = someVec2 "Vec2.normalizeOpt 1E~200 scale"
                 (v2 (0.6, 0.8), G.Vec2.normalizeOpt (v2 (3E~200, 4E~200)))
      (* a ray going down-right off a floor bounces up-right *)
      val () = checkVec2 "Vec2.reflect" (v2 (1.0, 1.0), G.Vec2.reflect (v2 (1.0, ~1.0), v2 (0.0, 1.0)))
      val () = checkVec2 "Vec2.reflect along the normal reverses"
                 (v2 (0.0, 2.0), G.Vec2.reflect (v2 (0.0, ~2.0), v2 (0.0, 1.0)))
      (* I = (s,-s), N = (0,1), eta = 0.5, s = sqrt 0.5: N.I = -s,
         k = 1 - 0.25 (1 - 0.5) = 0.875, R = 0.5 I - (-0.5 s + sqrt k) N *)
      val i2 = v2 (rt2 / 2.0, ~rt2 / 2.0)
      val () = checkVec2 "Vec2.refract into a denser medium"
                 (v2 (rt2 / 4.0, ~(Math.sqrt 0.875)), G.Vec2.refract (i2, v2 (0.0, 1.0), 0.5))
      val () = checkClose "Vec2.refract result is unit"
                 (1.0, G.Vec2.length (G.Vec2.refract (i2, v2 (0.0, 1.0), 0.5)))
      val () = checkVec2 "Vec2.refract eta 1 passes straight through"
                 (i2, G.Vec2.refract (i2, v2 (0.0, 1.0), 1.0))
      (* eta = 2: k = 1 - 4 (0.5) < 0 *)
      val () = checkVec2 "Vec2.refract total internal reflection = zero"
                 (G.Vec2.zero, G.Vec2.refract (i2, v2 (0.0, 1.0), 2.0))
      val () = checkVec2 "Vec2.faceforward keeps N when Nref.I < 0"
                 (v2 (0.0, 1.0), G.Vec2.faceforward (v2 (0.0, 1.0), v2 (1.0, ~1.0), v2 (0.0, 1.0)))
      val () = checkVec2 "Vec2.faceforward flips N when Nref.I >= 0"
                 (v2 (0.0, ~1.0), G.Vec2.faceforward (v2 (0.0, 1.0), v2 (1.0, 1.0), v2 (0.0, 1.0)))
      val () = checkClose "Vec2.angle right angle" (G.pi / 2.0, G.Vec2.angle (v2 (2.0, 0.0), v2 (0.0, 0.5)))
      val () = checkClose "Vec2.angle 45 degrees" (G.pi / 4.0, G.Vec2.angle (v2 (1.0, 0.0), v2 (3.0, 3.0)))
      val () = checkClose "Vec2.angle opposite" (G.pi, G.Vec2.angle (v2 (1.0, 0.0), v2 (~5.0, 0.0)))
      val () = checkClose "Vec2.angle with zero = 0" (0.0, G.Vec2.angle (v2 (1.0, 0.0), G.Vec2.zero))
      val () = checkVec2 "Vec2.projectOnto" (v2 (2.0, 0.0), G.Vec2.projectOnto (v2 (2.0, 3.0), v2 (5.0, 0.0)))
      val () = checkVec2 "Vec2.projectOnto zero = zero"
                 (G.Vec2.zero, G.Vec2.projectOnto (v2 (2.0, 3.0), G.Vec2.zero))
      val () = checkVec2 "Vec2.perp" (v2 (~2.0, 1.0), G.Vec2.perp (v2 (1.0, 2.0)))
      val () = checkClose "Vec2.perp is at right angles" (0.0, G.Vec2.dot (a, G.Vec2.perp a))
      val () = checkClose "Vec2.cross" (~2.0, G.Vec2.cross (v2 (1.0, 2.0), v2 (3.0, 4.0)))
      val () = checkClose "Vec2.cross (u, perp u) = |u|^2" (5.0, G.Vec2.cross (v2 (1.0, 2.0), G.Vec2.perp (v2 (1.0, 2.0))))
      val () = checkVec2 "Vec2.rotate quarter turn" (v2 (0.0, 1.0), G.Vec2.rotate (G.pi / 2.0, v2 (1.0, 0.0)))
      val () = checkVec2 "Vec2.rotate quarter turn = perp" (G.Vec2.perp a, G.Vec2.rotate (G.pi / 2.0, a))
      val () = checkVec2 "Vec2.rotate 45 degrees" (v2 (rt2 / 2.0, rt2 / 2.0), G.Vec2.rotate (G.pi / 4.0, v2 (1.0, 0.0)))
    in () end

  fun vec3 () =
    let
      val _ = Harness.section "Vec3 GLSL functions"
      val a = v3 (1.5, ~2.25, 0.0)
      val b = v3 (~0.5, 4.0, 0.5)
      val () = checkVec3 "Vec3.one" (v3 (1.0, 1.0, 1.0), G.Vec3.one)
      val () = checkVec3 "Vec3.unitX x unitY = unitZ" (G.Vec3.unitZ, G.Vec3.cross (G.Vec3.unitX, G.Vec3.unitY))
      val () = checkVec3 "Vec3.unitX/Y/Z sum to one"
                 (G.Vec3.one, G.Vec3.add (G.Vec3.unitX, G.Vec3.add (G.Vec3.unitY, G.Vec3.unitZ)))
      val () = someVec3 "Vec3.fromList" (a, G.Vec3.fromList [1.5, ~2.25, 0.0])
      val () = Harness.check "Vec3.fromList wrong length = NONE"
                 (isNone (G.Vec3.fromList []) andalso isNone (G.Vec3.fromList [1.0, 2.0]))
      val (tx, ty, tz) = G.Vec3.toTuple b
      val () = checkClose "Vec3.toTuple" (4.0, tx + ty + tz)
      val () = checkVec3 "Vec3.min" (v3 (~0.5, ~2.25, 0.0), G.Vec3.min (a, b))
      val () = checkVec3 "Vec3.max" (v3 (1.5, 4.0, 0.5), G.Vec3.max (a, b))
      val () = checkVec3 "Vec3.abs" (v3 (1.5, 2.25, 0.0), G.Vec3.abs a)
      val () = checkVec3 "Vec3.floor" (v3 (1.0, ~3.0, 0.0), G.Vec3.floor a)
      val () = checkVec3 "Vec3.ceil" (v3 (2.0, ~2.0, 0.0), G.Vec3.ceil a)
      val () = checkVec3 "Vec3.fract" (v3 (0.5, 0.75, 0.0), G.Vec3.fract a)
      val () = checkVec3 "Vec3.sign" (v3 (1.0, ~1.0, 0.0), G.Vec3.sign a)
      val () = checkVec3 "Vec3.clamp" (v3 (1.0, ~2.0, 0.25),
                 G.Vec3.clamp (a, v3 (0.0, ~2.0, 0.25), v3 (1.0, 2.0, 0.5)))
      val () = checkVec3 "Vec3.map" (v3 (2.25, 5.0625, 0.0), G.Vec3.map (fn x => x * x) a)
      val () = someVec3 "Vec3.normalizeOpt" (v3 (2.0 / 3.0, ~1.0 / 3.0, 2.0 / 3.0),
                 G.Vec3.normalizeOpt (v3 (4.0, ~2.0, 4.0)))
      val () = Harness.check "Vec3.normalizeOpt zero = NONE" (isNone (G.Vec3.normalizeOpt G.Vec3.zero))
      val () = Harness.check "Vec3.normalizeOpt NaN = NONE" (isNone (G.Vec3.normalizeOpt (v3 (0.0, nan, 0.0))))
      val n = v3 (0.0, 0.0, 1.0)
      val () = checkVec3 "Vec3.reflect" (v3 (1.0, 2.0, 3.0), G.Vec3.reflect (v3 (1.0, 2.0, ~3.0), n))
      val () = checkClose "Vec3.reflect keeps length" (G.Vec3.length b,
                 G.Vec3.length (G.Vec3.reflect (b, G.Vec3.normalize (v3 (1.0, 2.0, 2.0)))))
      (* I = (0.6,0,-0.8), eta = 0.75: N.I = -0.8, k = 1 - 0.5625 * 0.36 = 0.7975,
         R = 0.75 I - (-0.6 + sqrt k) N = (0.45, 0, -sqrt k) *)
      val i3 = v3 (0.6, 0.0, ~0.8)
      val () = checkVec3 "Vec3.refract (Snell: sin t = 0.75 * 0.6)"
                 (v3 (0.45, 0.0, ~(Math.sqrt 0.7975)), G.Vec3.refract (i3, n, 0.75))
      val () = checkVec3 "Vec3.refract head-on is undeviated"
                 (v3 (0.0, 0.0, ~1.0), G.Vec3.refract (v3 (0.0, 0.0, ~1.0), n, 0.75))
      (* eta = 2, I = (0.8,0,-0.6): k = 1 - 4 * 0.64 < 0 *)
      val () = checkVec3 "Vec3.refract total internal reflection = zero"
                 (G.Vec3.zero, G.Vec3.refract (v3 (0.8, 0.0, ~0.6), n, 2.0))
      val () = checkVec3 "Vec3.faceforward towards the viewer" (n, G.Vec3.faceforward (n, i3, n))
      val () = checkVec3 "Vec3.faceforward flips a back face"
                 (G.Vec3.neg n, G.Vec3.faceforward (n, v3 (0.6, 0.0, 0.8), n))
      val () = checkClose "Vec3.angle 45 degrees" (G.pi / 4.0, G.Vec3.angle (v3 (1.0, 0.0, 0.0), v3 (2.0, 2.0, 0.0)))
      val () = checkClose "Vec3.angle 60 degrees between face diagonals"
                 (G.pi / 3.0, G.Vec3.angle (v3 (1.0, 1.0, 0.0), v3 (0.0, 1.0, 1.0)))
      (* acos of the dot product would return 0 or 1.5E~8 here *)
      val () = Harness.check "Vec3.angle keeps precision for tiny angles"
                 (Real.abs (G.Vec3.angle (v3 (1.0, 0.0, 0.0), v3 (1.0, 1E~9, 0.0)) - 1E~9) <= 1E~15)
      val () = checkClose "Vec3.angle of huge vectors" (G.pi / 2.0,
                 G.Vec3.angle (v3 (1E200, 0.0, 0.0), v3 (0.0, 1E~200, 0.0)))
      val () = checkVec3 "Vec3.projectOnto" (v3 (0.0, 0.0, 3.0), G.Vec3.projectOnto (v3 (1.0, 2.0, 3.0), v3 (0.0, 0.0, ~7.0)))
      val rej = G.Vec3.sub (a, G.Vec3.projectOnto (a, b))
      val () = checkClose "Vec3.projectOnto leaves a remainder at right angles" (0.0, G.Vec3.dot (rej, b))
      val () = checkVec3 "Vec3.fromVec2" (v3 (1.0, 2.0, 3.0), G.Vec3.fromVec2 (v2 (1.0, 2.0), 3.0))
      val () = checkVec2 "Vec3.xy" (v2 (1.5, ~2.25), G.Vec3.xy a)
    in () end

  fun vec4 () =
    let
      val _ = Harness.section "Vec4 GLSL functions"
      val a = v4 (1.5, ~2.25, 0.0, 8.0)
      val b = v4 (~0.5, 4.0, 0.5, 8.0)
      val () = checkVec4 "Vec4.one" (v4 (1.0, 1.0, 1.0, 1.0), G.Vec4.one)
      (* folded rather than nested: three inlined 4-component adds in one
         expression exhaust Poly/ML's FP registers *)
      val () = checkVec4 "Vec4.unitX/Y/Z/W sum to one" (G.Vec4.one,
                 List.foldl G.Vec4.add G.Vec4.zero
                   [G.Vec4.unitX, G.Vec4.unitY, G.Vec4.unitZ, G.Vec4.unitW])
      val () = checkClose "Vec4.unitW" (1.0, G.Vec4.w G.Vec4.unitW)
      val () = checkClose "Vec4.unitZ" (1.0, G.Vec4.z G.Vec4.unitZ)
      val () = someVec4 "Vec4.fromList" (a, G.Vec4.fromList [1.5, ~2.25, 0.0, 8.0])
      val () = Harness.check "Vec4.fromList wrong length = NONE" (isNone (G.Vec4.fromList [1.0, 2.0, 3.0]))
      val (t1, t2, t3, t4) = G.Vec4.toTuple a
      val () = checkClose "Vec4.toTuple" (7.25, t1 + t2 + t3 + t4)
      val () = checkVec4 "Vec4.min" (v4 (~0.5, ~2.25, 0.0, 8.0), G.Vec4.min (a, b))
      val () = checkVec4 "Vec4.max" (v4 (1.5, 4.0, 0.5, 8.0), G.Vec4.max (a, b))
      val () = checkVec4 "Vec4.abs" (v4 (1.5, 2.25, 0.0, 8.0), G.Vec4.abs a)
      val () = checkVec4 "Vec4.floor" (v4 (1.0, ~3.0, 0.0, 8.0), G.Vec4.floor a)
      val () = checkVec4 "Vec4.ceil" (v4 (2.0, ~2.0, 0.0, 8.0), G.Vec4.ceil a)
      val () = checkVec4 "Vec4.fract" (v4 (0.5, 0.75, 0.0, 0.0), G.Vec4.fract a)
      val () = checkVec4 "Vec4.sign" (v4 (1.0, ~1.0, 0.0, 1.0), G.Vec4.sign a)
      val () = checkVec4 "Vec4.clamp" (v4 (1.0, ~1.0, 0.0, 1.0),
                 G.Vec4.clamp (a, v4 (~1.0, ~1.0, ~1.0, ~1.0), G.Vec4.one))
      val () = checkVec4 "Vec4.map" (v4 (2.5, ~1.25, 1.0, 9.0), G.Vec4.map (fn x => x + 1.0) a)
      val () = someVec4 "Vec4.normalizeOpt" (v4 (0.5, 0.5, ~0.5, 0.5), G.Vec4.normalizeOpt (v4 (3.0, 3.0, ~3.0, 3.0)))
      val () = Harness.check "Vec4.normalizeOpt zero = NONE" (isNone (G.Vec4.normalizeOpt G.Vec4.zero))
      val () = checkVec4 "Vec4.reflect" (v4 (1.0, 2.0, 3.0, ~4.0), G.Vec4.reflect (v4 (1.0, 2.0, 3.0, 4.0), G.Vec4.unitW))
      val () = checkVec4 "Vec4.refract head-on is undeviated"
                 (G.Vec4.neg G.Vec4.unitW, G.Vec4.refract (G.Vec4.neg G.Vec4.unitW, G.Vec4.unitW, 0.5))
      val () = checkVec4 "Vec4.faceforward" (G.Vec4.neg G.Vec4.unitX,
                 G.Vec4.faceforward (G.Vec4.unitX, G.Vec4.unitX, G.Vec4.unitX))
      val () = checkClose "Vec4.angle right angle" (G.pi / 2.0, G.Vec4.angle (G.Vec4.unitX, G.Vec4.unitW))
      (* cos = 2 / (sqrt 2 * 2) *)
      val () = checkClose "Vec4.angle 45 degrees" (G.pi / 4.0, G.Vec4.angle (v4 (1.0, 1.0, 0.0, 0.0), G.Vec4.one))
      val () = checkVec4 "Vec4.projectOnto" (v4 (0.0, ~2.25, 0.0, 0.0), G.Vec4.projectOnto (a, v4 (0.0, 3.0, 0.0, 0.0)))
      val () = checkVec4 "Vec4.fromVec3" (v4 (1.0, 2.0, 3.0, 1.0), G.Vec4.fromVec3 (v3 (1.0, 2.0, 3.0), 1.0))
      val () = checkVec3 "Vec4.xyz" (v3 (1.5, ~2.25, 0.0), G.Vec4.xyz a)
    in () end

  fun mat2 () =
    let
      val _ = Harness.section "Mat2 accessors and builders"
      val m = rows2 ((1.0, 2.0), (3.0, 4.0))
      val () = checkClose "Mat2.get (0,1)" (2.0, G.Mat2.get (m, 0, 1))
      val () = checkClose "Mat2.get (1,0)" (3.0, G.Mat2.get (m, 1, 0))
      val () = Harness.checkRaises "Mat2.get row out of range" (fn () => G.Mat2.get (m, 2, 0))
      val () = Harness.checkRaises "Mat2.get negative column" (fn () => G.Mat2.get (m, 0, ~1))
      val () = checkVec2 "Mat2.row 1" (v2 (3.0, 4.0), G.Mat2.row (m, 1))
      val () = checkVec2 "Mat2.col 1" (v2 (2.0, 4.0), G.Mat2.col (m, 1))
      val () = Harness.checkRaises "Mat2.row out of range" (fn () => G.Mat2.row (m, 2))
      val () = Harness.checkRaises "Mat2.col out of range" (fn () => G.Mat2.col (m, 2))
      val () = checkClose "Mat2.trace" (5.0, G.Mat2.trace m)
      val () = checkMat2 "Mat2.outerProduct" (rows2 ((3.0, 4.0), (6.0, 8.0)),
                 G.Mat2.outerProduct (v2 (1.0, 2.0), v2 (3.0, 4.0)))
      val () = (case G.Mat2.fromListOpt [1.0, 3.0, 2.0, 4.0] of
                  SOME x => checkMat2 "Mat2.fromListOpt" (m, x)
                | NONE => Harness.check "Mat2.fromListOpt" false)
      val () = Harness.check "Mat2.fromListOpt wrong length = NONE"
                 (isNone (G.Mat2.fromListOpt [1.0, 2.0, 3.0]) andalso isNone (G.Mat2.fromListOpt []))
      val () = checkMat2 "Mat2.rotate quarter turn" (rows2 ((0.0, ~1.0), (1.0, 0.0)), G.Mat2.rotate (G.pi / 2.0))
      val () = checkVec2 "Mat2.rotate = Vec2.rotate"
                 (G.Vec2.rotate (0.7, v2 (3.0, ~1.0)), G.Mat2.mulV (G.Mat2.rotate 0.7, v2 (3.0, ~1.0)))
      val () = checkClose "Mat2.rotate det = 1" (1.0, G.Mat2.det (G.Mat2.rotate 1.234))
      val () = checkMat2 "Mat2.rotate a * rotate b = rotate (a+b)"
                 (G.Mat2.rotate 1.0, G.Mat2.mul (G.Mat2.rotate 0.25, G.Mat2.rotate 0.75))
      val () = checkMat2 "Mat2.scaleM" (rows2 ((2.0, 0.0), (0.0, ~3.0)), G.Mat2.scaleM (v2 (2.0, ~3.0)))
    in () end

  fun mat3 () =
    let
      val _ = Harness.section "Mat3 accessors and 2D transforms"
      val m = rows3 ((1.0, 2.0, 3.0), (4.0, 5.0, 6.0), (7.0, 8.0, 10.0))
      val () = checkClose "Mat3.get (0,2)" (3.0, G.Mat3.get (m, 0, 2))
      val () = checkClose "Mat3.get (2,0)" (7.0, G.Mat3.get (m, 2, 0))
      val () = Harness.checkRaises "Mat3.get out of range" (fn () => G.Mat3.get (m, 3, 0))
      val () = Harness.checkRaises "Mat3.get column out of range" (fn () => G.Mat3.get (m, 0, 3))
      val () = checkVec3 "Mat3.row 1" (v3 (4.0, 5.0, 6.0), G.Mat3.row (m, 1))
      val () = checkVec3 "Mat3.col 2" (v3 (3.0, 6.0, 10.0), G.Mat3.col (m, 2))
      val () = Harness.checkRaises "Mat3.row out of range" (fn () => G.Mat3.row (m, ~1))
      val () = checkClose "Mat3.trace" (16.0, G.Mat3.trace m)
      val () = checkMat3 "Mat3.outerProduct"
                 (rows3 ((4.0, 5.0, 6.0), (8.0, 10.0, 12.0), (12.0, 15.0, 18.0)),
                  G.Mat3.outerProduct (v3 (1.0, 2.0, 3.0), v3 (4.0, 5.0, 6.0)))
      val () = (case G.Mat3.fromListOpt (G.Mat3.toList m) of
                  SOME x => checkMat3 "Mat3.fromListOpt" (m, x)
                | NONE => Harness.check "Mat3.fromListOpt" false)
      val () = Harness.check "Mat3.fromListOpt wrong length = NONE"
                 (isNone (G.Mat3.fromListOpt [1.0, 2.0, 3.0, 4.0]))
      val () = checkMat3 "Mat3.fromMat2"
                 (rows3 ((1.0, 2.0, 0.0), (3.0, 4.0, 0.0), (0.0, 0.0, 1.0)),
                  G.Mat3.fromMat2 (rows2 ((1.0, 2.0), (3.0, 4.0))))
      val () = checkMat2 "Mat3.toMat2" (rows2 ((1.0, 2.0), (4.0, 5.0)), G.Mat3.toMat2 m)

      val t = G.Mat3.translate (v2 (3.0, ~1.0))
      val () = checkMat3 "Mat3.translate"
                 (rows3 ((1.0, 0.0, 3.0), (0.0, 1.0, ~1.0), (0.0, 0.0, 1.0)), t)
      val () = checkVec2 "Mat3.translate moves a point" (v2 (4.0, 1.0), G.Mat3.transformPoint (t, v2 (1.0, 2.0)))
      val () = checkVec2 "Mat3.translate leaves a direction" (v2 (1.0, 2.0), G.Mat3.transformDir (t, v2 (1.0, 2.0)))
      val r = G.Mat3.rotate (G.pi / 2.0)
      val () = checkMat3 "Mat3.rotate quarter turn"
                 (rows3 ((0.0, ~1.0, 0.0), (1.0, 0.0, 0.0), (0.0, 0.0, 1.0)), r)
      val () = checkMat3 "Mat3.rotate = fromMat2 (Mat2.rotate)"
                 (G.Mat3.fromMat2 (G.Mat2.rotate 0.3), G.Mat3.rotate 0.3)
      val s = G.Mat3.scaleM (v2 (2.0, 0.5))
      val () = checkMat3 "Mat3.scaleM"
                 (rows3 ((2.0, 0.0, 0.0), (0.0, 0.5, 0.0), (0.0, 0.0, 1.0)), s)
      (* scale, then rotate, then translate: (1,2) -> (2,1) -> (-1,2) -> (2,1) *)
      val trs = G.Mat3.mul (t, G.Mat3.mul (r, s))
      val () = checkVec2 "Mat3 translate*rotate*scale on a point"
                 (v2 (2.0, 1.0), G.Mat3.transformPoint (trs, v2 (1.0, 2.0)))
      val () = checkVec2 "Mat3 translate*rotate*scale on a direction"
                 (v2 (~1.0, 2.0), G.Mat3.transformDir (trs, v2 (1.0, 2.0)))
      (* a projective matrix: w = 2 *)
      val proj = rows3 ((1.0, 0.0, 0.0), (0.0, 1.0, 0.0), (0.0, 0.0, 2.0))
      val () = checkVec2 "Mat3.transformPoint divides by w" (v2 (1.5, 2.0), G.Mat3.transformPoint (proj, v2 (3.0, 4.0)))
      val () = someVec2 "Mat3.transformPointOpt" (v2 (1.5, 2.0), G.Mat3.transformPointOpt (proj, v2 (3.0, 4.0)))
      val flat = rows3 ((1.0, 0.0, 0.0), (0.0, 1.0, 0.0), (0.0, 0.0, 0.0))
      val () = checkVec2 "Mat3.transformPoint w = 0 leaves x, y undivided"
                 (v2 (3.0, 4.0), G.Mat3.transformPoint (flat, v2 (3.0, 4.0)))
      val () = Harness.check "Mat3.transformPointOpt w = 0 = NONE"
                 (isNone (G.Mat3.transformPointOpt (flat, v2 (3.0, 4.0))))
    in () end

  fun mat4 () =
    let
      val _ = Harness.section "Mat4 accessors and conversions"
      val e = rows4 ((1.0, 2.0, 3.0, 4.0), (5.0, 6.0, 7.0, 8.0),
                     (9.0, 10.0, 11.0, 12.0), (13.0, 14.0, 15.0, 16.0))
      val () = checkClose "Mat4.get (0,3)" (4.0, G.Mat4.get (e, 0, 3))
      val () = checkClose "Mat4.get (3,0)" (13.0, G.Mat4.get (e, 3, 0))
      val () = Harness.checkRaises "Mat4.get row 4" (fn () => G.Mat4.get (e, 4, 0))
      val () = Harness.checkRaises "Mat4.get column ~1" (fn () => G.Mat4.get (e, 0, ~1))
      (* column 4 of row 0 would be a valid index into the 16 elements *)
      val () = Harness.checkRaises "Mat4.get column 4 does not wrap" (fn () => G.Mat4.get (e, 0, 4))
      val () = checkVec4 "Mat4.row 2" (v4 (9.0, 10.0, 11.0, 12.0), G.Mat4.row (e, 2))
      val () = checkVec4 "Mat4.col 1" (v4 (2.0, 6.0, 10.0, 14.0), G.Mat4.col (e, 1))
      val () = Harness.checkRaises "Mat4.row out of range" (fn () => G.Mat4.row (e, 4))
      val () = Harness.checkRaises "Mat4.col out of range" (fn () => G.Mat4.col (e, ~1))
      val () = checkClose "Mat4.trace" (34.0, G.Mat4.trace e)
      val () = checkMat4 "Mat4.outerProduct"
                 (rows4 ((5.0, 6.0, 7.0, 8.0), (10.0, 12.0, 14.0, 16.0),
                         (15.0, 18.0, 21.0, 24.0), (20.0, 24.0, 28.0, 32.0)),
                  G.Mat4.outerProduct (v4 (1.0, 2.0, 3.0, 4.0), v4 (5.0, 6.0, 7.0, 8.0)))
      val () = someMat4 "Mat4.fromListOpt" (e, G.Mat4.fromListOpt (G.Mat4.toList e))
      val () = Harness.check "Mat4.fromListOpt wrong length = NONE"
                 (isNone (G.Mat4.fromListOpt [1.0, 2.0]) andalso
                  isNone (G.Mat4.fromListOpt (List.tabulate (17, real))))
      val () = checkMat3 "Mat4.toMat3"
                 (rows3 ((1.0, 2.0, 3.0), (5.0, 6.0, 7.0), (9.0, 10.0, 11.0)), G.Mat4.toMat3 e)
      val () = checkMat4 "Mat4.fromMat3"
                 (rows4 ((1.0, 2.0, 3.0, 0.0), (5.0, 6.0, 7.0, 0.0),
                         (9.0, 10.0, 11.0, 0.0), (0.0, 0.0, 0.0, 1.0)),
                  G.Mat4.fromMat3 (G.Mat4.toMat3 e))
      val rot = G.Mat4.rotate (0.9, v3 (1.0, ~2.0, 0.5))
      val () = checkMat4 "Mat4.fromMat3 (toMat3 rotation) = rotation" (rot, G.Mat4.fromMat3 (G.Mat4.toMat3 rot))

      val _ = Harness.section "Mat4 normalMatrix, inverseAffine, shear"
      val () = someMat3 "Mat4.normalMatrix of a scale = reciprocal scale"
                 (rows3 ((0.5, 0.0, 0.0), (0.0, 0.25, 0.0), (0.0, 0.0, 0.125)),
                  G.Mat4.normalMatrix (G.Mat4.scaleM (v3 (2.0, 4.0, 8.0))))
      val () = someMat3 "Mat4.normalMatrix of a rotation = the rotation"
                 (G.Mat4.toMat3 rot, G.Mat4.normalMatrix rot)
      val () = someMat3 "Mat4.normalMatrix ignores translation"
                 (G.Mat4.toMat3 rot,
                  G.Mat4.normalMatrix (G.Mat4.mul (G.Mat4.translate (v3 (5.0, 6.0, 7.0)), rot)))
      (* a normal stays at right angles to a tangent under a non-uniform scale *)
      val model = G.Mat4.mul (rot, G.Mat4.scaleM (v3 (1.0, 3.0, 0.5)))
      val tangent = v3 (1.0, ~1.0, 0.0)
      val normal = v3 (1.0, 1.0, 2.0)
      val () = (case G.Mat4.normalMatrix model of
                  SOME nm => checkClose "Mat4.normalMatrix keeps normals at right angles"
                               (0.0, G.Vec3.dot (G.Mat3.mulV (nm, normal),
                                                 G.Mat4.transformDir (model, tangent)))
                | NONE => Harness.check "Mat4.normalMatrix keeps normals at right angles" false)
      val () = Harness.check "Mat4.normalMatrix singular = NONE"
                 (isNone (G.Mat4.normalMatrix (G.Mat4.scaleM (v3 (1.0, 0.0, 1.0)))))

      val trs = G.Mat4.mul (G.Mat4.translate (v3 (1.0, ~2.0, 3.0)), model)
      val () = (case (G.Mat4.inverseAffine trs, G.Mat4.inverse trs) of
                  (SOME a, SOME b) => checkMat4 "Mat4.inverseAffine = inverse" (b, a)
                | _ => Harness.check "Mat4.inverseAffine = inverse" false)
      val () = (case G.Mat4.inverseAffine trs of
                  SOME a => checkMat4 "Mat4.inverseAffine: m * inv = id" (G.Mat4.id, G.Mat4.mul (trs, a))
                | NONE => Harness.check "Mat4.inverseAffine: m * inv = id" false)
      val () = someMat4 "Mat4.inverseAffine of a translation"
                 (G.Mat4.translate (v3 (~1.0, 2.0, ~3.0)),
                  G.Mat4.inverseAffine (G.Mat4.translate (v3 (1.0, ~2.0, 3.0))))
      val () = Harness.check "Mat4.inverseAffine of a projection = NONE"
                 (isNone (G.Mat4.inverseAffine
                    (G.Mat4.perspective {fovy = 1.0, aspect = 1.0, near = 1.0, far = 10.0})))
      val () = Harness.check "Mat4.inverseAffine singular = NONE"
                 (isNone (G.Mat4.inverseAffine (G.Mat4.scaleM (v3 (1.0, 1.0, 0.0)))))

      val sh = G.Mat4.shear {xy = 2.0, xz = 0.0, yx = 0.0, yz = 0.0, zx = 0.0, zy = 0.5}
      val () = checkVec3 "Mat4.shear" (v3 (1.0 + 2.0 * 2.0, 2.0, 3.0 + 0.5 * 2.0),
                 G.Mat4.transformPoint (sh, v3 (1.0, 2.0, 3.0)))
      val () = checkClose "Mat4.shear keeps volume" (1.0, G.Mat4.det sh)
      val () = checkMat4 "Mat4.shear all zero = id" (G.Mat4.id,
                 G.Mat4.shear {xy = 0.0, xz = 0.0, yx = 0.0, yz = 0.0, zx = 0.0, zy = 0.0})
      val full = G.Mat4.shear {xy = 1.0, xz = 2.0, yx = 3.0, yz = 4.0, zx = 5.0, zy = 6.0}
      val () = checkVec3 "Mat4.shear every coefficient"
                 (v3 (1.0 + 10.0 + 200.0, 3.0 + 10.0 + 400.0, 5.0 + 60.0 + 100.0),
                  G.Mat4.transformPoint (full, v3 (1.0, 10.0, 100.0)))

      val () = someVec3 "Mat4.transformPointOpt" (v3 (2.0, 0.0, 6.0),
                 G.Mat4.transformPointOpt (G.Mat4.translate (v3 (1.0, ~2.0, 3.0)), v3 (1.0, 2.0, 3.0)))
      val persp = G.Mat4.perspective {fovy = G.radians 90.0, aspect = 1.0, near = 1.0, far = 3.0}
      (* w = -z: a point in the plane of the eye has no image *)
      val () = Harness.check "Mat4.transformPointOpt w = 0 = NONE"
                 (isNone (G.Mat4.transformPointOpt (persp, v3 (1.0, 2.0, 0.0))))
      val () = checkVec3 "Mat4.transformPoint w = 0 returns x, y, z undivided"
                 (v3 (1.0, 2.0, ~3.0), G.Mat4.transformPoint (persp, v3 (1.0, 2.0, 0.0)))
      val () = someVec3 "Mat4.transformPointOpt divides by w" (v3 (0.5, 1.0, 0.0),
                 G.Mat4.transformPointOpt (persp, v3 (0.75, 1.5, ~1.5)))
    in () end

  fun clip () =
    let
      val _ = Harness.section "clip-space and handedness variants"
      val args = {fovy = G.radians 90.0, aspect = 2.0, near = 1.0, far = 3.0}
      val flipZ = G.Mat4.scaleM (v3 (1.0, 1.0, ~1.0))
      (* depth row: f/(n-f) = -1.5, fn/(n-f) = -1.5 *)
      val pzo = G.Mat4.perspectiveZO args
      val () = checkMat4 "perspectiveZO, every entry"
                 (rows4 ((0.5, 0.0, 0.0, 0.0), (0.0, 1.0, 0.0, 0.0),
                         (0.0, 0.0, ~1.5, ~1.5), (0.0, 0.0, ~1.0, 0.0)), pzo)
      val () = checkVec3 "perspectiveZO near plane -> depth 0"
                 (v3 (0.0, 0.0, 0.0), G.Mat4.transformPoint (pzo, v3 (0.0, 0.0, ~1.0)))
      val () = checkVec3 "perspectiveZO far corner -> (1,1,1)"
                 (v3 (1.0, 1.0, 1.0), G.Mat4.transformPoint (pzo, v3 (6.0, 3.0, ~3.0)))
      val () = checkVec3 "perspective (GL) near plane -> depth ~1, for contrast"
                 (v3 (0.0, 0.0, ~1.0), G.Mat4.transformPoint (G.Mat4.perspective args, v3 (0.0, 0.0, ~1.0)))
      val plh = G.Mat4.perspectiveLH args
      val () = checkMat4 "perspectiveLH, every entry"
                 (rows4 ((0.5, 0.0, 0.0, 0.0), (0.0, 1.0, 0.0, 0.0),
                         (0.0, 0.0, 2.0, ~3.0), (0.0, 0.0, 1.0, 0.0)), plh)
      val () = checkMat4 "perspectiveLH = perspective with z negated"
                 (G.Mat4.mul (G.Mat4.perspective args, flipZ), plh)
      val () = checkVec3 "perspectiveLH near plane (+z) -> depth ~1"
                 (v3 (0.0, 0.0, ~1.0), G.Mat4.transformPoint (plh, v3 (0.0, 0.0, 1.0)))
      val () = checkVec3 "perspectiveLH far plane (+z) -> depth 1"
                 (v3 (0.0, 0.0, 1.0), G.Mat4.transformPoint (plh, v3 (0.0, 0.0, 3.0)))

      val inf = G.Mat4.infinitePerspective {fovy = G.radians 90.0, aspect = 2.0, near = 1.0}
      val () = checkMat4 "infinitePerspective, every entry"
                 (rows4 ((0.5, 0.0, 0.0, 0.0), (0.0, 1.0, 0.0, 0.0),
                         (0.0, 0.0, ~1.0, ~2.0), (0.0, 0.0, ~1.0, 0.0)), inf)
      val () = checkVec3 "infinitePerspective near plane -> depth ~1"
                 (v3 (0.0, 0.0, ~1.0), G.Mat4.transformPoint (inf, v3 (0.0, 0.0, ~1.0)))
      val () = Harness.check "infinitePerspective: depth -> 1 far away"
                 (Real.abs (G.Vec3.z (G.Mat4.transformPoint (inf, v3 (0.0, 0.0, ~1E12))) - 1.0) <= 1E~9)
      val () = Harness.check "infinitePerspective = perspective with far = 1E15"
                 (G.Mat4.approx 1E~9
                    (G.Mat4.perspective {fovy = G.radians 90.0, aspect = 2.0, near = 1.0, far = 1E15}, inf))

      val () = checkMat4 "perspectiveFov = perspective for the same aspect"
                 (G.Mat4.perspective {fovy = 1.1, aspect = 800.0 / 600.0, near = 0.5, far = 40.0},
                  G.Mat4.perspectiveFov {fov = 1.1, width = 800.0, height = 600.0, near = 0.5, far = 40.0})

      val box = {left = ~2.0, right = 2.0, bottom = ~1.0, top = 3.0, near = 1.0, far = 5.0}
      val ozo = G.Mat4.orthoZO box
      (* depth row: -1/(f-n) = -0.25, -n/(f-n) = -0.25 *)
      val () = checkMat4 "orthoZO, every entry"
                 (rows4 ((0.5, 0.0, 0.0, 0.0), (0.0, 0.5, 0.0, ~0.5),
                         (0.0, 0.0, ~0.25, ~0.25), (0.0, 0.0, 0.0, 1.0)), ozo)
      val () = checkVec3 "orthoZO near corner -> (-1,-1,0)"
                 (v3 (~1.0, ~1.0, 0.0), G.Mat4.transformPoint (ozo, v3 (~2.0, ~1.0, ~1.0)))
      val () = checkVec3 "orthoZO far corner -> (1,1,1)"
                 (v3 (1.0, 1.0, 1.0), G.Mat4.transformPoint (ozo, v3 (2.0, 3.0, ~5.0)))
      val olh = G.Mat4.orthoLH box
      val () = checkMat4 "orthoLH = ortho with z negated" (G.Mat4.mul (G.Mat4.ortho box, flipZ), olh)
      val () = checkVec3 "orthoLH far corner (+z) -> (1,1,1)"
                 (v3 (1.0, 1.0, 1.0), G.Mat4.transformPoint (olh, v3 (2.0, 3.0, 5.0)))
      val () = checkMat4 "ortho2D = ortho with near ~1, far 1"
                 (G.Mat4.ortho {left = 0.0, right = 800.0, bottom = 600.0, top = 0.0, near = ~1.0, far = 1.0},
                  G.Mat4.ortho2D {left = 0.0, right = 800.0, bottom = 600.0, top = 0.0})
      val () = checkVec3 "ortho2D pixel (200,150) of 800x600, y down"
                 (v3 (~0.5, 0.5, 0.0),
                  G.Mat4.transformPoint (G.Mat4.ortho2D {left = 0.0, right = 800.0, bottom = 600.0, top = 0.0},
                                         v3 (200.0, 150.0, 0.0)))

      val fr = {left = ~1.0, right = 3.0, bottom = ~2.0, top = 2.0, near = 1.0, far = 3.0}
      val fzo = G.Mat4.frustumZO fr
      val () = checkMat4 "frustumZO, every entry"
                 (rows4 ((0.5, 0.0, 0.5, 0.0), (0.0, 0.5, 0.0, 0.0),
                         (0.0, 0.0, ~1.5, ~1.5), (0.0, 0.0, ~1.0, 0.0)), fzo)
      val () = checkVec3 "frustumZO near corners -> depth 0"
                 (v3 (1.0, 1.0, 0.0), G.Mat4.transformPoint (fzo, v3 (3.0, 2.0, ~1.0)))
      val () = checkVec3 "frustumZO far plane -> depth 1"
                 (v3 (~1.0, ~1.0, 1.0), G.Mat4.transformPoint (fzo, v3 (~3.0, ~6.0, ~3.0)))
      val () = checkMat4 "frustumZO symmetric = perspectiveZO"
                 (G.Mat4.perspectiveZO {fovy = G.radians 90.0, aspect = 2.0, near = 1.0, far = 3.0},
                  G.Mat4.frustumZO {left = ~2.0, right = 2.0, bottom = ~1.0, top = 1.0, near = 1.0, far = 3.0})
      (* GL and ZO differ only in depth: z_zo = (z_gl + 1) / 2 *)
      val pt = v3 (0.3, ~0.4, ~2.2)
      val gl = G.Mat4.transformPoint (G.Mat4.frustum fr, pt)
      val zo = G.Mat4.transformPoint (fzo, pt)
      val () = checkVec3 "frustumZO depth = (GL depth + 1) / 2"
                 (v3 (G.Vec3.x gl, G.Vec3.y gl, (G.Vec3.z gl + 1.0) / 2.0), zo)

      val _ = Harness.section "pickMatrix, lookAtOpt, lookAtLH"
      val vp = {x = 0.0, y = 0.0, width = 800.0, height = 600.0}
      val () = checkMat4 "pickMatrix of the whole viewport = id" (G.Mat4.id,
                 G.Mat4.pickMatrix {center = v2 (400.0, 300.0), delta = v2 (800.0, 600.0), viewport = vp})
      (* the lower-left quarter, NDC [-1,0]^2, is stretched over [-1,1]^2 *)
      val pick = G.Mat4.pickMatrix {center = v2 (200.0, 150.0), delta = v2 (400.0, 300.0), viewport = vp}
      val () = checkMat4 "pickMatrix lower-left quarter, every entry"
                 (rows4 ((2.0, 0.0, 0.0, 1.0), (0.0, 2.0, 0.0, 1.0),
                         (0.0, 0.0, 1.0, 0.0), (0.0, 0.0, 0.0, 1.0)), pick)
      val () = checkVec3 "pickMatrix region centre -> origin"
                 (v3 (0.0, 0.0, 0.25), G.Mat4.transformPoint (pick, v3 (~0.5, ~0.5, 0.25)))
      val off = G.Mat4.pickMatrix {center = v2 (110.0, 220.0), delta = v2 (20.0, 40.0),
                                   viewport = {x = 100.0, y = 200.0, width = 200.0, height = 100.0}}
      (* window (100..120, 200..240) is NDC x in [-1,-0.8], y in [-1,-0.2] *)
      val () = checkVec3 "pickMatrix with a viewport origin: low corner"
                 (v3 (~1.0, ~1.0, 0.0), G.Mat4.transformPoint (off, v3 (~1.0, ~1.0, 0.0)))
      val () = checkVec3 "pickMatrix with a viewport origin: high corner"
                 (v3 (1.0, 1.0, 0.0), G.Mat4.transformPoint (off, v3 (~0.8, ~0.2, 0.0)))
      val () = checkMat4 "pickMatrix zero delta = id" (G.Mat4.id,
                 G.Mat4.pickMatrix {center = v2 (1.0, 1.0), delta = v2 (0.0, 5.0), viewport = vp})

      val cam = {eye = v3 (1.0, 2.0, 3.0), center = v3 (~2.0, 0.5, 7.0), up = v3 (0.0, 1.0, 0.0)}
      val () = someMat4 "lookAtOpt = lookAt on good input" (G.Mat4.lookAt cam, G.Mat4.lookAtOpt cam)
      val () = Harness.check "lookAtOpt eye = center = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = v3 (1.0, 2.0, 3.0), center = v3 (1.0, 2.0, 3.0),
                                            up = v3 (0.0, 1.0, 0.0)}))
      val () = Harness.check "lookAtOpt straight down = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = v3 (0.0, 5.0, 0.0), center = G.Vec3.zero,
                                            up = v3 (0.0, 1.0, 0.0)}))
      val () = Harness.check "lookAtOpt up antiparallel = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = G.Vec3.zero, center = v3 (1.0, 1.0, 0.0),
                                            up = v3 (~3.0, ~3.0, 0.0)}))
      val () = Harness.check "lookAtOpt zero up = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = G.Vec3.zero, center = v3 (1.0, 1.0, 0.0), up = G.Vec3.zero}))
      val () = Harness.check "lookAtOpt NaN up = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = G.Vec3.zero, center = v3 (1.0, 1.0, 0.0), up = v3 (nan, 1.0, 0.0)}))
      val () = Harness.check "lookAtOpt up 1E~6 off parallel = SOME"
                 (Option.isSome (G.Mat4.lookAtOpt {eye = G.Vec3.zero, center = v3 (0.0, 0.0, ~1.0),
                                                   up = v3 (0.0, 1E~6, 1.0)}))

      val lh = G.Mat4.lookAtLH cam
      val () = checkMat4 "lookAtLH = lookAt with x and z rows negated"
                 (G.Mat4.mul (G.Mat4.scaleM (v3 (~1.0, 1.0, ~1.0)), G.Mat4.lookAt cam), lh)
      val dist = G.Vec3.dist (#eye cam, #center cam)
      val () = checkVec3 "lookAtLH: center -> (0,0,+distance)"
                 (v3 (0.0, 0.0, dist), G.Mat4.transformPoint (lh, #center cam))
      val () = checkVec3 "lookAtLH: eye -> origin" (G.Vec3.zero, G.Mat4.transformPoint (lh, #eye cam))
      val () = checkClose "lookAtLH is a rotation (det +1)" (1.0, G.Mat4.det lh)
      (* camera at the origin looking down +z with y up: the identity *)
      val () = checkMat4 "lookAtLH down +z = id" (G.Mat4.id,
                 G.Mat4.lookAtLH {eye = G.Vec3.zero, center = v3 (0.0, 0.0, 4.0), up = v3 (0.0, 1.0, 0.0)})
      val () = checkMat4 "lookAt down -z = id" (G.Mat4.id,
                 G.Mat4.lookAt {eye = G.Vec3.zero, center = v3 (0.0, 0.0, ~4.0), up = v3 (0.0, 1.0, 0.0)})
    in () end

  fun projection () =
    let
      val _ = Harness.section "projectOpt, unprojectOpt, unprojectWith, ZO forms"
      val vp = {x = 10.0, y = 20.0, width = 800.0, height = 600.0}
      val view = G.Mat4.lookAt {eye = v3 (0.0, 0.0, 5.0), center = G.Vec3.zero, up = v3 (0.0, 1.0, 0.0)}
      val pargs = {fovy = G.radians 60.0, aspect = 4.0 / 3.0, near = 1.0, far = 20.0}
      val proj = G.Mat4.perspective pargs
      val projZO = G.Mat4.perspectiveZO pargs
      val p = v3 (0.4, ~0.7, 1.1)
      val win = G.project {obj = p, model = view, proj = proj, viewport = vp}
      val () = someVec3 "projectOpt = project" (win, G.projectOpt {obj = p, model = view, proj = proj, viewport = vp})
      val () = someVec3 "unprojectOpt (project p) = p"
                 (p, G.unprojectOpt {win = win, model = view, proj = proj, viewport = vp})
      val () = someVec3 "projectOpt: view centre -> viewport centre"
                 (v3 (410.0, 320.0, 0.5 * (1.0 + (21.0 / ~19.0 * ~5.0 + 40.0 / ~19.0) / 5.0)),
                  G.projectOpt {obj = G.Vec3.zero, model = view, proj = proj, viewport = vp})
      (* the eye itself has w = 0 *)
      val atEye = {obj = v3 (0.3, 0.2, 5.0), model = view, proj = proj, viewport = vp}
      val () = Harness.check "projectOpt at the eye plane = NONE" (isNone (G.projectOpt atEye))
      val () = checkVec3 "project at the eye plane = zero (the sentinel)" (G.Vec3.zero, G.project atEye)
      val flat = G.Mat4.scaleM (v3 (1.0, 1.0, 0.0))
      val sing = {win = v3 (400.0, 300.0, 0.5), model = G.Mat4.id, proj = flat, viewport = vp}
      val () = Harness.check "unprojectOpt singular = NONE" (isNone (G.unprojectOpt sing))
      val () = checkVec3 "unproject singular = zero (the sentinel)" (G.Vec3.zero, G.unproject sing)
      (* a real answer that happens to be the origin is still SOME *)
      val originWin = G.project {obj = G.Vec3.zero, model = view, proj = proj, viewport = vp}
      val () = someVec3 "unprojectOpt tells the origin from a failure"
                 (G.Vec3.zero, G.unprojectOpt {win = originWin, model = view, proj = proj, viewport = vp})

      val () = (case G.Mat4.inverse (G.Mat4.mul (proj, view)) of
                  NONE => Harness.check "unprojectWith = unprojectOpt" false
                | SOME inv =>
                    ( someVec3 "unprojectWith = unprojectOpt" (p, G.unprojectWith inv {win = win, viewport = vp})
                    ; someVec3 "unprojectWith reuses the inverse for a second point"
                        (v3 (~1.0, 2.0, ~3.0),
                         G.unprojectWith inv
                           {win = G.project {obj = v3 (~1.0, 2.0, ~3.0), model = view, proj = proj, viewport = vp},
                            viewport = vp}) ))
      val () = Harness.check "unprojectWith a singular matrix = NONE"
                 (isNone (G.unprojectWith (G.Mat4.scale (0.0, G.Mat4.id)) {win = win, viewport = vp}))

      val winZO = G.projectZO {obj = p, model = view, proj = projZO, viewport = vp}
      val () = (case winZO of
                  SOME w =>
                    ( checkClose "projectZO x = project x" (G.Vec3.x win, G.Vec3.x w)
                    ; checkClose "projectZO y = project y" (G.Vec3.y win, G.Vec3.y w)
                    ; someVec3 "unprojectZO (projectZO p) = p"
                        (p, G.unprojectZO {win = w, model = view, proj = projZO, viewport = vp})
                    ; (case G.Mat4.inverse (G.Mat4.mul (projZO, view)) of
                         SOME inv => someVec3 "unprojectWithZO = unprojectZO"
                                       (p, G.unprojectWithZO inv {win = w, viewport = vp})
                       | NONE => Harness.check "unprojectWithZO = unprojectZO" false) )
                | NONE => Harness.check "projectZO" false)
      val () = someVec3 "projectZO near plane -> depth 0" (v3 (410.0, 320.0, 0.0),
                 G.projectZO {obj = v3 (0.0, 0.0, 4.0), model = view, proj = projZO, viewport = vp})
      val () = someVec3 "projectZO far plane -> depth 1" (v3 (410.0, 320.0, 1.0),
                 G.projectZO {obj = v3 (0.0, 0.0, ~15.0), model = view, proj = projZO, viewport = vp})
      val () = someVec3 "projectOpt (GL) near plane -> depth 0 too" (v3 (410.0, 320.0, 0.0),
                 G.projectOpt {obj = v3 (0.0, 0.0, 4.0), model = view, proj = proj, viewport = vp})
      val () = Harness.check "projectZO at the eye plane = NONE"
                 (isNone (G.projectZO {obj = v3 (0.0, 0.0, 5.0), model = view, proj = projZO, viewport = vp}))
      val () = Harness.check "unprojectZO singular = NONE"
                 (isNone (G.unprojectZO sing))
    in () end

  fun quats () =
    let
      val _ = Harness.section "Quat additions"
      val q = G.Quat.quat (1.0, 2.0, 3.0, 4.0)
      val r = G.Quat.quat (0.5, ~1.0, 0.0, 2.0)
      val zero = G.Quat.quat (0.0, 0.0, 0.0, 0.0)
      val () = checkQuat "Quat.neg" (G.Quat.quat (~1.0, ~2.0, ~3.0, ~4.0), G.Quat.neg q)
      val () = checkQuat "Quat.sub" (G.Quat.quat (0.5, 3.0, 3.0, 2.0), G.Quat.sub (q, r))
      val () = checkClose "Quat.lengthSq" (30.0, G.Quat.lengthSq q)
      val () = someQuat "Quat.normalizeOpt" (G.Quat.quat (0.5, 0.5, ~0.5, 0.5),
                 G.Quat.normalizeOpt (G.Quat.quat (2.0, 2.0, ~2.0, 2.0)))
      val () = Harness.check "Quat.normalizeOpt zero = NONE" (isNone (G.Quat.normalizeOpt zero))
      val () = checkQuat "Quat.normalize zero = id (the sentinel)" (G.Quat.id, G.Quat.normalize zero)
      val () = Harness.check "Quat.normalizeOpt NaN = NONE"
                 (isNone (G.Quat.normalizeOpt (G.Quat.quat (nan, 0.0, 0.0, 1.0))))

      (* conj q / 30 *)
      val () = someQuat "Quat.inverse known"
                 (G.Quat.quat (1.0 / 30.0, ~2.0 / 30.0, ~3.0 / 30.0, ~4.0 / 30.0), G.Quat.inverse q)
      val () = (case G.Quat.inverse q of
                  SOME qi => ( checkQuat "Quat.inverse: q * inv = id" (G.Quat.id, G.Quat.mul (q, qi))
                             ; checkQuat "Quat.inverse: inv * q = id" (G.Quat.id, G.Quat.mul (qi, q)) )
                | NONE => Harness.check "Quat.inverse" false)
      val unitQ = G.Quat.fromAxisAngle (v3 (1.0, ~2.0, 0.5), 1.3)
      val () = someQuat "Quat.inverse of a unit quaternion = conj" (G.Quat.conj unitQ, G.Quat.inverse unitQ)
      val () = Harness.check "Quat.inverse zero = NONE" (isNone (G.Quat.inverse zero))
      val () = (case G.Quat.inverse (G.Quat.scale (1E200, q)) of
                  SOME qi => checkQuat "Quat.inverse at 1E200 scale" (G.Quat.id,
                               G.Quat.mul (G.Quat.scale (1E200, q), qi))
                | NONE => Harness.check "Quat.inverse at 1E200 scale" false)

      val () = checkMat3 "Quat.toMat3 = upper-left of toMat4" (G.Mat4.toMat3 (G.Quat.toMat4 unitQ), G.Quat.toMat3 unitQ)
      val () = checkMat3 "Quat.toMat3 quarter turn about z"
                 (G.Mat3.fromRows (v3 (0.0, ~1.0, 0.0), v3 (1.0, 0.0, 0.0), v3 (0.0, 0.0, 1.0)),
                  G.Quat.toMat3 (G.Quat.fromAxisAngle (v3 (0.0, 0.0, 1.0), G.pi / 2.0)))
      val () = checkVec3 "Quat.toMat3 agrees with rotateV"
                 (G.Quat.rotateV (unitQ, v3 (1.0, 2.0, 3.0)), G.Mat3.mulV (G.Quat.toMat3 unitQ, v3 (1.0, 2.0, 3.0)))
      val () = checkQuat "Quat.fromMat3 (toMat3 q) = q" (unitQ, G.Quat.fromMat3 (G.Quat.toMat3 unitQ))
      val () = checkQuat "Quat.fromMat4 (toMat4 q) = q" (unitQ, G.Quat.fromMat4 (G.Quat.toMat4 unitQ))
      val () = checkQuat "Quat.fromMat4 ignores translation" (unitQ,
                 G.Quat.fromMat4 (G.Mat4.mul (G.Mat4.translate (v3 (9.0, 8.0, 7.0)), G.Quat.toMat4 unitQ)))

      val ax = G.Vec3.normalize (v3 (1.0, ~2.0, 0.5))
      val () = checkClose "Quat.angle" (1.3, G.Quat.angle unitQ)
      val () = checkVec3 "Quat.axis" (ax, G.Quat.axis unitQ)
      val (ax', an') = G.Quat.toAxisAngle unitQ
      val () = checkQuat "Quat.fromAxisAngle (toAxisAngle q) = q" (unitQ, G.Quat.fromAxisAngle (ax', an'))
      val () = checkClose "Quat.angle of id = 0" (0.0, G.Quat.angle G.Quat.id)
      val () = checkVec3 "Quat.axis of id = +z" (v3 (0.0, 0.0, 1.0), G.Quat.axis G.Quat.id)
      val () = checkClose "Quat.angle half turn" (G.pi, G.Quat.angle (G.Quat.quat (0.0, 0.0, 1.0, 0.0)))
      val () = checkClose "Quat.angle ignores length" (1.3, G.Quat.angle (G.Quat.scale (7.0, unitQ)))
      (* ~q is the same rotation, reported the long way round the other axis *)
      val () = checkClose "Quat.angle of ~q = 2 pi - angle q" (2.0 * G.pi - 1.3, G.Quat.angle (G.Quat.neg unitQ))
      val () = checkVec3 "Quat.axis of ~q = opposite axis" (G.Vec3.neg ax, G.Quat.axis (G.Quat.neg unitQ))
      val (nax, nan') = G.Quat.toAxisAngle (G.Quat.neg unitQ)
      val () = checkVec3 "Quat.toAxisAngle of ~q is still the same rotation"
                 (G.Quat.rotateV (unitQ, v3 (1.0, 2.0, 3.0)),
                  G.Quat.rotateV (G.Quat.fromAxisAngle (nax, nan'), v3 (1.0, 2.0, 3.0)))
      val () = Harness.check "Quat.angle keeps precision for tiny rotations"
                 (Real.abs (G.Quat.angle (G.Quat.fromAxisAngle (v3 (0.0, 1.0, 0.0), 1E~9)) - 1E~9) <= 1E~15)

      val y0 = G.Quat.id
      val y90 = G.Quat.fromAxisAngle (v3 (0.0, 1.0, 0.0), G.pi / 2.0)
      val () = checkQuat "Quat.nlerp t=0" (y0, G.Quat.nlerp (y0, y90, 0.0))
      val () = checkQuat "Quat.nlerp t=1" (y90, G.Quat.nlerp (y0, y90, 1.0))
      val () = checkQuat "Quat.nlerp midpoint = slerp midpoint"
                 (G.Quat.slerp (y0, y90, 0.5), G.Quat.nlerp (y0, y90, 0.5))
      val () = checkClose "Quat.nlerp is unit" (1.0, G.Quat.length (G.Quat.nlerp (y0, y90, 0.3)))
      val () = checkQuat "Quat.nlerp takes the short way" (G.Quat.nlerp (y0, y90, 0.3),
                 G.Quat.nlerp (y0, G.Quat.neg y90, 0.3))
      val () = Harness.check "Quat.nlerp stays within 1 degree of slerp over 90 degrees"
                 (Real.abs (G.Quat.angle (G.Quat.nlerp (y0, y90, 0.25))
                            - G.Quat.angle (G.Quat.slerp (y0, y90, 0.25))) < G.radians 1.0)

      val _ = Harness.section "Quat.fromTo, lookRotation"
      fun maps name (a, b) =
        checkVec3 name (G.Vec3.normalize b, G.Quat.rotateV (G.Quat.fromTo (a, b), G.Vec3.normalize a))
      val () = checkQuat "Quat.fromTo x -> y = quarter turn about z"
                 (G.Quat.fromAxisAngle (v3 (0.0, 0.0, 1.0), G.pi / 2.0),
                  G.Quat.fromTo (v3 (1.0, 0.0, 0.0), v3 (0.0, 1.0, 0.0)))
      val () = maps "Quat.fromTo general" (v3 (1.0, 2.0, 3.0), v3 (~2.0, 0.5, 1.0))
      val () = maps "Quat.fromTo ignores lengths" (v3 (100.0, 200.0, 300.0), v3 (~0.02, 0.005, 0.01))
      val () = checkQuat "Quat.fromTo of lengths = fromTo of directions"
                 (G.Quat.fromTo (v3 (1.0, 2.0, 3.0), v3 (~2.0, 0.5, 1.0)),
                  G.Quat.fromTo (v3 (100.0, 200.0, 300.0), v3 (~0.02, 0.005, 0.01)))
      val () = checkQuat "Quat.fromTo (a, a) = id" (G.Quat.id, G.Quat.fromTo (v3 (1.0, 2.0, 3.0), v3 (2.0, 4.0, 6.0)))
      (* shortest arc: the axis is at right angles to both *)
      val ft = G.Quat.fromTo (v3 (1.0, 2.0, 3.0), v3 (~2.0, 0.5, 1.0))
      val () = checkClose "Quat.fromTo axis is at right angles to a" (0.0, G.Vec3.dot (G.Quat.axis ft, v3 (1.0, 2.0, 3.0)))
      val () = checkClose "Quat.fromTo axis is at right angles to b" (0.0, G.Vec3.dot (G.Quat.axis ft, v3 (~2.0, 0.5, 1.0)))
      val () = checkClose "Quat.fromTo angle = angle between"
                 (G.Vec3.angle (v3 (1.0, 2.0, 3.0), v3 (~2.0, 0.5, 1.0)), G.Quat.angle ft)
      val () = maps "Quat.fromTo opposite along x" (v3 (1.0, 0.0, 0.0), v3 (~1.0, 0.0, 0.0))
      val () = maps "Quat.fromTo opposite along y" (v3 (0.0, 1.0, 0.0), v3 (0.0, ~1.0, 0.0))
      val () = maps "Quat.fromTo opposite along z" (v3 (0.0, 0.0, 1.0), v3 (0.0, 0.0, ~1.0))
      val () = maps "Quat.fromTo opposite, oblique" (v3 (1.0, 2.0, 3.0), v3 (~2.0, ~4.0, ~6.0))
      val () = checkClose "Quat.fromTo opposite is a half turn"
                 (G.pi, G.Quat.angle (G.Quat.fromTo (v3 (1.0, 2.0, 3.0), v3 (~1.0, ~2.0, ~3.0))))
      val () = checkClose "Quat.fromTo opposite is unit"
                 (1.0, G.Quat.length (G.Quat.fromTo (v3 (1.0, 2.0, 3.0), v3 (~1.0, ~2.0, ~3.0))))
      val () = maps "Quat.fromTo 1E~9 short of opposite" (v3 (1.0, 0.0, 0.0), v3 (~1.0, 1E~9, 0.0))
      val () = maps "Quat.fromTo 1E~4 short of opposite" (v3 (1.0, 0.0, 0.0), v3 (~1.0, 1E~4, 0.0))
      val () = maps "Quat.fromTo 2E~3 short of opposite" (v3 (1.0, 0.0, 0.0), v3 (~1.0, 0.0, 2E~3))
      val () = checkQuat "Quat.fromTo zero vector = id" (G.Quat.id, G.Quat.fromTo (G.Vec3.zero, v3 (1.0, 0.0, 0.0)))
      val () = checkQuat "Quat.fromTo to zero vector = id" (G.Quat.id, G.Quat.fromTo (v3 (1.0, 0.0, 0.0), G.Vec3.zero))

      val up = v3 (0.0, 1.0, 0.0)
      val () = checkQuat "Quat.lookRotation down -z = id"
                 (G.Quat.id, G.Quat.lookRotation {forward = v3 (0.0, 0.0, ~3.0), up = up})
      val lr = G.Quat.lookRotation {forward = v3 (2.0, 0.0, 0.0), up = up}
      val () = checkVec3 "Quat.lookRotation: -z -> forward" (v3 (1.0, 0.0, 0.0), G.Quat.rotateV (lr, v3 (0.0, 0.0, ~1.0)))
      val () = checkVec3 "Quat.lookRotation: +y stays up" (up, G.Quat.rotateV (lr, up))
      val fwd = v3 (~3.0, ~1.5, 4.0)
      val lo = G.Quat.lookRotation {forward = fwd, up = up}
      val () = checkVec3 "Quat.lookRotation oblique: -z -> forward"
                 (G.Vec3.normalize fwd, G.Quat.rotateV (lo, v3 (0.0, 0.0, ~1.0)))
      val () = checkClose "Quat.lookRotation is unit" (1.0, G.Quat.length lo)
      val () = checkClose "Quat.lookRotation oblique: +x stays level" (0.0, G.Vec3.y (G.Quat.rotateV (lo, v3 (1.0, 0.0, 0.0))))
      val () = Harness.check "Quat.lookRotation oblique: +y leans up" (G.Vec3.y (G.Quat.rotateV (lo, up)) > 0.0)
      (* the camera orientation is the inverse of the view rotation *)
      val () = checkMat4 "Quat.lookRotation = inverse of lookAt's rotation"
                 (G.Mat4.lookAt {eye = G.Vec3.zero, center = fwd, up = up}, G.Quat.toMat4 (G.Quat.conj lo))
      val straightUp = G.Quat.lookRotation {forward = up, up = up}
      val () = checkVec3 "Quat.lookRotation forward parallel to up still points forward"
                 (up, G.Quat.rotateV (straightUp, v3 (0.0, 0.0, ~1.0)))
      val () = checkMat4 "Quat.lookRotation parallel up matches lookAt's fallback"
                 (G.Mat4.lookAt {eye = G.Vec3.zero, center = up, up = up}, G.Quat.toMat4 (G.Quat.conj straightUp))
      val () = checkQuat "Quat.lookRotation zero forward = id"
                 (G.Quat.id, G.Quat.lookRotation {forward = G.Vec3.zero, up = up})
    in () end

  (* Regression tests for the findings of the independent review. *)
  fun review () =
    let
      val _ = Harness.section "review: Quat.fromTo is the shortest arc up to opposite"
      (* a = +y and b = t short of ~y in the y-z plane: a x b = (sin t, 0, 0),
         so the shortest arc is a turn of pi - t about +x. *)
      val ya = v3 (0.0, 1.0, 0.0)
      fun short t = G.Quat.fromTo (ya, v3 (0.0, ~(Math.cos t), Math.sin t))
      fun arcCase (label, t) =
        let val q = short t
        in
          checkClose ("fromTo " ^ label ^ " short of opposite: angle = pi - t") (G.pi - t, G.Quat.angle q);
          checkVec3 ("fromTo " ^ label ^ " short of opposite: axis is a x b") (v3 (1.0, 0.0, 0.0), G.Quat.axis q);
          checkVec3 ("fromTo " ^ label ^ " short of opposite: the axis stays fixed")
            (v3 (1.0, 0.0, 0.0), G.Quat.rotateV (q, v3 (1.0, 0.0, 0.0)));
          checkVec3 ("fromTo " ^ label ^ " short of opposite: a lands on b")
            (v3 (0.0, ~(Math.cos t), Math.sin t), G.Quat.rotateV (q, ya))
        end
      val () = List.app arcCase
                 [("2.0", 2.0), ("1.0", 1.0), ("1.42E~3", 1.42E~3), ("1.40E~3", 1.40E~3),
                  ("1E~5", 1E~5), ("1E~6", 1E~6), ("1E~7", 1E~7)]
      (* closer than that the direction of a x b is resolved to fewer than nine
         digits, so only the angle and the landing point are pinned *)
      val tiny = short 1E~12
      val () = checkClose "fromTo 1E~12 short of opposite: angle" (G.pi - 1E~12, G.Quat.angle tiny)
      val () = checkVec3 "fromTo 1E~12 short of opposite: a lands on b"
                 (v3 (0.0, ~(Math.cos 1E~12), Math.sin 1E~12), G.Quat.rotateV (tiny, ya))
      val () = Harness.check "fromTo does not jump where the near-opposite form used to take over"
                 (G.Quat.approx 1E~4 (short 1.42E~3, short 1.40E~3))
      (* the two forms now meet at 120 degrees (t = pi/3 short of opposite) *)
      val () = Harness.check "fromTo does not jump at 120 degrees"
                 (G.Quat.approx 1E~8 (short (G.pi / 3.0 + 1E~9), short (G.pi / 3.0 - 1E~9)))
      val back = G.Quat.fromTo (v3 (1.0, 2.0, 3.0), v3 (~1.0, ~2.0, ~3.0))
      val () = checkClose "fromTo exactly opposite: axis at right angles to a"
                 (0.0, G.Vec3.dot (G.Quat.axis back, G.Vec3.normalize (v3 (1.0, 2.0, 3.0))))

      val _ = Harness.section "review: Vec min and max on signed zeros and NaN"
      fun neg0 x = Real.== (x, 0.0) andalso Real.signBit x
      fun pos0 x = Real.== (x, 0.0) andalso not (Real.signBit x)
      (* GLSL: min (x, y) = y < x ? y : x, so equal arguments give the first *)
      val zn = [0.0, ~0.0, 0.0, ~0.0] and nz = [~0.0, 0.0, ~0.0, 0.0]
      fun firstWins xs = ListPair.all (fn (x, z) => Real.signBit x = Real.signBit z andalso Real.== (x, 0.0)) (xs, zn)
      fun take n xs = List.take (xs, n)
      fun v2l xs = valOf (G.Vec2.fromList (take 2 xs))
      fun v3l xs = valOf (G.Vec3.fromList (take 3 xs))
      fun v4l xs = valOf (G.Vec4.fromList xs)
      val () = Harness.check "Vec2.min (0, ~0) against (~0, 0) keeps the first argument's zeros"
                 (firstWins (G.Vec2.toList (G.Vec2.min (v2l zn, v2l nz))))
      val () = Harness.check "Vec2.max (0, ~0) against (~0, 0) keeps the first argument's zeros"
                 (firstWins (G.Vec2.toList (G.Vec2.max (v2l zn, v2l nz))))
      val () = Harness.check "Vec3.min keeps the first argument's zeros"
                 (firstWins (G.Vec3.toList (G.Vec3.min (v3l zn, v3l nz))))
      val () = Harness.check "Vec3.max keeps the first argument's zeros"
                 (firstWins (G.Vec3.toList (G.Vec3.max (v3l zn, v3l nz))))
      val () = Harness.check "Vec4.min keeps the first argument's zeros"
                 (firstWins (G.Vec4.toList (G.Vec4.min (v4l zn, v4l nz))))
      val () = Harness.check "Vec4.max keeps the first argument's zeros"
                 (firstWins (G.Vec4.toList (G.Vec4.max (v4l zn, v4l nz))))
      val () = Harness.check "Vec2.min zero signs, component by component"
                 (let val m = G.Vec2.min (v2 (0.0, ~0.0), v2 (~0.0, 0.0))
                  in pos0 (G.Vec2.x m) andalso neg0 (G.Vec2.y m) end)
      (* y < x is false when either is NaN, so the first argument comes back *)
      val mn = G.Vec2.min (v2 (nan, 1.0), v2 (1.0, nan))
      val mx = G.Vec2.max (v2 (nan, 1.0), v2 (1.0, nan))
      val () = Harness.check "Vec2.min (NaN, 1) = NaN, as GLSL's y < x ? y : x" (Real.isNan (G.Vec2.x mn))
      val () = checkClose "Vec2.min (1, NaN) = 1" (1.0, G.Vec2.y mn)
      val () = Harness.check "Vec2.max (NaN, 1) = NaN, as GLSL's x < y ? y : x" (Real.isNan (G.Vec2.x mx))
      val () = checkClose "Vec2.max (1, NaN) = 1" (1.0, G.Vec2.y mx)
      val m3 = G.Vec3.min (v3 (nan, 1.0, 5.0), v3 (1.0, nan, 2.0))
      val () = Harness.check "Vec3.min with NaN gives the first argument there"
                 (Real.isNan (G.Vec3.x m3) andalso close (1.0, G.Vec3.y m3) andalso close (2.0, G.Vec3.z m3))
      val m4 = G.Vec4.max (v4 (nan, 1.0, 5.0, ~inf), v4 (1.0, nan, 7.0, inf))
      val () = Harness.check "Vec4.max with NaN gives the first argument there"
                 (Real.isNan (G.Vec4.x m4) andalso close (1.0, G.Vec4.y m4) andalso close (7.0, G.Vec4.z m4)
                  andalso Real.== (inf, G.Vec4.w m4))

      val _ = Harness.section "review: option forms never return NaN or infinity"
      val vp = {x = 0.0, y = 0.0, width = 800.0, height = 600.0}
      val () = Harness.check "Mat4.transformPointOpt: NaN translation, finite w = NONE"
                 (isNone (G.Mat4.transformPointOpt (G.Mat4.translate (v3 (nan, 0.0, 0.0)), v3 (1.0, 2.0, 3.0))))
      val () = Harness.check "Mat4.transformPointOpt: infinite translation = NONE"
                 (isNone (G.Mat4.transformPointOpt (G.Mat4.translate (v3 (0.0, inf, 0.0)), v3 (1.0, 2.0, 3.0))))
      val () = Harness.check "Mat4.transformPointOpt: overflowing result = NONE"
                 (isNone (G.Mat4.transformPointOpt (G.Mat4.scaleM (v3 (1E200, 1.0, 1.0)), v3 (1E200, 2.0, 3.0))))
      val () = Harness.check "Mat4.transformPointOpt: large but finite result is kept"
                 (case G.Mat4.transformPointOpt (G.Mat4.scaleM (v3 (1E150, 1.0, 1.0)), v3 (1E150, 2.0, 3.0)) of
                    SOME p => close (1.0, G.Vec3.x p / 1E300) andalso close (2.0, G.Vec3.y p)
                              andalso close (3.0, G.Vec3.z p)
                  | NONE => false)
      val () = Harness.check "Mat3.transformPointOpt: NaN and infinity outside the w row = NONE"
                 (isNone (G.Mat3.transformPointOpt
                            (G.Mat3.fromList [1.6, inf, 1.0, ~0.0, nan, 3.4, 0.8, 1.2, ~2.7], v2 (~1.7, ~1.0))))
      val () = Harness.check "Mat3.transformPointOpt: NaN translation = NONE"
                 (isNone (G.Mat3.transformPointOpt (G.Mat3.translate (v2 (nan, 0.0)), v2 (1.0, 2.0))))
      val nanRow1 = G.Mat4.fromList [1.0,0.0,0.0,0.0, 0.0,nan,0.0,0.0, 0.0,0.0,1.0,0.0, 0.0,0.0,0.0,1.0]
      val win = {win = v3 (1.0, 2.0, 0.5), viewport = vp}
      val () = Harness.check "unprojectWith: NaN in row 1 of the inverse = NONE" (isNone (G.unprojectWith nanRow1 win))
      val () = Harness.check "unprojectWithZO: NaN in row 1 of the inverse = NONE" (isNone (G.unprojectWithZO nanRow1 win))
      val () = Harness.check "unprojectWith: finite inverse is still SOME"
                 (not (isNone (G.unprojectWith G.Mat4.id win)))
      val nanModel = G.Mat4.translate (v3 (0.0, nan, 0.0))
      fun pArgs m = {obj = v3 (1.0, 2.0, 3.0), model = m, proj = G.Mat4.id, viewport = vp}
      val () = Harness.check "projectOpt: NaN y with finite w = NONE" (isNone (G.projectOpt (pArgs nanModel)))
      val () = Harness.check "projectZO: NaN y with finite w = NONE" (isNone (G.projectZO (pArgs nanModel)))
      val () = Harness.check "projectOpt: finite input is still SOME" (not (isNone (G.projectOpt (pArgs G.Mat4.id))))
      val () = Harness.check "projectOpt: infinite viewport = NONE"
                 (isNone (G.projectOpt {obj = v3 (1.0, 2.0, 3.0), model = G.Mat4.id, proj = G.Mat4.id,
                                        viewport = {x = 0.0, y = 0.0, width = inf, height = 600.0}}))
      val () = Harness.check "unprojectOpt: NaN window coordinate = NONE"
                 (isNone (G.unprojectOpt {win = v3 (nan, 2.0, 0.5), model = G.Mat4.id, proj = G.Mat4.id, viewport = vp}))
      val () = Harness.check "unprojectZO: infinite window coordinate = NONE"
                 (isNone (G.unprojectZO {win = v3 (1.0, inf, 0.5), model = G.Mat4.id, proj = G.Mat4.id, viewport = vp}))
      (* finite and non-zero, but the true inverse 1E310 is out of range *)
      val () = Harness.check "Quat.inverse of 1E~310: the inverse overflows = NONE"
                 (isNone (G.Quat.inverse (G.Quat.quat (1E~310, 0.0, 0.0, 0.0))))
      val small = G.Quat.quat (3E~300, 0.0, 4E~300, 0.0)
      val () = Harness.check "Quat.inverse of a 5E~300-long quaternion is still SOME and inverts it"
                 (case G.Quat.inverse small of
                    SOME i => G.Quat.approx eps (G.Quat.id, G.Quat.mul (small, i))
                  | NONE => false)
      val () = Harness.check "Quat.inverse with a NaN component = NONE"
                 (isNone (G.Quat.inverse (G.Quat.quat (1.0, nan, 0.0, 0.0))))
      val () = Harness.check "Mat4.inverseAffine: NaN translation = NONE"
                 (isNone (G.Mat4.inverseAffine (G.Mat4.translate (v3 (nan, 0.0, 0.0)))))
      val () = Harness.check "Mat4.inverseAffine: infinite translation = NONE"
                 (isNone (G.Mat4.inverseAffine (G.Mat4.translate (v3 (0.0, 0.0, inf)))))
      val () = Harness.check "Mat4.normalMatrix: NaN in the 3x3 block = NONE"
                 (isNone (G.Mat4.normalMatrix (G.Mat4.scaleM (v3 (1.0, nan, 1.0)))))
      val far = {eye = v3 (1.7E308, 1.7E308, 1.7E308), center = G.Vec3.zero, up = v3 (0.0, 1.0, 0.0)}
      val () = Harness.check "lookAt from 1.7E308 away has an infinite translation"
                 (not (List.all Real.isFinite (G.Mat4.toList (G.Mat4.lookAt far))))
      val () = Harness.check "lookAtOpt from 1.7E308 away = NONE" (isNone (G.Mat4.lookAtOpt far))
      val () = Harness.check "lookAtOpt: NaN eye = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = v3 (nan, 0.0, 5.0), center = G.Vec3.zero, up = v3 (0.0, 1.0, 0.0)}))
      val () = Harness.check "lookAtOpt: eye = center at the origin = NONE"
                 (isNone (G.Mat4.lookAtOpt {eye = G.Vec3.zero, center = G.Vec3.zero, up = v3 (0.0, 1.0, 0.0)}))
      val () = Harness.check "Vec3.normalizeOpt: one NaN component = NONE" (isNone (G.Vec3.normalizeOpt (v3 (1.0, nan, 0.0))))
      val () = Harness.check "Vec4.normalizeOpt: one infinite component = NONE"
                 (isNone (G.Vec4.normalizeOpt (v4 (1.0, 0.0, inf, 0.0))))
      val () = Harness.check "Quat.normalizeOpt: one NaN component = NONE"
                 (isNone (G.Quat.normalizeOpt (G.Quat.quat (1.0, 0.0, 0.0, nan))))

      val _ = Harness.section "review: fract, smoothstep, faceforward boundaries"
      val () = Harness.check "fract ~1E~20 is below 1" (G.fract ~1E~20 < 1.0)
      val () = checkClose "fract ~1E~20 is the largest real below 1" (1.0, G.fract ~1E~20)
      val () = Harness.check "fract ~1E~300 is below 1" (G.fract ~1E~300 < 1.0)
      val () = Harness.check "fract of the largest real below 1 is itself"
                 (Real.== (G.fract (Real.nextAfter (1.0, 0.0)), Real.nextAfter (1.0, 0.0)))
      val () = Harness.check "fract ~0.0 = 0" (Real.== (0.0, G.fract ~0.0))
      val () = Harness.check "fract NaN = NaN" (Real.isNan (G.fract nan))
      val () = Harness.check "fract infinity = NaN" (Real.isNan (G.fract inf))
      val () = Harness.check "Vec2.fract of tiny negatives is below 1"
                 (List.all (fn x => x >= 0.0 andalso x < 1.0) (G.Vec2.toList (G.Vec2.fract (v2 (~1E~20, ~0.0)))))
      val () = Harness.check "Vec3.fract of tiny negatives is below 1"
                 (List.all (fn x => x >= 0.0 andalso x < 1.0) (G.Vec3.toList (G.Vec3.fract (v3 (~1E~20, ~1E~30, 2.5)))))
      val () = Harness.check "Vec4.fract of tiny negatives is below 1"
                 (List.all (fn x => x >= 0.0 andalso x < 1.0) (G.Vec4.toList (G.Vec4.fract (v4 (~1E~20, ~1E~17, ~2.5, 7.0)))))

      fun ss (label, args, expected) = checkClose ("smoothstep " ^ label) (expected, G.smoothstep args)
      val () = List.app ss
                 [ ("(~inf, inf, 0) = 1/2",            (~inf, inf, 0.0), 0.5)
                 , ("(~inf, inf, 1E300) = 1/2",        (~inf, inf, 1E300), 0.5)
                 , ("(~inf, inf, ~inf) = 0",           (~inf, inf, ~inf), 0.0)
                 , ("(~inf, inf, inf) = 1",            (~inf, inf, inf), 1.0)
                 , ("(inf, ~inf, 3) = 1/2",            (inf, ~inf, 3.0), 0.5)
                 , ("(inf, ~inf, inf) = 0",            (inf, ~inf, inf), 0.0)
                 , ("(~inf, 1, 0) = 1",                (~inf, 1.0, 0.0), 1.0)
                 , ("(~inf, 1, 2) = 1",                (~inf, 1.0, 2.0), 1.0)
                 , ("(~inf, 1, ~inf) = 0",             (~inf, 1.0, ~inf), 0.0)
                 , ("(0, inf, 5) = 0",                 (0.0, inf, 5.0), 0.0)
                 , ("(0, inf, ~1) = 0",                (0.0, inf, ~1.0), 0.0)
                 , ("(0, inf, inf) = 1",               (0.0, inf, inf), 1.0)
                 , ("(inf, 0, 5) = 1, reversed",       (inf, 0.0, 5.0), 1.0)
                 , ("(inf, 0, inf) = 0, reversed",     (inf, 0.0, inf), 0.0)
                 , ("(1, ~inf, 0) = 0, reversed",      (1.0, ~inf, 0.0), 0.0)
                 , ("(inf, inf, 1) = step",            (inf, inf, 1.0), 0.0)
                 , ("(inf, inf, inf) = step",          (inf, inf, inf), 1.0)
                   (* edge1 - edge0 overflows: t = 1/2 and 3/4 *)
                 , ("(~1E308, 1E308, 0) = 1/2",        (~1E308, 1E308, 0.0), 0.5)
                 , ("(~1E308, 1E308, 5E307) = 27/32",  (~1E308, 1E308, 5E307), 0.84375)
                 , ("(1E308, ~1E308, 5E307) = 5/32",   (1E308, ~1E308, 5E307), 0.15625)
                 , ("(~1E308, 1E308, inf) = 1",        (~1E308, 1E308, inf), 1.0)
                 , ("(~1E308, 1E308, ~inf) = 0",       (~1E308, 1E308, ~inf), 0.0)
                   (* reversed finite edges fall: t = 3/4 *)
                 , ("(1, 0, 0.25) = 27/32, reversed",  (1.0, 0.0, 0.25), 0.84375)
                 , ("(0, 1, inf) = 1",                 (0.0, 1.0, inf), 1.0)
                 , ("(0, 1, ~inf) = 0",                (0.0, 1.0, ~inf), 0.0) ]
      val () = Harness.check "smoothstep NaN edge = NaN" (Real.isNan (G.smoothstep (nan, 1.0, 0.0)))
      val () = Harness.check "smoothstep NaN edge with an infinite one = NaN" (Real.isNan (G.smoothstep (nan, inf, 0.0)))
      val () = Harness.check "smoothstep NaN x between infinite edges = NaN" (Real.isNan (G.smoothstep (0.0, inf, nan)))
      val () = Harness.check "smoothstep NaN x = NaN" (Real.isNan (G.smoothstep (0.0, 1.0, nan)))

      (* Nref . I = 0 is not "< 0", so N is flipped *)
      val () = checkVec2 "Vec2.faceforward Nref.I = 0 flips N"
                 (v2 (~1.0, ~2.0), G.Vec2.faceforward (v2 (1.0, 2.0), v2 (1.0, 0.0), v2 (0.0, 1.0)))
      val () = checkVec3 "Vec3.faceforward Nref.I = 0 flips N"
                 (v3 (~1.0, ~2.0, ~3.0), G.Vec3.faceforward (v3 (1.0, 2.0, 3.0), v3 (1.0, 0.0, 0.0), v3 (0.0, 1.0, 0.0)))
      val () = checkVec3 "Vec3.faceforward zero I flips N"
                 (v3 (~1.0, ~2.0, ~3.0), G.Vec3.faceforward (v3 (1.0, 2.0, 3.0), G.Vec3.zero, v3 (0.0, 1.0, 0.0)))
      val () = checkVec4 "Vec4.faceforward Nref.I = 0 flips N"
                 (v4 (~1.0, ~2.0, ~3.0, ~4.0),
                  G.Vec4.faceforward (v4 (1.0, 2.0, 3.0, 4.0), v4 (1.0, 0.0, 0.0, 0.0), v4 (0.0, 0.0, 0.0, 1.0)))
      val () = checkVec3 "Vec3.faceforward Nref.I just below 0 keeps N"
                 (v3 (1.0, 2.0, 3.0), G.Vec3.faceforward (v3 (1.0, 2.0, 3.0), v3 (1.0, ~1E~300, 0.0), v3 (0.0, 1.0, 0.0)))

      (* toAxisAngle gives the equivalent rotation with an angle in [0, 2 pi],
         not necessarily the axis and angle that were put in *)
      val (ax, an) = G.Quat.toAxisAngle (G.Quat.fromAxisAngle (v3 (1.0, 2.0, 2.0), ~1.0))
      val () = checkVec3 "toAxisAngle of a negative angle: the axis comes back negated"
                 (v3 (~1.0 / 3.0, ~2.0 / 3.0, ~2.0 / 3.0), ax)
      val () = checkClose "toAxisAngle of a negative angle: the angle comes back positive" (1.0, an)
      val q7 = G.Quat.fromAxisAngle (v3 (1.0, 2.0, 2.0), 7.0)
      val (ax7, an7) = G.Quat.toAxisAngle q7
      val () = checkClose "toAxisAngle of angle 7: 4 pi - 7 about the negated axis" (4.0 * G.pi - 7.0, an7)
      val () = checkVec3 "toAxisAngle of angle 7: negated axis" (v3 (~1.0 / 3.0, ~2.0 / 3.0, ~2.0 / 3.0), ax7)
      val () = checkQuat "fromAxisAngle (toAxisAngle q) = q for angle 7" (q7, G.Quat.fromAxisAngle (ax7, an7))
    in () end

  fun run () =
    ( scalars (); vec2 (); vec3 (); vec4 (); mat2 (); mat3 (); mat4 ()
    ; clip (); projection (); quats (); review () )
end
