(* test_props.sml -- property tests over pseudo-random inputs, and reference
   matrices checked against the OpenGL formulas.

   The inputs come from a 32-bit linear congruential generator (the constants
   1664525 and 1013904223 are the ones given in Numerical Recipes, 2nd ed.,
   section 7.1) run in Word32, so both compilers see the same sequence. Each
   property is one check: it passes only if every trial passed, and a failure
   reports how many trials did not. *)

structure PropTests =
struct
  structure G = Glm
  open Support

  val trials = 200

  val seed = ref (0wx2F6E2B1 : Word32.word)
  fun reseed () = seed := 0wx2F6E2B1
  fun next () =
    ( seed := Word32.+ (Word32.* (!seed, 0w1664525), 0w1013904223)
    ; !seed )
  (* uniform in [-1, 1), from the top 24 bits *)
  fun rnd () =
    real (Word32.toInt (Word32.>> (next (), 0w8))) / 8388608.0 - 1.0
  fun rndIn (lo, hi) = lo + (hi - lo) * (rnd () + 1.0) / 2.0
  fun rndList n = List.tabulate (n, fn _ => rnd ())

  fun rv2 () = let val a = rnd () val b = rnd () in G.Vec2.v (a, b) end
  fun rv3 () = let val a = rnd () val b = rnd () val c = rnd () in G.Vec3.v (a, b, c) end
  fun rv4 () =
    let val a = rnd () val b = rnd () val c = rnd () val d = rnd ()
    in G.Vec4.v (a, b, c, d) end
  (* a direction that is safely non-zero *)
  fun rdir () =
    let val v = rv3 () in if G.Vec3.length v < 0.1 then rdir () else v end
  fun runit () = G.Vec3.normalize (rdir ())
  fun rquat () = G.Quat.fromAxisAngle (rdir (), rndIn (~3.0, 3.0))

  fun rm2 () = G.Mat2.fromList (rndList 4)
  fun rm3 () = G.Mat3.fromList (rndList 9)
  fun rm4 () = G.Mat4.fromList (rndList 16)
  (* Well conditioned: a random matrix plus a multiple of the identity. Built
     element by element: `Mat3.add (m, Mat3.scale (4.0, Mat3.id))` inlines to
     more live reals than Poly/ML's code generator has FP registers for
     ("asFPReg raised while compiling"). *)
  fun dominant (n, d) =
    List.tabulate (n * n, fn k => rnd () + (if k mod (n + 1) = 0 then d else 0.0))
  fun rm2' () = G.Mat2.fromList (dominant (2, 3.0))
  fun rm3' () = G.Mat3.fromList (dominant (3, 4.0))
  fun rm4' () = G.Mat4.fromList (dominant (4, 5.0))

  (* Calls through a ref cannot be inlined. Poly/ML otherwise inlines the
     nine reals of one Mat3 operation into the next and runs out of FP
     registers, as above. *)
  fun opaque (f : 'a -> 'b) : 'a -> 'b = let val r = ref f in fn x => (!r) x end
  val settle3 : G.Mat3.t -> G.Mat3.t = opaque (fn m => m)
  val det3 : G.Mat3.t -> real = opaque G.Mat3.det
  val mulV3 : G.Mat3.t * G.Vec3.t -> G.Vec3.t = opaque G.Mat3.mulV

  (* run `trial` `trials` times; one check for the lot *)
  fun forAll name (trial : unit -> bool) =
    let
      fun go (0, bad) = bad
        | go (n, bad) = go (n - 1, if trial () then bad else bad + 1)
      val bad = go (trials, 0)
    in
      Harness.checkInt (name ^ " (" ^ Int.toString trials ^ " trials, failures)") (0, bad)
    end

  fun relClose (a, b) =
    Real.abs (a - b) <= 1E~9 * Real.max (1.0, Real.max (Real.abs a, Real.abs b))

  (* determinant by cofactor expansion along row 0, written from the textbook
     definition over an element function, independent of the library's *)
  fun detOracle (n, e : int * int -> real) : real =
    if n = 1 then e (0, 0)
    else
      let
        fun minor j (r, c) = e (r + 1, if c < j then c else c + 1)
        fun term j =
          (if j mod 2 = 0 then 1.0 else ~1.0) * e (0, j) * detOracle (n - 1, minor j)
        fun sum (j, acc) = if j = n then acc else sum (j + 1, acc + term j)
      in
        sum (0, 0.0)
      end

  fun matrices () =
    let
      val _ = Harness.section "matrix properties"
      val () = reseed ()
      val () = forAll "Mat2: M * inverse M = I and inverse M * M = I" (fn () =>
                 let val m = rm2' () in
                   case G.Mat2.inverse m of
                     SOME i => G.Mat2.approx eps (G.Mat2.id, G.Mat2.mul (m, i))
                               andalso G.Mat2.approx eps (G.Mat2.id, G.Mat2.mul (i, m))
                   | NONE => false
                 end)
      val () = forAll "Mat3: M * inverse M = I and inverse M * M = I" (fn () =>
                 let val m = rm3' () in
                   case G.Mat3.inverse m of
                     SOME i => G.Mat3.approx eps (G.Mat3.id, G.Mat3.mul (m, i))
                               andalso G.Mat3.approx eps (G.Mat3.id, G.Mat3.mul (i, m))
                   | NONE => false
                 end)
      val () = forAll "Mat4: M * inverse M = I and inverse M * M = I" (fn () =>
                 let val m = rm4' () in
                   case G.Mat4.inverse m of
                     SOME i => G.Mat4.approx eps (G.Mat4.id, G.Mat4.mul (m, i))
                               andalso G.Mat4.approx eps (G.Mat4.id, G.Mat4.mul (i, m))
                   | NONE => false
                 end)
      val () = forAll "Mat2: det (A*B) = det A * det B" (fn () =>
                 let val a = rm2' () val b = rm2 ()
                 in relClose (G.Mat2.det a * G.Mat2.det b, G.Mat2.det (G.Mat2.mul (a, b))) end)
      val () = forAll "Mat3: det (A*B) = det A * det B" (fn () =>
                 let val a = rm3' () val b = rm3 () val ab = settle3 (G.Mat3.mul (a, b))
                 in relClose (det3 a * det3 b, det3 ab) end)
      val () = forAll "Mat4: det (A*B) = det A * det B" (fn () =>
                 let val a = rm4' () val b = rm4 ()
                 in relClose (G.Mat4.det a * G.Mat4.det b, G.Mat4.det (G.Mat4.mul (a, b))) end)
      val () = forAll "Mat2: transpose (A*B) = transpose B * transpose A" (fn () =>
                 let val a = rm2 () val b = rm2 ()
                 in G.Mat2.approx eps (G.Mat2.transpose (G.Mat2.mul (a, b)),
                                       G.Mat2.mul (G.Mat2.transpose b, G.Mat2.transpose a)) end)
      val () = forAll "Mat3: transpose (A*B) = transpose B * transpose A" (fn () =>
                 let val a = rm3 () val b = rm3 ()
                 in G.Mat3.approx eps (G.Mat3.transpose (G.Mat3.mul (a, b)),
                                       G.Mat3.mul (G.Mat3.transpose b, G.Mat3.transpose a)) end)
      val () = forAll "Mat4: transpose (A*B) = transpose B * transpose A" (fn () =>
                 let val a = rm4 () val b = rm4 ()
                 in G.Mat4.approx eps (G.Mat4.transpose (G.Mat4.mul (a, b)),
                                       G.Mat4.mul (G.Mat4.transpose b, G.Mat4.transpose a)) end)
      val () = forAll "Mat2.det = cofactor oracle" (fn () =>
                 let val m = rm2 ()
                 in close (detOracle (2, fn (r, c) => G.Mat2.get (m, r, c)), G.Mat2.det m) end)
      val () = forAll "Mat3.det = cofactor oracle" (fn () =>
                 let val m = rm3 ()
                 in close (detOracle (3, fn (r, c) => G.Mat3.get (m, r, c)), G.Mat3.det m) end)
      val () = forAll "Mat4.det = cofactor oracle" (fn () =>
                 let val m = rm4' ()
                 in relClose (detOracle (4, fn (r, c) => G.Mat4.get (m, r, c)), G.Mat4.det m) end)
      val () = forAll "Mat4: (A*B)*C = A*(B*C)" (fn () =>
                 let val a = rm4 () val b = rm4 () val c = rm4 ()
                 in G.Mat4.approx eps (G.Mat4.mul (G.Mat4.mul (a, b), c),
                                       G.Mat4.mul (a, G.Mat4.mul (b, c))) end)
      val () = forAll "Mat4: (A*B) v = A (B v)" (fn () =>
                 let val a = rm4 () val b = rm4 () val v = rv4 ()
                 in G.Vec4.approx eps (G.Mat4.mulV (G.Mat4.mul (a, b), v),
                                       G.Mat4.mulV (a, G.Mat4.mulV (b, v))) end)
      val () = forAll "Mat3: (A*B) v = A (B v)" (fn () =>
                 let val a = rm3 () val b = rm3 () val v = rv3 ()
                     val ab = settle3 (G.Mat3.mul (a, b))
                 in G.Vec3.approx eps (mulV3 (ab, v), mulV3 (a, mulV3 (b, v))) end)
      val () = forAll "Mat2: (A*B) v = A (B v)" (fn () =>
                 let val a = rm2 () val b = rm2 () val v = rv2 ()
                 in G.Vec2.approx eps (G.Mat2.mulV (G.Mat2.mul (a, b), v),
                                       G.Mat2.mulV (a, G.Mat2.mulV (b, v))) end)
      val () = forAll "Mat4: row i of M = col i of transpose M; get agrees" (fn () =>
                 let val m = rm4 ()
                     fun ok i = G.Vec4.equal (G.Mat4.row (m, i), G.Mat4.col (G.Mat4.transpose m, i))
                                andalso Real.== (G.Mat4.get (m, i, 3 - i), G.Vec4.w (G.Mat4.col (G.Mat4.transpose m, 3 - i))
                                                                           * 0.0 + G.Mat4.get (G.Mat4.transpose m, 3 - i, i))
                 in ok 0 andalso ok 1 andalso ok 2 andalso ok 3 end)
      val () = forAll "Mat3: trace (A*B) = trace (B*A)" (fn () =>
                 let val a = rm3 () val b = rm3 ()
                 in close (G.Mat3.trace (G.Mat3.mul (a, b)), G.Mat3.trace (G.Mat3.mul (b, a))) end)
      val () = forAll "Mat3: outerProduct (c, r) v = c (r . v)" (fn () =>
                 let val c = rv3 () val r = rv3 () val v = rv3 ()
                     val m = settle3 (G.Mat3.outerProduct (c, r))
                 in G.Vec3.approx eps (G.Vec3.scale (G.Vec3.dot (r, v), c), G.Mat3.mulV (m, v)) end)
      val () = forAll "Mat4: outerProduct (c, r) v = c (r . v)" (fn () =>
                 let val c = rv4 () val r = rv4 () val v = rv4 ()
                 in G.Vec4.approx eps (G.Vec4.scale (G.Vec4.dot (r, v), c),
                                       G.Mat4.mulV (G.Mat4.outerProduct (c, r), v)) end)
      fun rTrs () =
        let val t = rv3 () val axis = rdir () val ang = rndIn (~3.0, 3.0)
            val s = G.Vec3.v (rndIn (0.5, 2.0), rndIn (0.5, 2.0), rndIn (0.5, 2.0))
        in G.Mat4.mul (G.Mat4.translate t, G.Mat4.mul (G.Mat4.rotate (ang, axis), G.Mat4.scaleM s)) end
      val () = forAll "Mat4.inverseAffine = inverse on translate*rotate*scale" (fn () =>
                 let val m = rTrs () in
                   case (G.Mat4.inverseAffine m, G.Mat4.inverse m) of
                     (SOME a, SOME b) => G.Mat4.approx eps (a, b)
                   | _ => false
                 end)
      val () = forAll "Mat4.normalMatrix: (N n) . (M t) = n . t" (fn () =>
                 let val m = rTrs () val n = rv3 () val t = rv3 () in
                   case G.Mat4.normalMatrix m of
                     SOME nm => close (G.Vec3.dot (n, t),
                                       G.Vec3.dot (G.Mat3.mulV (nm, n), G.Mat4.transformDir (m, t)))
                   | NONE => false
                 end)
      val () = forAll "Mat3 2D: inverse (T*R*S) undoes transformPoint" (fn () =>
                 let
                   val m = G.Mat3.mul (G.Mat3.translate (rv2 ()),
                             G.Mat3.mul (G.Mat3.rotate (rndIn (~3.0, 3.0)),
                                         G.Mat3.scaleM (G.Vec2.v (rndIn (0.5, 2.0), rndIn (0.5, 2.0)))))
                   val p = rv2 ()
                 in
                   case G.Mat3.inverse m of
                     SOME i => G.Vec2.approx eps (p, G.Mat3.transformPoint (i, G.Mat3.transformPoint (m, p)))
                   | NONE => false
                 end)
      val () = forAll "Mat4.rotate keeps lengths and the axis" (fn () =>
                 let val axis = rdir () val m = G.Mat4.rotate (rndIn (~3.0, 3.0), axis) val v = rv3 ()
                 in close (G.Vec3.length v, G.Vec3.length (G.Mat4.transformDir (m, v)))
                    andalso G.Vec3.approx eps (axis, G.Mat4.transformDir (m, axis))
                    andalso close (1.0, G.Mat4.det m) end)
    in () end

  fun vectors () =
    let
      val _ = Harness.section "vector properties"
      val () = reseed ()
      val () = forAll "Vec3: cross is at right angles to both; Lagrange identity" (fn () =>
                 let val a = rv3 () val b = rv3 () val c = G.Vec3.cross (a, b)
                 in close (0.0, G.Vec3.dot (c, a)) andalso close (0.0, G.Vec3.dot (c, b))
                    andalso close (G.Vec3.lengthSq a * G.Vec3.lengthSq b - G.Vec3.dot (a, b) * G.Vec3.dot (a, b),
                                   G.Vec3.lengthSq c) end)
      val () = forAll "Vec3: |a x b| = |a| |b| sin (angle (a, b)), a . b = |a| |b| cos" (fn () =>
                 let val a = rdir () val b = rdir () val th = G.Vec3.angle (a, b)
                 in close (G.Vec3.length a * G.Vec3.length b * Math.sin th, G.Vec3.length (G.Vec3.cross (a, b)))
                    andalso close (G.Vec3.length a * G.Vec3.length b * Math.cos th, G.Vec3.dot (a, b)) end)
      val () = forAll "Vec3.angle is symmetric and ignores positive scaling" (fn () =>
                 let val a = rdir () val b = rdir ()
                 in close (G.Vec3.angle (a, b), G.Vec3.angle (b, a))
                    andalso close (G.Vec3.angle (a, b), G.Vec3.angle (G.Vec3.scale (7.5, a), G.Vec3.scale (0.01, b))) end)
      val () = forAll "Vec2.angle = |atan2 (cross, dot)|" (fn () =>
                 let val a = rv2 () val b = rv2 ()
                 in G.Vec2.length a < 0.05 orelse G.Vec2.length b < 0.05 orelse
                    close (Real.abs (Math.atan2 (G.Vec2.cross (a, b), G.Vec2.dot (a, b))), G.Vec2.angle (a, b)) end)
      val () = forAll "Vec3.reflect twice is the identity and keeps length" (fn () =>
                 let val v = rv3 () val n = runit () val r = G.Vec3.reflect (v, n)
                 in G.Vec3.approx eps (v, G.Vec3.reflect (r, n))
                    andalso close (G.Vec3.length v, G.Vec3.length r)
                    andalso close (~(G.Vec3.dot (v, n)), G.Vec3.dot (r, n)) end)
      (* Snell's law: sin t = eta sin i, and the refracted ray is unit, in the
         plane of incidence and on the far side of the surface *)
      val () = forAll "Vec3.refract obeys Snell's law" (fn () =>
                 let
                   val n = runit ()
                   val d = runit ()
                   val i = if G.Vec3.dot (d, n) > 0.0 then G.Vec3.neg d else d
                   val eta = rndIn (0.4, 1.0)
                   val t = G.Vec3.refract (i, n, eta)
                   val sinI = G.Vec3.length (G.Vec3.cross (i, n))
                   val sinT = G.Vec3.length (G.Vec3.cross (t, n))
                 in
                   close (1.0, G.Vec3.length t) andalso close (eta * sinI, sinT)
                   andalso G.Vec3.dot (t, n) < 0.0
                   andalso close (0.0, G.Vec3.dot (t, G.Vec3.cross (i, n)))
                 end)
      val () = forAll "Vec3.refract: zero exactly when eta sin i > 1" (fn () =>
                 let
                   val n = runit ()
                   val d = runit ()
                   val i = if G.Vec3.dot (d, n) > 0.0 then G.Vec3.neg d else d
                   val eta = rndIn (1.0, 2.5)
                   val s = eta * G.Vec3.length (G.Vec3.cross (i, n))
                   val isZero = G.Vec3.equal (G.Vec3.zero, G.Vec3.refract (i, n, eta))
                 in
                   Real.abs (s - 1.0) < 1E~6 orelse (isZero = (s > 1.0))
                 end)
      val () = forAll "Vec3.projectOnto: remainder is at right angles, projecting twice changes nothing" (fn () =>
                 let val a = rv3 () val b = rdir () val p = G.Vec3.projectOnto (a, b)
                 in close (0.0, G.Vec3.dot (G.Vec3.sub (a, p), b))
                    andalso G.Vec3.approx eps (p, G.Vec3.projectOnto (p, b)) end)
      val () = forAll "Vec4: min + max = a + b, abs = max (v, -v), fract in [0,1)" (fn () =>
                 let val a = G.Vec4.scale (10.0, rv4 ()) val b = G.Vec4.scale (10.0, rv4 ())
                     val f = G.Vec4.fract a
                 in G.Vec4.approx eps (G.Vec4.add (a, b), G.Vec4.add (G.Vec4.min (a, b), G.Vec4.max (a, b)))
                    andalso G.Vec4.equal (G.Vec4.abs a, G.Vec4.max (a, G.Vec4.neg a))
                    andalso G.Vec4.equal (f, G.Vec4.clamp (f, G.Vec4.zero, G.Vec4.one))
                    andalso G.Vec4.approx eps (a, G.Vec4.add (G.Vec4.floor a, f))
                    andalso List.all (fn x => x < 1.0) (G.Vec4.toList f) end)
      val () = forAll "Vec3: floor <= v <= ceil, ceil - floor is 0 or 1" (fn () =>
                 let val a = G.Vec3.scale (10.0, rv3 ())
                     val lo = G.Vec3.floor a val hi = G.Vec3.ceil a
                 in G.Vec3.equal (lo, G.Vec3.min (lo, a)) andalso G.Vec3.equal (hi, G.Vec3.max (hi, a))
                    andalso List.all (fn d => Real.== (d, 0.0) orelse Real.== (d, 1.0))
                                     (G.Vec3.toList (G.Vec3.sub (hi, lo))) end)
      val () = forAll "Vec2.rotate keeps length, adds angles, agrees with Mat2.rotate" (fn () =>
                 let val v = rv2 () val a = rndIn (~3.0, 3.0) val b = rndIn (~3.0, 3.0)
                 in close (G.Vec2.length v, G.Vec2.length (G.Vec2.rotate (a, v)))
                    andalso G.Vec2.approx eps (G.Vec2.rotate (a + b, v), G.Vec2.rotate (a, G.Vec2.rotate (b, v)))
                    andalso G.Vec2.approx eps (G.Vec2.rotate (a, v), G.Mat2.mulV (G.Mat2.rotate a, v)) end)
      val () = forAll "normalizeOpt gives a unit vector along the input" (fn () =>
                 let val v = rdir () in
                   case G.Vec3.normalizeOpt (G.Vec3.scale (1E180, v)) of
                     SOME n => close (1.0, G.Vec3.length n) andalso G.Vec3.approx eps (n, G.Vec3.normalize v)
                   | NONE => false
                 end)
      val () = forAll "smoothstep is monotone, within [0,1], symmetric about the midpoint" (fn () =>
                 let val x = rndIn (~0.5, 1.5) val y = rndIn (~0.5, 1.5)
                     val (lo, hi) = if x < y then (x, y) else (y, x)
                     val sl = G.smoothstep (0.0, 1.0, lo) val sh = G.smoothstep (0.0, 1.0, hi)
                 in sl <= sh andalso sl >= 0.0 andalso sh <= 1.0
                    andalso close (1.0, G.smoothstep (0.0, 1.0, x) + G.smoothstep (0.0, 1.0, 1.0 - x)) end)
    in () end

  (* the same rotation: q or ~q *)
  fun sameRotation (p, q) =
    G.Quat.approx eps (p, q) orelse G.Quat.approx eps (p, G.Quat.neg q)

  (* which of the four branches of Quat.fromMat3 a rotation matrix takes *)
  fun branchOf m =
    let val a = G.Mat3.get (m, 0, 0) val b = G.Mat3.get (m, 1, 1) val c = G.Mat3.get (m, 2, 2)
    in if a + b + c > 0.0 then 0
       else if a > b andalso a > c then 1
       else if b > c then 2 else 3 end

  fun quats () =
    let
      val _ = Harness.section "quaternion properties"
      val () = reseed ()
      val () = forAll "Quat.toMat4 (p*q) = toMat4 p * toMat4 q" (fn () =>
                 let val p = rquat () val q = rquat ()
                 in G.Mat4.approx eps (G.Quat.toMat4 (G.Quat.mul (p, q)),
                                       G.Mat4.mul (G.Quat.toMat4 p, G.Quat.toMat4 q)) end)
      val () = forAll "Quat.rotateV = toMat4 = toMat3" (fn () =>
                 let val q = rquat () val v = rv3 () val r = G.Quat.rotateV (q, v)
                 in G.Vec3.approx eps (r, G.Mat4.transformDir (G.Quat.toMat4 q, v))
                    andalso G.Vec3.approx eps (r, G.Mat3.mulV (G.Quat.toMat3 q, v)) end)
      val () = forAll "Quat: |p*q| = |p| |q|, (p*q)* = q* p*" (fn () =>
                 let val p = G.Quat.quat (rnd (), rnd (), rnd (), rnd ())
                     val q = G.Quat.quat (rnd (), rnd (), rnd (), rnd ())
                 in close (G.Quat.length p * G.Quat.length q, G.Quat.length (G.Quat.mul (p, q)))
                    andalso G.Quat.approx eps (G.Quat.conj (G.Quat.mul (p, q)),
                                               G.Quat.mul (G.Quat.conj q, G.Quat.conj p)) end)
      val () = forAll "Quat.inverse: q * inverse q = id for any length" (fn () =>
                 let val q = G.Quat.scale (rndIn (0.1, 50.0), rquat ()) in
                   case G.Quat.inverse q of
                     SOME i => G.Quat.approx eps (G.Quat.id, G.Quat.mul (q, i))
                               andalso G.Quat.approx eps (G.Quat.id, G.Quat.mul (i, q))
                   | NONE => false
                 end)
      (* count the branches so that a generator change cannot silently stop
         exercising one *)
      val hits = Array.array (4, 0)
      val () = forAll "Quat.fromMat3 (toMat3 q) is the same rotation" (fn () =>
                 let
                   (* angles up to a full turn reach the three trace <= 0 branches *)
                   val q = G.Quat.fromAxisAngle (rdir (), rndIn (0.0, 2.0 * G.pi))
                   val m = G.Quat.toMat3 q
                   val b = branchOf m
                   val () = Array.update (hits, b, Array.sub (hits, b) + 1)
                 in
                   sameRotation (q, G.Quat.fromMat3 m)
                 end)
      val () = Harness.check "Quat.fromMat3: all four branches were exercised"
                 (Array.foldl (fn (n, ok) => ok andalso n >= 5) true hits)
      val () = forAll "Quat.fromMat4 (rotate) = fromAxisAngle" (fn () =>
                 let val axis = rdir () val ang = rndIn (~3.0, 3.0)
                 in sameRotation (G.Quat.fromAxisAngle (axis, ang), G.Quat.fromMat4 (G.Mat4.rotate (ang, axis))) end)
      val () = forAll "Quat.toAxisAngle inverts fromAxisAngle (angle in (0, pi))" (fn () =>
                 let val axis = runit () val ang = rndIn (0.01, 3.13)
                     val (ax, an) = G.Quat.toAxisAngle (G.Quat.fromAxisAngle (axis, ang))
                 in close (ang, an) andalso G.Vec3.approx eps (axis, ax) end)
      val () = forAll "Quat.slerp (id, fromAxisAngle (a, th), t) = fromAxisAngle (a, t th)" (fn () =>
                 (* from 0.1: below 0.0633 (cos (th/2) > 0.9995) slerp switches to a
                    normalised lerp, which is only accurate to about 1E~6 *)
                 let val axis = rdir () val th = rndIn (0.1, 3.1) val t = rndIn (0.0, 1.0)
                 in G.Quat.approx eps (G.Quat.fromAxisAngle (axis, t * th),
                                       G.Quat.slerp (G.Quat.id, G.Quat.fromAxisAngle (axis, th), t)) end)
      val () = forAll "Quat.slerp takes the shorter arc: slerp (p, ~q, t) = slerp (p, q, t)" (fn () =>
                 let val p = rquat () val q = rquat () val t = rndIn (0.0, 1.0)
                 in sameRotation (G.Quat.slerp (p, q, t), G.Quat.slerp (p, G.Quat.neg q, t)) end)
      val () = forAll "Quat.slerp is unit and moves at constant speed" (fn () =>
                 let
                   val p = rquat () val q = rquat () val t = rndIn (0.0, 1.0)
                   val q' = if G.Quat.dot (p, q) < 0.0 then G.Quat.neg q else q
                   val s = G.Quat.slerp (p, q, t)
                   fun between (a, b) = Math.acos (G.clamp (G.Quat.dot (a, b), ~1.0, 1.0))
                 in
                   close (1.0, G.Quat.length s)
                   andalso Real.abs (between (p, s) - t * between (p, q')) <= 1E~6
                 end)
      val () = forAll "Quat.nlerp: unit, endpoints, same arc as slerp at t = 1/2" (fn () =>
                 let val p = rquat () val q = rquat ()
                 in close (1.0, G.Quat.length (G.Quat.nlerp (p, q, rndIn (0.0, 1.0))))
                    andalso sameRotation (p, G.Quat.nlerp (p, q, 0.0))
                    andalso sameRotation (q, G.Quat.nlerp (p, q, 1.0))
                    andalso (Real.abs (G.Quat.dot (p, q)) < 1E~3
                             orelse sameRotation (G.Quat.slerp (p, q, 0.5), G.Quat.nlerp (p, q, 0.5))) end)
      val () = forAll "Quat.fromTo (a, b) rotates a onto b by the angle between them" (fn () =>
                 let val a = rdir () val b = rdir () val q = G.Quat.fromTo (a, b)
                 in G.Vec3.approx eps (G.Vec3.normalize b, G.Quat.rotateV (q, G.Vec3.normalize a))
                    andalso close (1.0, G.Quat.length q)
                    andalso Real.abs (G.Quat.angle q - G.Vec3.angle (a, b)) <= 1E~7 end)
      val () = forAll "Quat.fromTo near-opposite vectors still lands on b" (fn () =>
                 let val a = runit ()
                     val b = G.Vec3.add (G.Vec3.neg a, G.Vec3.scale (rndIn (0.0, 1E~5), rv3 ()))
                     val q = G.Quat.fromTo (a, b)
                 in G.Vec3.approx eps (G.Vec3.normalize b, G.Quat.rotateV (q, a))
                    andalso close (1.0, G.Quat.length q) end)
      (* review S1: within 2E~3 rad of opposite the result must still be the
         shortest arc: the angle between the vectors, about a x b *)
      val () = forAll "Quat.fromTo near-opposite vectors: shortest arc about a x b" (fn () =>
                 let val a = runit ()
                     val b = G.Vec3.add (G.Vec3.neg a, G.Vec3.scale (rndIn (1E~6, 2E~3), runit ()))
                     val q = G.Quat.fromTo (a, b)
                     val n = G.Vec3.normalize (G.Vec3.cross (a, b))
                 in G.Vec3.length (G.Vec3.cross (a, b)) < 1E~8 orelse
                    (G.Vec3.approx eps (G.Vec3.normalize b, G.Quat.rotateV (q, a))
                     andalso close (1.0, G.Quat.length q)
                     andalso close (G.Vec3.angle (a, b), G.Quat.angle q)
                     andalso G.Vec3.approx 1E~6 (n, G.Quat.axis q)
                     andalso G.Vec3.approx 1E~6 (n, G.Quat.rotateV (q, n))) end)
      (* so close to opposite that a x b is mostly rounding error: it must be
         made perpendicular to a before it is used as the half-turn axis *)
      val () = forAll "Quat.fromTo 1E~13..1E~9 from opposite lands on b, angle between" (fn () =>
                 let val a = runit ()
                     val b = G.Vec3.normalize (G.Vec3.add (G.Vec3.neg a, G.Vec3.scale (rndIn (1E~13, 1E~9), runit ())))
                     val q = G.Quat.fromTo (a, b)
                 in G.Vec3.approx 1E~12 (b, G.Quat.rotateV (q, a))
                    andalso Real.abs (G.Quat.length q - 1.0) <= 1E~12
                    andalso Real.abs (G.Vec3.angle (a, b) - G.Quat.angle q) <= 1E~12 end)
      val () = forAll "Quat.fromTo over all angles: shortest arc about a x b" (fn () =>
                 let val a = runit ()
                     val b = runit ()
                     val q = G.Quat.fromTo (a, b)
                     val c = G.Vec3.cross (a, b)
                 in G.Vec3.length c < 1E~3 orelse
                    (G.Vec3.approx eps (b, G.Quat.rotateV (q, a))
                     andalso close (G.Vec3.angle (a, b), G.Quat.angle q)
                     andalso G.Vec3.approx 1E~9 (G.Vec3.normalize c, G.Quat.axis q)) end)
      val () = forAll "Quat.lookRotation = inverse of lookAt's rotation" (fn () =>
                 let val f = rdir () val up = rdir ()
                     val q = G.Quat.lookRotation {forward = f, up = up}
                 in G.Vec3.length (G.Vec3.cross (G.Vec3.normalize f, G.Vec3.normalize up)) < 0.05 orelse
                    G.Mat4.approx eps (G.Mat4.lookAt {eye = G.Vec3.zero, center = f, up = up},
                                       G.Quat.toMat4 (G.Quat.conj q)) end)
    in () end

  fun cameras () =
    let
      val _ = Harness.section "camera properties"
      val () = reseed ()
      val vp = {x = 5.0, y = ~7.0, width = 640.0, height = 480.0}
      fun rCam () =
        let val eye = G.Vec3.scale (5.0, rv3 ())
            val center = G.Vec3.add (eye, rdir ())
        in {eye = eye, center = center, up = G.Vec3.v (0.1 * rnd (), 1.0, 0.1 * rnd ())} end
      fun rowsOrthonormalTo tol m =
        let val a = G.Vec4.xyz (G.Mat4.row (m, 0)) val b = G.Vec4.xyz (G.Mat4.row (m, 1))
            val c = G.Vec4.xyz (G.Mat4.row (m, 2))
            fun near (x, y) = Real.abs (x - y) <= tol
        in near (1.0, G.Vec3.length a) andalso near (1.0, G.Vec3.length b)
           andalso near (1.0, G.Vec3.length c) andalso near (0.0, G.Vec3.dot (a, b))
           andalso near (0.0, G.Vec3.dot (a, c)) andalso near (0.0, G.Vec3.dot (b, c))
           andalso G.Vec3.approx tol (c, G.Vec3.cross (a, b)) end
      val rowsOrthonormal = rowsOrthonormalTo eps
      val () = forAll "lookAt: rows orthonormal, eye -> origin, center -> -z axis" (fn () =>
                 let val cam = rCam () val m = G.Mat4.lookAt cam
                     val c = G.Mat4.transformPoint (m, #center cam)
                 in rowsOrthonormal m
                    andalso G.Vec3.approx eps (G.Vec3.zero, G.Mat4.transformPoint (m, #eye cam))
                    andalso close (0.0, G.Vec3.x c) andalso close (0.0, G.Vec3.y c) andalso G.Vec3.z c < 0.0
                    andalso G.Vec4.equal (G.Vec4.unitW, G.Mat4.row (m, 3)) end)
      val () = forAll "lookAt: any up, however close to the view direction, gives a rotation" (fn () =>
                 let val eye = rv3 () val f = rdir ()
                     val up = G.Vec3.add (f, G.Vec3.scale (rndIn (0.0, 1E~7), rv3 ()))
                 (* Looser than eps: when `up` is between about 1E~8 and 1E~6
                    radians off the view direction, lookAt uses it as given
                    and the cross product keeps only 8 to 10 digits. *)
                 in rowsOrthonormalTo 1E~7 (G.Mat4.lookAt {eye = eye, center = G.Vec3.add (eye, f), up = up}) end)
      val () = forAll "lookAtOpt = SOME (lookAt) on ordinary input; lookAtLH mirrors x and z" (fn () =>
                 let val cam = rCam () val m = G.Mat4.lookAt cam val p = rv3 ()
                     val (x, y, z) = G.Vec3.toTuple (G.Mat4.transformPoint (m, p))
                 in (case G.Mat4.lookAtOpt cam of SOME m' => G.Mat4.equal (m, m') | NONE => false)
                    andalso G.Vec3.approx eps (G.Vec3.v (~x, y, ~z), G.Mat4.transformPoint (G.Mat4.lookAtLH cam, p)) end)
      fun rProj () =
        {fovy = rndIn (0.3, 2.0), aspect = rndIn (0.5, 2.5), near = rndIn (0.1, 1.0), far = rndIn (20.0, 200.0)}
      (* a point in front of the camera, between the planes *)
      fun rScene () =
        let val cam = rCam () val view = G.Mat4.lookAt cam
            val fwd = G.Vec3.normalize (G.Vec3.sub (#center cam, #eye cam))
            val p = G.Vec3.add (G.Vec3.add (#eye cam, G.Vec3.scale (rndIn (2.0, 15.0), fwd)), G.Vec3.scale (0.5, rv3 ()))
        in (view, p) end
      val () = forAll "unproject (project p) = p" (fn () =>
                 let val (view, p) = rScene () val proj = G.Mat4.perspective (rProj ())
                     val w = G.project {obj = p, model = view, proj = proj, viewport = vp}
                 in G.Vec3.approx 1E~6 (p, G.unproject {win = w, model = view, proj = proj, viewport = vp})
                    andalso G.Vec3.z w > 0.0 andalso G.Vec3.z w < 1.0 end)
      val () = forAll "unprojectOpt, unprojectWith agree with unproject" (fn () =>
                 let val (view, p) = rScene () val proj = G.Mat4.perspective (rProj ())
                     val w = G.project {obj = p, model = view, proj = proj, viewport = vp}
                     val u = G.unproject {win = w, model = view, proj = proj, viewport = vp}
                 in (case G.unprojectOpt {win = w, model = view, proj = proj, viewport = vp} of
                       SOME u' => G.Vec3.equal (u, u') | NONE => false)
                    andalso (case G.Mat4.inverse (G.Mat4.mul (proj, view)) of
                               SOME inv => (case G.unprojectWith inv {win = w, viewport = vp} of
                                              SOME u' => G.Vec3.equal (u, u') | NONE => false)
                             | NONE => false)
                    andalso (case G.projectOpt {obj = p, model = view, proj = proj, viewport = vp} of
                               SOME w' => G.Vec3.equal (w, w') | NONE => false) end)
      val () = forAll "unprojectZO (projectZO p) = p, depth in (0,1), x and y as the GL form" (fn () =>
                 let val (view, p) = rScene () val args = rProj ()
                     val gl = G.project {obj = p, model = view, proj = G.Mat4.perspective args, viewport = vp}
                     val proj = G.Mat4.perspectiveZO args
                 in case G.projectZO {obj = p, model = view, proj = proj, viewport = vp} of
                      NONE => false
                    | SOME w =>
                        close (G.Vec3.x gl, G.Vec3.x w) andalso close (G.Vec3.y gl, G.Vec3.y w)
                        andalso G.Vec3.z w > 0.0 andalso G.Vec3.z w < 1.0
                        andalso (case G.unprojectZO {win = w, model = view, proj = proj, viewport = vp} of
                                   SOME u => G.Vec3.approx 1E~6 (p, u) | NONE => false)
                 end)
      val () = forAll "perspective / ZO / LH / Fov / infinite agree in x and y" (fn () =>
                 let
                   val args as {fovy, aspect, near, far} = rProj ()
                   val p = G.Vec3.v (rnd (), rnd (), ~(rndIn (near, far)))
                   val (x, y, _) = G.Vec3.toTuple (G.Mat4.transformPoint (G.Mat4.perspective args, p))
                   fun xyOf (m, q) = let val (a, b, _) = G.Vec3.toTuple (G.Mat4.transformPoint (m, q))
                                     in close (x, a) andalso close (y, b) end
                   val (px, py, pz) = G.Vec3.toTuple p
                 in
                   xyOf (G.Mat4.perspectiveZO args, p)
                   andalso xyOf (G.Mat4.perspectiveLH args, G.Vec3.v (px, py, ~pz))
                   andalso xyOf (G.Mat4.perspectiveFov {fov = fovy, width = 100.0 * aspect, height = 100.0,
                                                        near = near, far = far}, p)
                   andalso xyOf (G.Mat4.infinitePerspective {fovy = fovy, aspect = aspect, near = near}, p)
                 end)
      val () = forAll "perspective and frustum: near -> -1, far -> 1; ZO: 0 and 1" (fn () =>
                 let
                   val args as {fovy, aspect, near, far} = rProj ()
                   val top = near * Math.tan (fovy / 2.0)
                   val fr = {left = ~top * aspect, right = top * aspect, bottom = ~top, top = top,
                             near = near, far = far}
                   fun depth (m, z) = G.Vec3.z (G.Mat4.transformPoint (m, G.Vec3.v (0.0, 0.0, z)))
                   fun ends (m, lo) = Real.abs (depth (m, ~near) - lo) <= 1E~9
                                      andalso Real.abs (depth (m, ~far) - 1.0) <= 1E~9
                 in
                   ends (G.Mat4.perspective args, ~1.0) andalso ends (G.Mat4.frustum fr, ~1.0)
                   andalso ends (G.Mat4.perspectiveZO args, 0.0) andalso ends (G.Mat4.frustumZO fr, 0.0)
                   andalso G.Mat4.approx eps (G.Mat4.perspective args, G.Mat4.frustum fr)
                   andalso G.Mat4.approx eps (G.Mat4.perspectiveZO args, G.Mat4.frustumZO fr)
                 end)
      val () = forAll "ortho, orthoZO, orthoLH map the box corners to the clip cube" (fn () =>
                 let
                   val l = rndIn (~9.0, ~1.0) val r = rndIn (1.0, 9.0)
                   val b = rndIn (~9.0, ~1.0) val t = rndIn (1.0, 9.0)
                   val n = rndIn (0.1, 2.0) val f = rndIn (5.0, 50.0)
                   val box = {left = l, right = r, bottom = b, top = t, near = n, far = f}
                   fun at (m, p, q) = G.Vec3.approx eps (G.Vec3.v q, G.Mat4.transformPoint (m, G.Vec3.v p))
                 in
                   at (G.Mat4.ortho box, (l, b, ~n), (~1.0, ~1.0, ~1.0)) andalso at (G.Mat4.ortho box, (r, t, ~f), (1.0, 1.0, 1.0))
                   andalso at (G.Mat4.orthoZO box, (l, b, ~n), (~1.0, ~1.0, 0.0)) andalso at (G.Mat4.orthoZO box, (r, t, ~f), (1.0, 1.0, 1.0))
                   andalso at (G.Mat4.orthoLH box, (l, b, n), (~1.0, ~1.0, ~1.0)) andalso at (G.Mat4.orthoLH box, (r, t, f), (1.0, 1.0, 1.0))
                   andalso at (G.Mat4.ortho2D {left = l, right = r, bottom = b, top = t}, (l, t, 0.0), (~1.0, 1.0, 0.0))
                 end)
      val () = forAll "pickMatrix maps the picked window rectangle onto the clip square" (fn () =>
                 let
                   val cx = rndIn (50.0, 600.0) val cy = rndIn (50.0, 400.0)
                   val dx = rndIn (1.0, 40.0) val dy = rndIn (1.0, 40.0)
                   val m = G.Mat4.pickMatrix {center = G.Vec2.v (cx, cy), delta = G.Vec2.v (dx, dy), viewport = vp}
                   (* window -> NDC for this viewport *)
                   fun ndc (wx, wy) = G.Vec3.v (2.0 * (wx - #x vp) / #width vp - 1.0,
                                                2.0 * (wy - #y vp) / #height vp - 1.0, 0.0)
                   fun at (w, q) = G.Vec3.approx eps (G.Vec3.v q, G.Mat4.transformPoint (m, ndc w))
                 in
                   at ((cx, cy), (0.0, 0.0, 0.0))
                   andalso at ((cx - dx / 2.0, cy - dy / 2.0), (~1.0, ~1.0, 0.0))
                   andalso at ((cx + dx / 2.0, cy + dy / 2.0), (1.0, 1.0, 0.0))
                 end)
    in () end

  (* Reference matrices with non-trivial parameters, written out entry by
     entry from the formulas in the OpenGL 2.1 reference pages for
     gluPerspective, glFrustum, glOrtho and gluLookAt (column-major, as
     `Mat4.fromList` takes them). *)
  fun references () =
    let
      val _ = Harness.section "reference matrices"
      val rt3 = Math.sqrt 3.0
      (* f = cot (60/2 deg) = sqrt 3; (zf+zn)/(zn-zf) = 100.1 / -99.9 *)
      val () = checkMat4 "perspective 60 deg, 16:9, 0.1 .. 100"
                 (G.Mat4.fromList [rt3 * 9.0 / 16.0, 0.0, 0.0, 0.0,
                                   0.0, rt3, 0.0, 0.0,
                                   0.0, 0.0, ~100.1 / 99.9, ~1.0,
                                   0.0, 0.0, ~20.0 / 99.9, 0.0],
                  G.Mat4.perspective {fovy = G.radians 60.0, aspect = 16.0 / 9.0, near = 0.1, far = 100.0})
      val () = checkMat4 "perspectiveZO 60 deg, 16:9, 0.1 .. 100"
                 (G.Mat4.fromList [rt3 * 9.0 / 16.0, 0.0, 0.0, 0.0,
                                   0.0, rt3, 0.0, 0.0,
                                   0.0, 0.0, ~100.0 / 99.9, ~1.0,
                                   0.0, 0.0, ~10.0 / 99.9, 0.0],
                  G.Mat4.perspectiveZO {fovy = G.radians 60.0, aspect = 16.0 / 9.0, near = 0.1, far = 100.0})
      (* 2n/(r-l) = 1/3, (r+l)/(r-l) = 1/3, 2n/(t-b) = 0.4, (t+b)/(t-b) = -0.2,
         -(f+n)/(f-n) = -10.5/9.5, -2fn/(f-n) = -10/9.5 *)
      val () = checkMat4 "frustum -1..2, -1.5..1, 0.5..10"
                 (G.Mat4.fromList [1.0 / 3.0, 0.0, 0.0, 0.0,
                                   0.0, 0.4, 0.0, 0.0,
                                   1.0 / 3.0, ~0.2, ~10.5 / 9.5, ~1.0,
                                   0.0, 0.0, ~10.0 / 9.5, 0.0],
                  G.Mat4.frustum {left = ~1.0, right = 2.0, bottom = ~1.5, top = 1.0, near = 0.5, far = 10.0})
      (* 2/(r-l) = 0.0025, 2/(t-b) = -1/300, -2/(f-n) = -1,
         tx = -1, ty = 1, tz = 0 *)
      val () = checkMat4 "ortho 0..800, 600..0, -1..1 (pixel space, y down)"
                 (G.Mat4.fromList [0.0025, 0.0, 0.0, 0.0,
                                   0.0, ~1.0 / 300.0, 0.0, 0.0,
                                   0.0, 0.0, ~1.0, 0.0,
                                   ~1.0, 1.0, 0.0, 1.0],
                  G.Mat4.ortho {left = 0.0, right = 800.0, bottom = 600.0, top = 0.0, near = ~1.0, far = 1.0})
      (* eye (4,3,0) looking at the origin: f = (-0.8,-0.6,0),
         s = f x up = (0,0,-1), u = s x f = (-0.6,0.8,0); rows (s, -s.eye),
         (u, -u.eye), (-f, f.eye) *)
      val () = checkMat4 "lookAt from (4,3,0) to the origin"
                 (G.Mat4.fromRows (G.Vec4.v (0.0, 0.0, ~1.0, 0.0),
                                   G.Vec4.v (~0.6, 0.8, 0.0, 0.0),
                                   G.Vec4.v (0.8, 0.6, 0.0, ~5.0),
                                   G.Vec4.v (0.0, 0.0, 0.0, 1.0)),
                  G.Mat4.lookAt {eye = G.Vec3.v (4.0, 3.0, 0.0), center = G.Vec3.zero, up = G.Vec3.v (0.0, 1.0, 0.0)})
      (* eye (1,2,3), centre (1,2,-7), up (1,1,0): f = (0,0,-1),
         s = f x up normalised = (1,-1,0)/sqrt 2, u = (1,1,0)/sqrt 2 *)
      val h = Math.sqrt 0.5
      val () = checkMat4 "lookAt with a rolled up vector and an offset eye"
                 (G.Mat4.fromRows (G.Vec4.v (h, ~h, 0.0, h),
                                   G.Vec4.v (h, h, 0.0, ~3.0 * h),
                                   G.Vec4.v (0.0, 0.0, 1.0, ~3.0),
                                   G.Vec4.v (0.0, 0.0, 0.0, 1.0)),
                  G.Mat4.lookAt {eye = G.Vec3.v (1.0, 2.0, 3.0), center = G.Vec3.v (1.0, 2.0, ~7.0),
                                 up = G.Vec3.v (1.0, 1.0, 0.0)})
      (* Rodrigues for 120 deg about (1,1,1): the cyclic permutation x->y->z *)
      val () = checkMat4 "rotate 120 deg about (1,1,1)"
                 (G.Mat4.fromRows (G.Vec4.v (0.0, 0.0, 1.0, 0.0), G.Vec4.v (1.0, 0.0, 0.0, 0.0),
                                   G.Vec4.v (0.0, 1.0, 0.0, 0.0), G.Vec4.v (0.0, 0.0, 0.0, 1.0)),
                  G.Mat4.rotate (G.radians 120.0, G.Vec3.v (1.0, 1.0, 1.0)))
      (* unit quaternion (1,2,3,4)/sqrt 30 -> the textbook rotation matrix
         1-2(yy+zz), 2(xy-wz), 2(xz+wy); ... with every entry times 30 *)
      val q = G.Quat.quat (1.0, 2.0, 3.0, 4.0)
      val () = checkMat3 "Quat.toMat3 of (1,2,3,4) normalised"
                 (G.Mat3.scale (1.0 / 30.0,
                    G.Mat3.fromRows (G.Vec3.v (~20.0, 4.0, 22.0),
                                     G.Vec3.v (20.0, ~10.0, 20.0),
                                     G.Vec3.v (10.0, 28.0, 4.0))),
                  G.Quat.toMat3 q)
    in () end

  fun run () = ( matrices (); vectors (); quats (); cameras (); references () )
end
