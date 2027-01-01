(* sml-glm demo: builds 2D affine transforms as Mat3 (homogeneous coords)
   with Mat3.rotate / Mat3.scaleM, applies them to an arrow polygon with
   Mat3.transformPoint, and rasterizes the result over a coordinate grid
   -> assets/transforms.png. It then prints a short tour of the camera,
   picking, quaternion and GLSL-style helpers. *)

open Glm

fun rgba (r, g, b, a) : Image.rgba8 =
  { r = Word8.fromInt r, g = Word8.fromInt g
  , b = Word8.fromInt b, a = Word8.fromInt a }

val width = 512
val height = 512
val ox = 256
val oy = 256

(* Arrow polygon in local space, centered near the origin, pointing +x. *)
val shape =
  [ (~78.0, ~27.0), (20.0, ~27.0), (20.0, ~64.0), (112.0, 0.0)
  , (20.0, 64.0), (20.0, 27.0), (~78.0, 27.0) ]

val rot = Mat3.rotate
fun scaleM (sx, sy) = Mat3.scaleM (Vec2.v (sx, sy))

fun xf (m, (x, y)) =
  let val r = Mat3.transformPoint (m, Vec2.v (x, y))
  in (ox + Real.round (Vec2.x r), oy - Real.round (Vec2.y r)) end

(* Draw with a little faux thickness by overlaying a 1px-offset copy. *)
fun drawShape (img, m, color) =
  let
    val pts = map (fn p => xf (m, p)) shape
    val closed = pts @ [hd pts]
    val c1 = Raster.polyline img closed color
    val c2 = Raster.polyline c1 (map (fn (x, y) => (x + 1, y)) closed) color
  in
    Raster.polyline c2 (map (fn (x, y) => (x, y + 1)) closed) color
  end

(* Background grid. *)
val grid = rgba (44, 50, 62, 255)
val axis = rgba (90, 100, 120, 255)
val img0 =
  let
    val c = Raster.blank (width, height) (rgba (22, 25, 31, 255))
    fun vlines (x, c) =
      if x >= width then c
      else vlines (x + 32, Raster.line c { x0 = x, y0 = 0, x1 = x, y1 = height - 1 } grid)
    fun hlines (y, c) =
      if y >= height then c
      else hlines (y + 32, Raster.line c { x0 = 0, y0 = y, x1 = width - 1, y1 = y } grid)
    val c = vlines (0, c)
    val c = hlines (0, c)
    val c = Raster.line c { x0 = ox, y0 = 0, x1 = ox, y1 = height - 1 } axis
    val c = Raster.line c { x0 = 0, y0 = oy, x1 = width - 1, y1 = oy } axis
  in c end

(* A fan of transforms: each is rotate(k * step) composed with a shrink. *)
val palette =
  Vector.fromList
    [ rgba (236, 240, 245, 235), rgba (239,  71, 111, 255)
    , rgba (255, 209,  102, 255), rgba ( 6, 214, 160, 255)
    , rgba ( 17, 138, 178, 255), rgba (131,  56, 236, 255) ]

val img =
  let
    fun step (k, c) =
      if k >= Vector.length palette then c
      else
        let
          val m = Mat3.mul (rot (real k * 0.5), scaleM (1.0 - real k * 0.13, 1.0 - real k * 0.13))
        in
          step (k + 1, drawShape (c, m, Vector.sub (palette, k)))
        end
  in
    step (0, img0)
  end

val () =
  let
    val os = BinIO.openOut "assets/transforms.png"
  in
    BinIO.output (os, Image.encodePng img);
    BinIO.closeOut os;
    print "wrote assets/transforms.png\n"
  end

(* ---- a short tour of the rest of the API, as text ---- *)

(* Three decimals through integer arithmetic, so the text is the same under
   both compilers whatever their real-number formatting does. *)
fun f3 x =
  let
    val n = Real.round (x * 1000.0)
    val a = Int.abs n
    val frac = Int.toString (a mod 1000)
    val pad = String.implode (List.tabulate (3 - size frac, fn _ => #"0"))
  in
    (if n < 0 then "-" else "") ^ Int.toString (a div 1000) ^ "." ^ pad ^ frac
  end
fun showV3 v = "(" ^ String.concatWith ", " (map f3 (Vec3.toList v)) ^ ")"
fun showQ q = "(" ^ String.concatWith ", " (map f3 (Quat.toList q)) ^ ")"
fun line (label, text) = print (label ^ ": " ^ text ^ "\n")

val () =
  let
    val vp = { x = 0.0, y = 0.0, width = 800.0, height = 600.0 }
    val cam = { eye = Vec3.v (0.0, 2.0, 6.0), center = Vec3.zero, up = Vec3.unitY }
    val view = Mat4.lookAt cam
    val pargs = { fovy = radians 60.0, aspect = 4.0 / 3.0, near = 0.5, far = 50.0 }
    val glProj = Mat4.perspective pargs        (* depth -1 .. 1: OpenGL *)
    val zoProj = Mat4.perspectiveZO pargs      (* depth  0 .. 1: Vulkan, D3D, WebGPU *)
    val p = Vec3.v (1.0, 0.5, ~1.0)
    fun opt NONE = "none" | opt (SOME v) = showV3 v
    val win = projectOpt { obj = p, model = view, proj = glProj, viewport = vp }
  in
    line ("project to the window", opt win);
    (* the two conventions differ in clip space, not in the window *)
    line ("clip-space depth, GL",
          f3 (Vec3.z (Mat4.transformPoint (Mat4.mul (glProj, view), p))));
    line ("clip-space depth, 0..1",
          f3 (Vec3.z (Mat4.transformPoint (Mat4.mul (zoProj, view), p))));
    line ("projectZO to the window",
          opt (projectZO { obj = p, model = view, proj = zoProj, viewport = vp }));
    (* picking: invert proj * view once, then unproject as many pixels as needed *)
    (case (Mat4.inverse (Mat4.mul (glProj, view)), win) of
       (SOME inv, SOME w) =>
         line ("unprojectWith", opt (unprojectWith inv { win = w, viewport = vp }))
     | _ => line ("unprojectWith", "none"));
    (* a point in the plane of the eye has no image: NONE, not a sentinel *)
    line ("project at the eye plane",
          opt (projectOpt { obj = #eye cam, model = view, proj = glProj, viewport = vp }));
    (* a camera looking straight down has no usable `up` *)
    line ("lookAtOpt straight down",
          case Mat4.lookAtOpt { eye = Vec3.v (0.0, 5.0, 0.0), center = Vec3.zero, up = Vec3.unitY } of
            SOME _ => "some" | NONE => "none");

    (* normals need the inverse transpose when the model scales unevenly *)
    (case Mat4.normalMatrix (Mat4.scaleM (Vec3.v (1.0, 4.0, 1.0))) of
       SOME nm => line ("normal under scale (1,4,1)",
                        showV3 (Vec3.normalize (Mat3.mulV (nm, Vec3.v (1.0, 1.0, 0.0)))))
     | NONE => line ("normal under scale (1,4,1)", "none"));

    (* quaternions: aim, measure, invert *)
    let
      val q = Quat.fromTo (Vec3.unitX, Vec3.v (1.0, 1.0, 0.0))
      val (axis, angle) = Quat.toAxisAngle q
      val look = Quat.lookRotation { forward = Vec3.v (1.0, 0.0, ~1.0), up = Vec3.unitY }
    in
      line ("fromTo x -> (1,1,0)", showQ q);
      line ("  axis, angle in degrees", showV3 axis ^ ", " ^ f3 (degrees angle));
      line ("lookRotation turns -z to", showV3 (Quat.rotateV (look, Vec3.v (0.0, 0.0, ~1.0))));
      line ("nlerp halfway", showQ (Quat.nlerp (Quat.id, q, 0.5)))
    end;

    (* GLSL built-ins *)
    let
      val n = Vec3.unitY
      val i = Vec3.normalize (Vec3.v (1.0, ~1.0, 0.0))
    in
      line ("reflect off the floor", showV3 (Vec3.reflect (i, n)));
      line ("refract into glass (eta 1/1.5)", showV3 (Vec3.refract (i, n, 1.0 / 1.5)));
      line ("angle between, degrees", f3 (degrees (Vec3.angle (i, n))));
      line ("smoothstep (0, 1, 0.25)", f3 (smoothstep (0.0, 1.0, 0.25)))
    end
  end
