(* test_obj.sml -- Wavefront OBJ parsing: vertices, triangulation, index forms. *)

structure ObjTests =
struct
  structure M = Mesh
  open Support

  fun run () =
    let
      val _ = Harness.section "OBJ quad parsing"
      val m = M.parseObj Fixtures.obj_quad
      val () = Harness.checkInt "vertex count" (4, M.vertexCount m)
      val () = Harness.checkInt "quad triangulated to 2 tris" (2, M.triCount m)
      val () = checkV3 "v0 position" (0.0, 0.0, 0.0) (nth (#positions m, 0))
      val () = checkV3 "v2 position" (1.0, 1.0, 0.0) (nth (#positions m, 2))
      val () = Harness.checkInt "texcoord count" (4, Vector.length (#texcoords m))
      val () = Harness.checkInt "normal count" (1, Vector.length (#normals m))
      val () = checkTri "fan tri 0 (1-based -> 0-based)" (0, 1, 2) (nth (#tris m, 0))
      val () = checkTri "fan tri 1" (0, 2, 3) (nth (#tris m, 1))

      val _ = Harness.section "OBJ index forms"
      val mn = M.parseObj Fixtures.obj_neg
      val () = Harness.checkInt "negative-index mesh vertex count" (3, M.vertexCount mn)
      val () = checkTri "negative (relative) indices resolve" (0, 1, 2) (nth (#tris mn, 0))

      val _ = Harness.section "OBJ whitespace & comments"
      val crlf = M.parseObj "v 0 0 0\r\nv 1 0 0\r\nv 0 1 0\r\n# c\r\nf 1 2 3\r\n"
      val () = Harness.checkInt "CRLF line endings handled" (1, M.triCount crlf)

      val _ = Harness.section "OBJ statements with too few fields"
      val () = checkMesh "v with 2 coordinates"
                 (fn () => M.parseObj "v 0 0\nv 1 0 0\nv 0 1 0\nv 0 0 1\nf 1 2 3\n")
      val () = checkMesh "bare v" (fn () => M.parseObj "v\n")
      val () = checkMesh "vn with 2 coordinates" (fn () => M.parseObj "vn 0 1\n")
      val () = checkMesh "vt with none" (fn () => M.parseObj "vt\n")
      val () = Harness.checkInt "vt with one coordinate is allowed"
                 (1, Vector.length (#texcoords (M.parseObj "vt 0.5\n")))

      val _ = Harness.section "OBJ numbers must be whole tokens"
      val tri = "v 0 0 0\nv 1 0 0\nv 0 1 0\nvt 0 0\nvn 0 0 1\n"
      val () = checkMesh "v 1.5abc" (fn () => M.parseObj "v 1.5abc 0 0\n")
      val () = checkMesh "v 1.2.3" (fn () => M.parseObj "v 1.2.3 0 0\n")
      val () = checkMesh "v 1e" (fn () => M.parseObj "v 1e 0 0\n")
      val () = checkMesh "v ." (fn () => M.parseObj "v . 0 0\n")
      val () = checkMesh "v 1e999" (fn () => M.parseObj "v 1e999 0 0\n")
      val () = checkMesh "f 1.9" (fn () => M.parseObj (tri ^ "f 1.9 2 3\n"))
      val () = checkMesh "f 1/x/y" (fn () => M.parseObj (tri ^ "f 1/x/y 2 3\n"))
      val () = checkMesh "f 1/1/1/1" (fn () => M.parseObj (tri ^ "f 1/1/1/1 2 3\n"))
      val () = checkMesh "f with vt out of range" (fn () => M.parseObjCorners (tri ^ "f 1/2 2/1 3/1\n"))
      val () = checkMesh "f with vn out of range" (fn () => M.parseObjCorners (tri ^ "f 1//0 2//1 3//1\n"))
      (* parseObj does not use vt and vn, so files whose vt lines are missing or
         come after the faces load *)
      val bare = "v 0 0 0\nv 1 0 0\nv 0 1 0\n"
      val () = Harness.checkIntList "parseObj: faces name vt and vn lines that are missing"
                 ([0,1,2], trisOf (M.parseObj (bare ^ "f 1/1/1 2/2/2 3/3/3\n")))
      val () = Harness.checkIntList "parseObj: vt after the faces"
                 ([0,1,2], trisOf (M.parseObj (bare ^ "f 1/1 2/1 3/1\nvt 0 0\n")))
      val () = checkMesh "parseObjCorners: missing vt and vn lines"
                 (fn () => M.parseObjCorners (bare ^ "f 1/1/1 2/2/2 3/3/3\n"))

      val _ = Harness.section "OBJ non-finite numbers as C libraries print them"
      fun xOf s = V3.x (nth (#positions (M.parseObj ("v " ^ s ^ " 0 0\n")), 0))
      val () = List.app (fn s => Harness.check s (Real.isNan (xOf s)))
                 ["nan", "-nan", "-nan(ind)", "nan(snan)", "1.#QNAN", "-1.#IND", "-1.#IND00"]
      val () = Harness.check "1.#INF" (Real.== (xOf "1.#INF", Real.posInf))
      val () = Harness.check "-1.#INF00" (Real.== (xOf "-1.#INF00", Real.negInf))
      val () = List.app (fn s => checkMesh s (fn () => xOf s)) ["nanx", "nan(", "1.#J", "1.#INFx"]
      val nums = M.parseObj "v 1. .5 -2.5E+01\nv +1.e2 1e-2 ~3\n"
      val () = checkV3 "C-style spellings" (1.0, 0.5, ~25.0) (nth (#positions nums, 0))
      val () = checkV3 "signs and exponents" (100.0, 0.01, ~3.0) (nth (#positions nums, 1))

      (* Poly/ML 5.9.2 reads these decimals as half their value. *)
      val pows = nth (#positions (M.parseObj "v 2.220446049250313e-16 -9223372036854775808 1\n"), 0)
      val () = Harness.check "powers of two are exact"
                 (Real.== (V3.x pows, Math.pow (2.0, ~52.0))
                  andalso Real.== (V3.y pows, ~ (Math.pow (2.0, 63.0))))

      val _ = Harness.section "OBJ corners"
      fun cornersOf src =
        Vector.foldr (fn ({ v, vt, vn }, acc) => v :: vt :: vn :: acc) []
          (#2 (M.parseObjCorners src))
      val () = Harness.checkIntList "quad: v/vt/vn of both triangles"
                 ([0,0,0, 1,1,0, 2,2,0, 0,0,0, 2,2,0, 3,3,0], cornersOf Fixtures.obj_quad)
      val () = Harness.checkIntList "v//vn, negative"
                 ([0,~1,0, 1,~1,0, 2,~1,0], cornersOf Fixtures.obj_neg)
      val () = Harness.checkIntList "v, v/vt, v/ in one face"
                 ([2,~1,~1, 1,0,~1, 0,~1,~1], cornersOf (tri ^ "f 3 2/1 1/\n"))
      val () = Harness.checkIntList "tris agree with parseObj"
                 (trisOf (M.parseObj Fixtures.obj_quad),
                  trisOf (#1 (M.parseObjCorners Fixtures.obj_quad)))
    in () end
end
