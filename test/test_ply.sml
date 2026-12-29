(* test_ply.sml -- PLY ascii and binary-little-endian produce identical meshes. *)

structure PlyTests =
struct
  structure M = Mesh
  open Support

  fun sameMesh (a : M.mesh, b : M.mesh) =
    Vector.length (#positions a) = Vector.length (#positions b)
    andalso Vector.length (#tris a) = Vector.length (#tris b)
    andalso
      let
        fun posEq i =
          let val pa = nth (#positions a, i) val pb = nth (#positions b, i)
          in rApprox (V3.x pa, V3.x pb) andalso rApprox (V3.y pa, V3.y pb)
             andalso rApprox (V3.z pa, V3.z pb) end
        fun all p 0 = true | all p k = p (k-1) andalso all p (k-1)
      in all posEq (Vector.length (#positions a)) end

  fun run () =
    let
      val _ = Harness.section "PLY ASCII"
      val pa = M.parsePly Fixtures.ply_ascii
      val () = Harness.checkInt "ascii vertex count" (4, M.vertexCount pa)
      val () = Harness.checkInt "ascii quad -> 2 tris" (2, M.triCount pa)
      val () = checkV3 "ascii v2" (1.0, 1.0, 0.0) (nth (#positions pa, 2))

      val _ = Harness.section "PLY binary little-endian"
      val pb = M.parsePly Fixtures.ply_binary
      val () = Harness.checkInt "binary vertex count" (4, M.vertexCount pb)
      val () = checkV3 "binary float32 v2 decodes" (1.0, 1.0, 0.0) (nth (#positions pb, 2))
      val () = checkTri "binary face fan tri 1" (0, 2, 3) (nth (#tris pb, 1))

      val _ = Harness.section "PLY ascii == binary"
      val () = Harness.check "same mesh from both encodings" (sameMesh (pa, pb))

      fun ply s = M.parsePly (Byte.stringToBytes s)
      fun chars ns = String.implode (List.map Char.chr ns)
      val ascii = "ply\nformat ascii 1.0\n"
      val binary = "ply\nformat binary_little_endian 1.0\n"
      val xyz = "property float x\nproperty float y\nproperty float z\n"
      val list = "property list uchar int vertex_indices\n"
      val quad = "0 0 0\n1 0 0\n1 1 0\n0 1 0\n"
      fun faceA line =
        ply (ascii ^ "element vertex 4\n" ^ xyz ^ "element face 1\n" ^ list
             ^ "end_header\n" ^ quad ^ line ^ "\n")
      val zero = chars [0,0,0,0]

      val _ = Harness.section "PLY binary scalars"
      fun oneVertex x = ply (binary ^ "element vertex 1\n" ^ xyz ^ "end_header\n"
                             ^ x ^ zero ^ zero)
      fun xOf m = V3.x (nth (#positions m, 0))
      val () = Harness.check "float32 3.0e9"
                 (Real.== (xOf (oneVertex (chars [0x5E,0xD0,0x32,0x4F])), 3.0E9))
      val () = Harness.check "float32 +inf"
                 (Real.== (xOf (oneVertex (chars [0,0,0x80,0x7F])), Real.posInf))
      val () = Harness.check "float32 -inf"
                 (Real.== (xOf (oneVertex (chars [0,0,0x80,0xFF])), Real.negInf))
      val () = Harness.check "float32 NaN"
                 (Real.isNan (xOf (oneVertex (chars [0,0,0xC0,0x7F]))))
      fun typed (t, bytes) =
        xOf (ply (binary ^ "element vertex 1\nproperty " ^ t
                  ^ " x\nproperty float y\nproperty float z\nend_header\n"
                  ^ chars bytes ^ zero ^ zero))
      fun checkTyped (t, bytes, expected) =
        Harness.check ("binary " ^ t) (Real.== (typed (t, bytes), expected))
      val () = List.app checkTyped
                 [ ("char", [0xFF], ~1.0), ("uchar", [0xFF], 255.0)
                 , ("short", [0xFE,0xFF], ~2.0), ("ushort", [0xFE,0xFF], 65534.0)
                 , ("int", [0xFF,0xFF,0xFF,0xFF], ~1.0)
                 , ("int", [0,0,0,0x80], ~2147483648.0)
                 , ("uint", [0xFF,0xFF,0xFF,0xFF], 4294967295.0) ]

      fun faceB (elem, idx) =
        ply (binary ^ "element vertex 1\n" ^ xyz ^ "element face 1\nproperty list uchar "
             ^ elem ^ " vertex_indices\nend_header\n" ^ zero ^ zero ^ zero
             ^ chars [3] ^ zero ^ zero ^ chars idx)
      val () = Harness.checkIntList "binary index 0" ([0,0,0], trisOf (faceB ("int", [0,0,0,0])))
      val () = checkMesh "binary index FF FF FF FF (int)"
                 (fn () => faceB ("int", [255,255,255,255]))
      val () = checkMesh "binary index FF FF FF FF (uint)"
                 (fn () => faceB ("uint", [255,255,255,255]))

      val _ = Harness.section "PLY truncated or out-of-range body"
      val len = Word8Vector.length Fixtures.ply_binary
      fun cut k = Word8VectorSlice.vector
                    (Word8VectorSlice.slice (Fixtures.ply_binary, 0, SOME (len - k)))
      val () = checkMesh "binary minus its last byte" (fn () => M.parsePly (cut 1))
      val () = checkMesh "binary minus the face" (fn () => M.parsePly (cut 17))
      val () = checkMesh "binary cut inside the vertices" (fn () => M.parsePly (cut 20))
      val () = checkMesh "negative list count" (fn () => faceA "-1 0 1 2")
      val () = checkMesh "list count beyond the data" (fn () => faceA "2000000000 0 1 2")
      val () = checkMesh "face index 9 of 4" (fn () => faceA "3 0 1 9")
      val () = checkMesh "face index 4 of 4" (fn () => faceA "3 0 1 4")
      val () = checkMesh "face index -1" (fn () => faceA "3 0 1 -1")
      val () = checkMesh "face index 1.5" (fn () => faceA "3 0 1 1.5")
      val () = Harness.checkIntList "face index 3 of 4" ([0,1,3], trisOf (faceA "3 0 1 3"))
      val () = checkMesh "vertex count beyond the data"
                 (fn () => ply (ascii ^ "element vertex 2000000000\n" ^ xyz ^ "end_header\n0 0 0\n"))
      val () = checkMesh "negative vertex count"
                 (fn () => ply (ascii ^ "element vertex -1\n" ^ xyz ^ "end_header\n"))
      val () = checkMesh "negative face count"
                 (fn () => ply (ascii ^ "element vertex 0\n" ^ xyz ^ "element face -1\n"
                                ^ list ^ "end_header\n"))

      val _ = Harness.section "PLY elements and properties in declared order"
      val () = Harness.checkIntList "a property after the index list"
                 ([0,1,2, 1,2,3],
                  trisOf (ply (ascii ^ "element vertex 4\n" ^ xyz ^ "element face 2\n" ^ list
                               ^ "property uchar flag\nend_header\n" ^ quad
                               ^ "3 0 1 2 3\n3 1 2 3 3\n")))
      val () = Harness.checkIntList "another list before the index list"
                 ([0,1,2],
                  trisOf (ply (ascii ^ "element vertex 4\n" ^ xyz
                               ^ "element face 1\nproperty list uchar float texcoord\n" ^ list
                               ^ "end_header\n" ^ quad ^ "2 0.5 0.5 3 0 1 2\n")))
      val odd = ply (ascii ^ "element vertex 3\n" ^ xyz
                     ^ "property uchar red\nproperty uint id\nend_header\n"
                     ^ "0 0 0 0.5 9999999999\n1 0 0 1.0 1\n0 1 0 0.25 2\n")
      val () = checkV3 "ascii: values of skipped properties are not checked"
                 (0.0, 1.0, 0.0) (nth (#positions odd, 2))
      val faceFirst = ply (ascii ^ "element face 1\n" ^ list ^ "element vertex 4\n" ^ xyz
                           ^ "end_header\n3 0 1 2\n" ^ quad)
      val () = Harness.checkIntList "faces before vertices" ([0,1,2], trisOf faceFirst)
      val () = checkV3 "vertices after faces" (1.0, 1.0, 0.0) (nth (#positions faceFirst, 2))
      val skipped = ply (binary ^ "element camera 2\nproperty double w\nproperty list uchar short l\n"
                         ^ "element vertex 1\nproperty uchar red\n" ^ xyz ^ "end_header\n"
                         ^ zero ^ zero ^ chars [1, 7, 7] ^ zero ^ zero ^ chars [0]
                         ^ chars [200] ^ chars [0,0,0x80,0x3F] ^ zero ^ zero)
      val () = Harness.checkInt "binary: unknown element skipped" (1, M.vertexCount skipped)
      val () = checkV3 "binary: vertex after it" (1.0, 0.0, 0.0) (nth (#positions skipped, 0))

      val _ = Harness.section "PLY header"
      fun hdr (first, extra) = first ^ extra ^ "element vertex 1\n" ^ xyz ^ "end_header\n1 2 3\n"
      val () = checkV3 "comment that mentions end_header" (1.0, 2.0, 3.0)
                 (nth (#positions (ply (hdr (ascii, "comment written before end_header\n"))), 0))
      val () = checkMesh "magic plyx" (fn () => ply (hdr ("plyx\nformat ascii 1.0\n", "")))
      val () = checkMesh "no format line" (fn () => ply (hdr ("ply\n", "")))
      val () = checkMesh "element without a count" (fn () => ply (hdr (ascii, "element extra\n")))
      val () = checkMesh "property before any element"
                 (fn () => ply (hdr (ascii, "property float w\n")))
      val () = checkMesh "vertex without z"
                 (fn () => ply (ascii ^ "element vertex 1\nproperty float x\nproperty float y\n"
                                ^ "end_header\n1 2 3\n"))
      fun eol sep = String.translate (fn c => if c = #"\n" then sep else String.str c)
      val () = Harness.checkInt "CRLF header" (1, M.vertexCount (ply (eol "\r\n" (hdr (ascii, "")))))
      val () = Harness.checkInt "lone CR header" (1, M.vertexCount (ply (eol "\r" (hdr (ascii, "")))))
      (* used to loop for ever *)
      val () = checkMesh "negative vertex count without properties"
                 (fn () => ply (ascii ^ "element vertex -1\nend_header\n"))
    in () end
end
