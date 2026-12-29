(* mesh.sig

   Pure-SML parsers for common mesh asset formats, producing index buffers over
   sml-glm vectors:

     - Wavefront OBJ (.obj) + materials (.mtl)
     - PLY (.ply), both ASCII and binary little-endian

   A parsed `mesh` keeps the raw vertex attribute arrays (positions, optional
   normals and texcoords) plus a flat list of triangle index triples. Faces are
   triangulated (fans) and indices are normalized to 0-based on parse.

   All operations are pure and total; malformed input raises `Mesh`.
   Deterministic and byte-identical across MLton and Poly/ML. *)

signature MESH =
sig
  exception Mesh of string

  structure Glm : GLM

  (* One triangle's vertex references into the attribute arrays (0-based). *)
  type tri = { a : int, b : int, c : int }

  type mesh =
    { positions : Glm.Vec3.t vector,
      normals   : Glm.Vec3.t vector,    (* empty if absent *)
      texcoords : Glm.Vec2.t vector,    (* empty if absent *)
      tris      : tri vector }

  (* --- Wavefront OBJ --- *)

  (* Parse OBJ text. Supports v / vt / vn, f with v, v/vt, v//vn, v/vt/vn forms,
     1-based and negative (relative) indices, quad+ face triangulation, comments
     (#) and blank lines, CRLF or LF. The returned `tris` index into the parsed
     positions only. OBJ numbers v, vt and vn independently, so the normals and
     texcoords arrays are in file order and need not be parallel to the
     positions; use `parseObjCorners` to look them up. The vt and vn indices of a
     face must be integers but are otherwise not checked here. A `v`, `vn` or `vt`
     statement with too few fields raises `Mesh`. *)
  val parseObj : string -> mesh

  (* The attribute indices of one triangle corner (0-based); vt and vn are ~1
     when the face does not give them. *)
  type corner = { v : int, vt : int, vn : int }

  (* As `parseObj`, plus the corners of all triangles: 3 * triCount entries,
     where entries 3i, 3i+1 and 3i+2 belong to a, b and c of triangle i. A vt or
     vn index that names no earlier `vt` or `vn` line raises `Mesh`. *)
  val parseObjCorners : string -> mesh * corner vector

  (* A single material from a .mtl file. *)
  type material =
    { name : string,
      ambient  : Glm.Vec3.t,            (* Ka *)
      diffuse  : Glm.Vec3.t,            (* Kd *)
      specular : Glm.Vec3.t }           (* Ks *)

  val parseMtl : string -> material list

  (* --- PLY --- *)

  (* Parse PLY (format ascii 1.0 or binary_little_endian 1.0). Reads the
     `vertex` element's x/y/z (and nx/ny/nz, s/t or u/v if present) and the
     `face` element's vertex_indices list, triangulating polygons. Elements may
     come in any order; other elements and properties are skipped. Normals and
     texcoords, where present, are parallel to the positions. *)
  val parsePly : Word8Vector.vector -> mesh

  (* --- buffer views --- *)

  (* Flatten to an interleaved positions buffer [x,y,z, x,y,z, ...] in vertex
     order, and a flat index buffer [a,b,c, a,b,c, ...] in triangle order. *)
  val positionBuffer : mesh -> real vector
  val indexBuffer    : mesh -> int vector

  (* Convenience counts. *)
  val vertexCount : mesh -> int
  val triCount    : mesh -> int
end
