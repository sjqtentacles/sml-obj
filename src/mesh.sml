(* mesh.sml

   Implementation of the MESH signature: OBJ/MTL and PLY parsers over the
   vendored sml-glm. Pure Basis; deterministic across MLton and Poly/ML. *)

structure Mesh :> MESH =
struct
  exception Mesh of string

  structure Glm = Glm

  type tri = { a : int, b : int, c : int }

  type mesh =
    { positions : Glm.Vec3.t vector,
      normals   : Glm.Vec3.t vector,
      texcoords : Glm.Vec2.t vector,
      tris      : tri vector }

  type corner = { v : int, vt : int, vn : int }

  type material =
    { name : string,
      ambient  : Glm.Vec3.t,
      diffuse  : Glm.Vec3.t,
      specular : Glm.Vec3.t }

  (* ---------- small text utilities ---------- *)

  (* split into lines, tolerating both LF and CRLF (and lone CR). *)
  fun lines s =
    let
      val s = String.map (fn c => if c = #"\r" then #"\n" else c) s
    in String.fields (fn c => c = #"\n") s end

  fun isBlankOrComment ln =
    case String.tokens Char.isSpace ln of
      [] => true
    | (first :: _) => String.isPrefix "#" first

  fun words ln = String.tokens Char.isSpace ln

  (* an optional sign, true for minus, and what follows it *)
  fun sign ss =
    case Substring.getc ss of
      SOME (#"-", r) => (true, r)
    | SOME (#"~", r) => (true, r)
    | SOME (#"+", r) => (false, r)
    | _ => (false, ss)

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* The whole token must be a number. `Real.fromString` would accept any
     numeric prefix and stop at "1." or "1.e5", so the C-style syntax is checked
     here and handed over in SML form. *)
  fun parseReal s =
    let
      fun bad () = raise Mesh ("expected a real number, got: " ^ s)
      val (neg, body) = sign (Substring.full s)
      val (whole, r1) = Substring.splitl Char.isDigit body
      val (frac, r2) =
        case Substring.getc r1 of
          SOME (#".", r) => Substring.splitl Char.isDigit r
        | _ => (Substring.full "", r1)
      fun digits ss = if Substring.isEmpty ss then "0" else Substring.string ss
      val mantissa = digits whole ^ "." ^ digits frac
      fun finite x = if Real.isFinite x then x else bad ()
      fun exponent r =
        let
          val (eneg, r') = sign r
          val (ds, rest) = Substring.splitl Char.isDigit r'
          val () = if Substring.isEmpty ds orelse not (Substring.isEmpty rest)
                   then bad () else ()
        in
          (case realFromString (mantissa ^ (if eneg then "e~" else "e")
                                 ^ Substring.string ds) of
             SOME x => x
           | NONE => bad ())
          (* some Basis versions raise on a huge exponent *)
          handle Overflow => if eneg then 0.0 else bad ()
        end
      val nan = Real.posInf - Real.posInf
      fun lower ss = String.map Char.toLower (Substring.string ss)
      (* what follows the "#" of "1.#IND", "1.#QNAN0", "1.#INF00": the way older
         Microsoft C libraries print non-finite numbers *)
      fun microsoft r =
        let val (tag, rest) = Substring.splitl Char.isAlpha r
        in
          if not (Substring.isEmpty (Substring.dropl Char.isDigit rest)) then bad ()
          else
            case lower tag of
              "inf" => Real.posInf
            | "ind" => nan
            | "qnan" => nan
            | "snan" => nan
            | _ => bad ()
        end
      val x =
        if Substring.isEmpty whole andalso Substring.isEmpty frac then
          case lower body of
            "inf" => Real.posInf
          | "infinity" => Real.posInf
          | "nan" => nan
          | w =>
              (* C also prints a tag, as in "-nan(ind)" *)
              if String.isPrefix "nan(" w andalso String.isSuffix ")" w then nan
              else bad ()
        else
          case Substring.getc r2 of
            NONE => finite (case realFromString mantissa of
                              SOME x => x | NONE => bad ())
          | SOME (c, r) =>
              if c = #"e" orelse c = #"E" then finite (exponent r)
              else if c = #"#" then microsoft r
              else bad ()
    in
      if neg then ~ x else x
    end

  (* The whole token must be an integer in [lo, hi]. *)
  fun parseLarge (lo, hi) s =
    let
      fun bad () = raise Mesh ("expected an integer, got: " ^ s)
      val (_, ds) = sign (Substring.full s)
    in
      if Substring.isEmpty ds
         orelse not (Substring.isEmpty (Substring.dropl Char.isDigit ds))
      then bad ()
      else
        case IntInf.fromString s of
          SOME n => if n >= lo andalso n <= hi then n else bad ()
        | NONE => bad ()
    end

  (* Parse via IntInf and bound to the fixed 32-bit range so the result is
     identical on MLton (default 32-bit int) and Poly/ML (63-bit int): an
     integer field outside [~2^31, 2^31-1] raises `Mesh` rather than raising
     Overflow on MLton / silently accepting a huge value on Poly/ML. Mesh
     indices and counts always fit `int` on every target -- a real asset never
     has 2^31 vertices. *)
  fun parseInt s = IntInf.toInt (parseLarge (~2147483648, 2147483647) s)

  (* A statement cut short must not be skipped: a dropped vertex would renumber
     every later one. *)
  fun tooFew ln = raise Mesh ("too few fields in: " ^ ln)

  (* ---------- OBJ ---------- *)

  (* Resolve a (possibly negative / 1-based) OBJ index against the current
     count of that attribute. OBJ indices are 1-based; negative means relative
     to the end (-1 = last). Returns a 0-based index. *)
  fun resolveIndex (raw, count) =
    let
      val idx = if raw < 0 then count + raw else raw - 1
    in
      if idx < 0 orelse idx >= count
      then raise Mesh ("OBJ index out of range: " ^ Int.toString raw)
      else idx
    end

  (* Parse one face vertex token "v", "v/vt", "v//vn", or "v/vt/vn", resolving
     each index against the count of its own attribute. An absent (or empty)
     vt/vn is ~1. Unless `strict`, vt/vn only have to be integers: the caller
     does not use them, and some exporters write them without the vt/vn lines. *)
  fun faceCorner strict (tok, nPos, nTex, nNor) =
    let
      fun optional ("", _) = ~1
        | optional (t, count) =
            let val i = parseInt t
            in if strict then resolveIndex (i, count) else ~1 end
      fun position "" = raise Mesh "OBJ face: empty vertex index"
        | position t = resolveIndex (parseInt t, nPos)
    in
      case String.fields (fn c => c = #"/") tok of
        [v] => { v = position v, vt = ~1, vn = ~1 }
      | [v, vt] => { v = position v, vt = optional (vt, nTex), vn = ~1 }
      | [v, vt, vn] =>
          { v = position v, vt = optional (vt, nTex), vn = optional (vn, nNor) }
      | _ => raise Mesh ("OBJ face: bad vertex " ^ tok)
    end

  fun readObj strict text =
    let
      val posR = ref ([] : Glm.Vec3.t list)   (* reversed accumulators *)
      val norR = ref ([] : Glm.Vec3.t list)
      val texR = ref ([] : Glm.Vec2.t list)
      val triR = ref ([] : tri list)
      val corR = ref ([] : corner list)
      val nPos = ref 0
      val nNor = ref 0
      val nTex = ref 0

      fun addPos v = (posR := v :: !posR; nPos := !nPos + 1)
      fun addNor v = (norR := v :: !norR; nNor := !nNor + 1)
      fun addTex v = (texR := v :: !texR; nTex := !nTex + 1)
      fun addTri (p : corner, q : corner, r : corner) =
        ( triR := { a = #v p, b = #v q, c = #v r } :: !triR
        ; corR := r :: q :: p :: !corR )

      fun handleFace ws =
        let
          val verts = List.map (fn t => faceCorner strict (t, !nPos, !nTex, !nNor)) ws
        in
          case verts of
            (v0 :: v1 :: v2 :: rest) =>
              (* fan-triangulate: (v0, v_i, v_{i+1}) over [v1,v2,...] *)
              let
                fun fan (prev, x :: xs) =
                      (addTri (v0, prev, x); fan (x, xs))
                  | fan (_, []) = ()
              in fan (v1, v2 :: rest) end
          | _ => raise Mesh "OBJ face needs at least 3 vertices"
        end

      fun handleLine ln =
        if isBlankOrComment ln then ()
        else
          case words ln of
            ("v" :: x :: y :: z :: _) =>
              addPos (Glm.Vec3.v (parseReal x, parseReal y, parseReal z))
          | ("vn" :: x :: y :: z :: _) =>
              addNor (Glm.Vec3.v (parseReal x, parseReal y, parseReal z))
          | ("vt" :: x :: y :: _) =>
              addTex (Glm.Vec2.v (parseReal x, parseReal y))
          | ("vt" :: x :: _) =>
              addTex (Glm.Vec2.v (parseReal x, 0.0))
          | ("v" :: _) => tooFew ln
          | ("vn" :: _) => tooFew ln
          | ("vt" :: _) => tooFew ln
          | ("f" :: rest) => handleFace rest
          | (_ :: _) => ()   (* ignore o/g/s/usemtl/mtllib/etc. *)
          | [] => ()
    in
      List.app handleLine (lines text);
      ( { positions = Vector.fromList (List.rev (!posR)),
          normals   = Vector.fromList (List.rev (!norR)),
          texcoords = Vector.fromList (List.rev (!texR)),
          tris      = Vector.fromList (List.rev (!triR)) },
        Vector.fromList (List.rev (!corR)) )
    end

  val parseObjCorners = readObj true
  fun parseObj text = #1 (readObj false text)

  (* ---------- MTL ---------- *)

  fun parseMtl text =
    let
      val matsR = ref ([] : material list)
      val cur = ref (NONE : { name : string, ka : Glm.Vec3.t ref,
                              kd : Glm.Vec3.t ref, ks : Glm.Vec3.t ref } option)

      fun flush () =
        case !cur of
          NONE => ()
        | SOME m =>
            matsR := { name = #name m, ambient = !(#ka m),
                       diffuse = !(#kd m), specular = !(#ks m) } :: !matsR

      fun handleLine ln =
        if isBlankOrComment ln then ()
        else
          case words ln of
            ("newmtl" :: nm :: _) =>
              ( flush ()
              ; cur := SOME { name = nm, ka = ref Glm.Vec3.zero,
                              kd = ref Glm.Vec3.zero, ks = ref Glm.Vec3.zero } )
          | ("Ka" :: r :: g :: b :: _) =>
              (case !cur of SOME m => (#ka m) := Glm.Vec3.v (parseReal r, parseReal g, parseReal b) | NONE => ())
          | ("Kd" :: r :: g :: b :: _) =>
              (case !cur of SOME m => (#kd m) := Glm.Vec3.v (parseReal r, parseReal g, parseReal b) | NONE => ())
          | ("Ks" :: r :: g :: b :: _) =>
              (case !cur of SOME m => (#ks m) := Glm.Vec3.v (parseReal r, parseReal g, parseReal b) | NONE => ())
          | ["newmtl"] => tooFew ln
          | [k, r, _] =>
              (* a colour with two components; "spectral file" and "xyz x" are
                 not one *)
              if (k = "Ka" orelse k = "Kd" orelse k = "Ks")
                 andalso r <> "spectral" andalso r <> "xyz"
              then tooFew ln else ()
          | _ => ()
    in
      List.app handleLine (lines text);
      flush ();
      List.rev (!matsR)
    end

  (* ---------- PLY ---------- *)

  (* PLY support: format ascii 1.0 and binary_little_endian 1.0. We read the
     `vertex` element (x,y,z required; nx,ny,nz and s,t / u,v optional) and the
     `face` element's list property of vertex indices, triangulating fans. Other
     elements and properties are stepped over. *)

  local
    structure W8V = Word8Vector
    structure W8S = Word8VectorSlice

    datatype scalar =
        Int8 | UInt8 | Int16 | UInt16 | Int32 | UInt32 | F32 | F64

    fun scalarOf s =
      case s of
        "char" => Int8 | "int8" => Int8
      | "uchar" => UInt8 | "uint8" => UInt8
      | "short" => Int16 | "int16" => Int16
      | "ushort" => UInt16 | "uint16" => UInt16
      | "int" => Int32 | "int32" => Int32
      | "uint" => UInt32 | "uint32" => UInt32
      | "float" => F32 | "float32" => F32
      | "double" => F64 | "float64" => F64
      | _ => raise Mesh ("PLY: unknown scalar type " ^ s)

    fun scalarSize t =
      case t of
        Int8 => 1 | UInt8 => 1 | Int16 => 2 | UInt16 => 2
      | Int32 => 4 | UInt32 => 4 | F32 => 4 | F64 => 8

    (* a property is either a scalar or a list (count-type, elem-type) *)
    datatype prop =
        Scalar of string * scalar
      | List of string * scalar * scalar   (* name, count type, elem type *)

    type element = { name : string, count : int, props : prop list }

    fun isFloat t = t = F32 orelse t = F64

    (* Split off the header: the words of each line up to the line that is just
       "end_header", and the byte offset of the body after it. Lines end in LF
       or CRLF, or in a lone CR when the first line does. *)
    fun splitHeader v =
      let
        val n = W8V.length v
        val eol =
          if n > 4 andalso W8V.sub (v, 3) = 0wx0D andalso W8V.sub (v, 4) <> 0wx0A
          then 0wx0D else 0wx0A
        fun lineAt i =
          let
            fun go j = if j >= n orelse W8V.sub (v, j) = eol then j else go (j + 1)
            val j = go i
          in
            (words (Byte.bytesToString (W8S.vector (W8S.slice (v, i, SOME (j - i))))),
             Int.min (j + 1, n))
          end
        fun loop (i, acc) =
          if i >= n then raise Mesh "PLY: no end_header"
          else
            case lineAt i of
              (["end_header"], next) => (List.rev acc, next)
            | (ws, next) => loop (next, ws :: acc)
      in
        case lineAt 0 of
          (["ply"], next) => loop (next, [])
        | _ => raise Mesh "PLY: missing magic"
      end

    (* The format name and the elements in declared order. *)
    fun parseHeader hlines =
      let
        fun bad ws = raise Mesh ("PLY: bad header line: " ^ String.concatWith " " ws)
        fun addProp (_, []) = raise Mesh "PLY: property outside an element"
          | addProp (p, { name, count, props } :: es) =
              { name = name, count = count, props = p :: props } :: es
        fun go ([], fmt, elems) =
              (fmt, List.rev (List.map
                      (fn { name, count, props } =>
                         { name = name, count = count, props = List.rev props })
                      elems))
          | go (ws :: rest, fmt, elems) =
              case ws of
                ("format" :: f :: _) => go (rest, SOME f, elems)
              | ["format"] => bad ws
              | ("element" :: nm :: cnt :: _) =>
                  let val c = parseInt cnt
                  in
                    if c < 0 then bad ws
                    else go (rest, fmt, { name = nm, count = c, props = [] } :: elems)
                  end
              | ("element" :: _) => bad ws
              | ("property" :: "list" :: ct :: et :: pn :: _) =>
                  if isFloat (scalarOf ct) then bad ws
                  else go (rest, fmt, addProp (List (pn, scalarOf ct, scalarOf et), elems))
              | ("property" :: "list" :: _) => bad ws
              | ("property" :: ty :: pn :: _) =>
                  go (rest, fmt, addProp (Scalar (pn, scalarOf ty), elems))
              | ("property" :: _) => bad ws
              | _ => go (rest, fmt, elems)    (* comment, obj_info, blank *)
      in go (hlines, NONE, []) end

    fun float32FromBits (w : Word32.word) =
      let
        val sign = if Word32.andb (w, 0wx80000000) <> 0w0 then ~1.0 else 1.0
        val exp = Word32.toInt (Word32.andb (Word32.>> (w, 0w23), 0wxFF))
        val mant = Word32.toInt (Word32.andb (w, 0wx7FFFFF))
      in
        if exp = 255 then
          (if mant = 0 then sign * Real.posInf else Real.posInf - Real.posInf)
        else if exp = 0 then
          sign * Math.pow (2.0, ~126.0) * (Real.fromInt mant / Math.pow (2.0, 23.0))
        else
          sign * Math.pow (2.0, Real.fromInt (exp - 127))
               * (1.0 + Real.fromInt mant / Math.pow (2.0, 23.0))
      end

    (* A body reader consumes one scalar at a time, in file order. `num` gives
       its value as a real, which is exact for every integer type; `skip` only
       steps over it, without looking at the value. Both raise `Mesh` at the end of the data. *)
    type reader = { num : scalar -> real, skip : scalar -> unit }

    fun binaryReader (v, start) : reader =
      let
        val off = ref start
        fun advance t =
          let val i = !off and sz = scalarSize t
          in
            if sz > W8V.length v - i then raise Mesh "PLY: unexpected end of body"
            else (off := i + sz; i)
          end
        fun num t =
          let
            val i = advance t
            fun u8 k = Word8.toInt (W8V.sub (v, i + k))
            fun word k = Word32.<< (Word32.fromInt (u8 k), Word.fromInt (8 * k))
            fun unsigned 0 = 0.0
              | unsigned k = Real.fromInt (u8 (scalarSize t - k)) + 256.0 * unsigned (k - 1)
            fun signed limit =
              let val x = unsigned (scalarSize t)
              in if x >= limit then x - 2.0 * limit else x end
          in
            case t of
              F32 => float32FromBits (word 0 + word 1 + word 2 + word 3)
            | F64 => raise Mesh "PLY: binary double not supported"
            | Int8 => signed 128.0
            | Int16 => signed 32768.0
            | Int32 => signed 2147483648.0
            | _ => unsigned (scalarSize t)
          end
      in { num = num, skip = ignore o advance } end

    fun asciiReader (v, start) : reader =
      let
        val body = Byte.bytesToString (W8S.vector (W8S.slice (v, start, NONE)))
        val cursor = ref (String.tokens Char.isSpace body)
        fun next () =
          case !cursor of
            [] => raise Mesh "PLY: unexpected end of body"
          | (s :: rest) => (cursor := rest; s)
        fun num t =
          let val s = next ()
          in
            if isFloat t then parseReal s
            else Real.fromLargeInt (parseLarge (~2147483648, 4294967295) s)
          end
      in { num = num, skip = fn _ => ignore (next ()) } end
  in
    fun parsePly v =
      let
        val (hlines, bodyStart) = splitHeader v
        val (fmt, elements) = parseHeader hlines
        val { num, skip } =
          case fmt of
            SOME "ascii" => asciiReader (v, bodyStart)
          | SOME "binary_little_endian" => binaryReader (v, bodyStart)
          | SOME f => raise Mesh ("PLY: unsupported format " ^ f)
          | NONE => raise Mesh "PLY: no format line"

        val vElem = case List.find (fn e => #name e = "vertex") elements of
                      SOME e => e
                    | NONE => raise Mesh "PLY: no vertex element"
        val nVerts = #count vElem
        fun hasScalar nm =
          List.exists (fn Scalar (n, _) => n = nm | _ => false) (#props vElem)
        val () = if List.all hasScalar ["x", "y", "z"] then ()
                 else raise Mesh "PLY: vertex element needs x, y and z"

        (* accumulate vertex attributes and faces *)
        val posR = ref ([] : Glm.Vec3.t list)
        val norR = ref ([] : Glm.Vec3.t list)
        val texR = ref ([] : Glm.Vec2.t list)
        val triR = ref ([] : tri list)
        val hasN = hasScalar "nx"
        val hasST = hasScalar "s" orelse hasScalar "u"

        fun emitVertex fields =
          let
            fun first p = case List.find (fn (n, _) => p n) fields of
                            SOME (_, r) => r | NONE => 0.0
            fun get nm = first (fn n => n = nm)
          in
            posR := Glm.Vec3.v (get "x", get "y", get "z") :: !posR;
            if hasN then norR := Glm.Vec3.v (get "nx", get "ny", get "nz") :: !norR else ();
            if hasST then texR := Glm.Vec2.v
                           (first (fn n => n = "s" orelse n = "u"),
                            first (fn n => n = "t" orelse n = "v")) :: !texR
            else ()
          end

        fun fanFace idxs =
          case idxs of
            (i0 :: i1 :: i2 :: rest) =>
              let fun fan (prev, x :: xs) =
                        (triR := { a = i0, b = prev, c = x } :: !triR; fan (x, xs))
                    | fan (_, []) = ()
              in fan (i1, i2 :: rest) end
          | _ => raise Mesh "PLY: face with <3 vertices"

        fun times (0, _) = ()
          | times (k, f) = (f (); times (k - 1, f))

        fun readCount t =
          let val x = num t
          in
            if x < 0.0 orelse x > 2147483647.0 then raise Mesh "PLY: bad list count"
            else Real.round x
          end
        fun readIndex t =
          let val x = num t
          in
            if not (isFloat t) andalso x >= 0.0 andalso x < Real.fromInt nVerts then Real.round x
            else raise Mesh "PLY: bad face index"
          end
        fun skipProp (Scalar (_, t)) = skip t
          | skipProp (List (_, ct, et)) = times (readCount ct, fn () => skip et)

        val wanted = ["x", "y", "z", "nx", "ny", "nz", "s", "t", "u", "v"]
        fun readVertex () =
          emitVertex
            (List.mapPartial
               (fn p as Scalar (nm, t) =>
                     if List.exists (fn w => w = nm) wanted then SOME (nm, num t)
                     else (skipProp p; NONE)
                 | p => (skipProp p; NONE))
               (#props vElem))

        (* the vertex index list, by name or else the first list property *)
        fun indexList props =
          let
            fun named (List (nm, _, _)) = nm = "vertex_indices" orelse nm = "vertex_index"
              | named _ = false
            fun isList (List _) = true
              | isList _ = false
          in
            case List.find named props of
              SOME p => p
            | NONE =>
                (case List.find isList props of
                   SOME p => p
                 | NONE => raise Mesh "PLY: face element lacks a list property")
          end
        fun readFace (props, indices) () =
          List.app
            (fn p as List (_, ct, et) =>
                  if p = indices then
                    let
                      fun go (0, acc) = List.rev acc
                        | go (k, acc) = go (k - 1, readIndex et :: acc)
                    in fanFace (go (readCount ct, [])) end
                  else skipProp p
              | p => skipProp p)
            props

        (* The body holds the elements in the order the header declares them.
           Only the first `vertex` and the first `face` element are used. *)
        fun readElements (_, _, []) = ()
          | readElements (seenV, seenF, { name, count, props } :: rest) =
              if name = "vertex" andalso not seenV then
                (times (count, readVertex); readElements (true, seenF, rest))
              else if name = "face" andalso not seenF then
                ( if count = 0 then ()
                  else times (count, readFace (props, indexList props))
                ; readElements (seenV, true, rest) )
              else
                ( if List.null props then ()
                  else times (count, fn () => List.app skipProp props)
                ; readElements (seenV, seenF, rest) )
      in
        readElements (false, false, elements);
        { positions = Vector.fromList (List.rev (!posR)),
          normals = Vector.fromList (List.rev (!norR)),
          texcoords = Vector.fromList (List.rev (!texR)),
          tris = Vector.fromList (List.rev (!triR)) }
      end
  end

  (* ---------- buffer views ---------- *)

  fun vertexCount (m : mesh) = Vector.length (#positions m)
  fun triCount (m : mesh) = Vector.length (#tris m)

  fun positionBuffer (m : mesh) =
    let
      val ps = #positions m
      val n = Vector.length ps
    in
      Vector.tabulate (n * 3,
        fn i =>
          let val p = Vector.sub (ps, i div 3) in
            case i mod 3 of
              0 => Glm.Vec3.x p | 1 => Glm.Vec3.y p | _ => Glm.Vec3.z p
          end)
    end

  fun indexBuffer (m : mesh) =
    let
      val ts = #tris m
      val n = Vector.length ts
    in
      Vector.tabulate (n * 3,
        fn i =>
          let val t = Vector.sub (ts, i div 3) in
            case i mod 3 of 0 => #a t | 1 => #b t | _ => #c t
          end)
    end
end
