structure Riff :> RIFF =
struct
  type chunk = { id : string, data : string }
  exception Format of string

  datatype node =
      Leaf of chunk
    | Container of { tag : string, form : string, children : node list }

  fun pad4 n = if n mod 2 = 1 then n + 1 else n

  fun pow256 0 = 1 | pow256 i = 256 * pow256 (i - 1)

  fun u32 n =
    if LargeInt.fromInt n > 4294967295 then raise Format "size does not fit in 32 bits"
    else
      Buffer.build (fn b =>
        let fun byte i = Buffer.addChar b (Char.chr ((n div pow256 i) mod 256))
        in List.app byte [0,1,2,3] end)

  (* LargeInt: a 32-bit size field does not fit MLton's default int. *)
  fun readU32 s off =
    let fun b i = LargeInt.fromInt (Char.ord (String.sub (s, off + i)))
    in b 0 + 256 * b 1 + 65536 * b 2 + 16777216 * b 3 end

  (* Ids, tags and forms occupy exactly four bytes on disk. *)
  fun fourCC what t =
    if String.size t = 4 then t
    else raise Format (what ^ " '" ^ t ^ "' is not 4 bytes")

  fun encodeChunk { id, data } =
    let val id = fourCC "chunk id" id
        val sz = String.size data
        val body = if sz mod 2 = 1 then data ^ "\000" else data
    in id ^ u32 sz ^ body end

  (* Read the chunk header at `off`, returning (tag, bodyStart, size, next).
     `stop` is the exclusive byte limit the chunk must not exceed; `next` may be
     one past it when the final pad byte is missing. *)
  fun readHeader s stop off =
    let
      val () = if stop - off < 8 then raise Format "truncated chunk header" else ()
      val tag = String.substring (s, off, 4)
      val size = readU32 s (off + 4)
      val bodyStart = off + 8
      val () = if size > LargeInt.fromInt (stop - bodyStart)
               then raise Format ("chunk '" ^ tag ^ "' overruns buffer") else ()
      val sz = LargeInt.toInt size
    in (tag, bodyStart, sz, bodyStart + pad4 sz) end

  fun encode chunks =
    let val body = String.concat (List.map encodeChunk chunks)
    in "RIFF" ^ u32 (String.size body + 4) ^ "WAVE" ^ body end

  fun decode s =
    if String.size s < 12 orelse String.substring (s, 0, 4) <> "RIFF" then raise Format "not RIFF"
    else
      let
        val total = String.size s
        (* The RIFF size may count a final pad byte that the file lacks, so it
           may reach one past the end, but only when the last chunk is odd. *)
        val (_, bodyStart, riffSize, _) = readHeader s (total + 1) 0
        val stop = bodyStart + riffSize
        val limit = Int.min (stop, total)
        fun readChunks off acc =
          if off >= limit then
            if off < stop then raise Format "chunk 'RIFF' overruns buffer" else rev acc
          else
            let
              val (id, bodyStart, sz, next) = readHeader s limit off
              val data = String.substring (s, bodyStart, sz)
            in readChunks next ({ id = id, data = data } :: acc) end
      in readChunks 12 [] end

  (* --- nested (tree) API --- *)

  fun isContainerTag t = (t = "RIFF" orelse t = "LIST")

  (* Parse a chunk at offset `off`, returning (node, nextOffset). `stop` is the
     exclusive byte limit this chunk must not exceed. *)
  fun parseChunkAt s stop off =
    let
      val (tag, bodyStart, sz, next) = readHeader s stop off
    in
      if isContainerTag tag then
        let
          val () = if sz < 4 then raise Format ("container '" ^ tag ^ "' too small for form") else ()
          val form = String.substring (s, bodyStart, 4)
          val childStop = bodyStart + sz
          fun loop o2 acc =
            if o2 >= childStop then List.rev acc
            else
              let val (child, o3) = parseChunkAt s childStop o2
              in loop o3 (child :: acc) end
          val children = loop (bodyStart + 4) []
        in (Container { tag = tag, form = form, children = children }, next) end
      else
        let val data = String.substring (s, bodyStart, sz)
        in (Leaf { id = tag, data = data }, next) end
    end

  fun parseTree s =
    if String.size s < 8 then raise Format "too short for a RIFF header"
    else
      let val tag = String.substring (s, 0, 4)
          val () = if tag <> "RIFF" then raise Format "not a RIFF file" else ()
          val (node, _) = parseChunkAt s (String.size s) 0
      in node end

  fun encodeTree node =
    case node of
        Leaf c =>
          if isContainerTag (#id c)
          then raise Format ("leaf id '" ^ #id c ^ "' is a container tag")
          else encodeChunk c
      | Container { tag, form, children } =>
          let val () = if isContainerTag tag then ()
                       else raise Format ("container tag '" ^ tag ^ "' is not RIFF or LIST")
              val body = fourCC "form" form ^ String.concat (List.map encodeTree children)
          in tag ^ u32 (String.size body) ^ body end

  (* depth-first traversal collecting matching leaves *)
  fun foldLeaves f init node =
    case node of
        Leaf c => f (c, init)
      | Container { children, ... } =>
          List.foldl (fn (child, acc) => foldLeaves f acc child) init children

  fun findAll id node =
    List.rev (foldLeaves (fn (c, acc) => if #id c = id then c :: acc else acc) [] node)

  fun find id node =
    case findAll id node of [] => NONE | c :: _ => SOME c

  fun formOf node =
    case node of
        Leaf _ => NONE
      | Container { form, ... } => SOME form
end

