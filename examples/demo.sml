(* demo.sml - FLAC stream detection plus STREAMINFO / frame-header codec,
   all over hand-built in-memory byte vectors (no file I/O). Deterministic:
   identical output on every run and both compilers. *)

structure F = Flac

val () = print "FLAC demo\n"

val () = print ("isFlac(magic + zero padding) = "
                ^ Bool.toString
                    (F.isFlac (Word8Vector.concat [F.magic, Word8Vector.fromList [0w0, 0w0, 0w0, 0w0]]))
                ^ "\n")

val si : F.streamInfo =
  { minBlockSize = 4096, maxBlockSize = 4096
  , minFrameSize = 1000, maxFrameSize = 5000
  , sampleRate = 44100, channels = 2, bitsPerSample = 16
  , totalSamples = 1000000 }

val siBytes = F.encodeStreamInfo si
val fullStream = Word8Vector.concat [F.magic, siBytes]
val si' = F.parseStreamInfo fullStream
val () = print ("round-trip STREAMINFO: sampleRate=" ^ Int.toString (#sampleRate si')
                ^ " channels=" ^ Int.toString (#channels si')
                ^ " bitsPerSample=" ^ Int.toString (#bitsPerSample si')
                ^ " totalSamples=" ^ LargeInt.toString (#totalSamples si')
                ^ "\n")

val chunk = F.streamInfoAsChunk si
val () = print ("streamInfo as RIFF chunk: id=" ^ #id chunk
                ^ " dataLen=" ^ Int.toString (String.size (#data chunk)) ^ "\n")

(* Hand-built frame header: sync 0xFF 0xF8, block-size code 10 (1024),
   sample-rate code 9 (44100), channels-1=1, bits code 4 (16 bps). *)
val frameBytes = Word8Vector.fromList [0wxFF, 0wxF8, 0wxA9, 0wx18]
val fh = F.parseFrameHeader frameBytes 0
val () = print ("frame header: blockSize=" ^ Int.toString (#blockSize fh)
                ^ " sampleRate=" ^ Int.toString (#sampleRate fh)
                ^ " channels=" ^ Int.toString (#channels fh)
                ^ " bitsPerSample=" ^ Int.toString (#bitsPerSample fh) ^ "\n")

val residual = F.decodeLpcResidual fh (Word8Vector.fromList [])
val () = print ("decodeLpcResidual stub length = " ^ Int.toString (List.length residual) ^ "\n")
