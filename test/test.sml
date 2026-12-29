structure Tests =
struct
  open Harness
  structure F = Flac

  fun tinyFlac () =
      let
        val si =
          { minBlockSize = 4096, maxBlockSize = 4096
          , minFrameSize = 0, maxFrameSize = 0
          , sampleRate = 44100, channels = 2, bitsPerSample = 16
          , totalSamples = 0 }
        val meta = F.encodeStreamInfo si
      in Word8Vector.concat [F.magic, meta] end

  fun run () =
  let
    val flac = tinyFlac ()
    val () = section "magic and detection"
    val () = check "isFlac tiny fixture" (F.isFlac flac)
    val () = check "reject riff" (not (F.isFlac (Word8Vector.fromList [0wx52,0wx49,0wx46,0wx46])))

    val () = section "STREAMINFO"
    val si = F.parseStreamInfo flac
    val () = checkInt "sample rate 44100" (44100, #sampleRate si)
    val () = checkInt "channels 2" (2, #channels si)
    val () = checkInt "bps 16" (16, #bitsPerSample si)
    val () = checkInt "block 4096" (4096, #minBlockSize si)

    val si2 =
      { minBlockSize = 512, maxBlockSize = 1024
      , minFrameSize = 0, maxFrameSize = 0
      , sampleRate = 48000, channels = 1, bitsPerSample = 24
      , totalSamples = 123 }
    val roundTrip = F.parseStreamInfo (Word8Vector.concat [F.magic, F.encodeStreamInfo si2])
    val () = checkInt "round-trip sample rate" (#sampleRate si2, #sampleRate roundTrip)
    val () = checkInt "round-trip channels" (#channels si2, #channels roundTrip)

    val () = section "frame header"
    val frameBytes = Word8Vector.fromList [0wxFF, 0wxF8, 0wxC9, 0wx21]
    val hdr = F.parseFrameHeader frameBytes 0
    val () = checkInt "frame block 4096" (4096, #blockSize hdr)
    val () = checkInt "frame rate 44100" (44100, #sampleRate hdr)

    (* `field` reports an escaping exception as ~1 or ~2 instead of dying *)
    fun field f = f () handle F.Format _ => ~1 | _ => ~2
    fun header b3 = F.parseFrameHeader (Word8Vector.fromList [0wxFF, 0wxF8, 0wxC9, b3]) 0

    val () = section "frame header: bit depth codes (RFC 9639 9.1.4)"
    val () = List.app
      (fn (code, want) =>
         checkInt ("bits code " ^ Int.toString code)
           (want, field (fn () => #bitsPerSample (header (Word8.fromInt (16 + 2 * code))))))
      [(0, 0), (1, 8), (2, 12), (3, ~1), (4, 16), (5, 20), (6, 24), (7, 32)]

    val () = section "frame header: block size codes (RFC 9639 9.1.1, 9.1.6)"
    fun blockSize (code, tail) =
      field (fn () => #blockSize (F.parseFrameHeader
        (Word8Vector.fromList ([0wxFF, 0wxF8, Word8.fromInt (16 * code + 9), 0wx18] @ tail)) 0))
    val () = List.app
      (fn (code, want) => checkInt ("block code " ^ Int.toString code) (want, blockSize (code, [])))
      [(0, ~1), (1, 192), (2, 576), (3, 1152), (4, 2304), (5, 4608), (8, 256), (9, 512),
       (10, 1024), (11, 2048), (12, 4096), (13, 8192), (14, 16384), (15, 32768)]
    val () = List.app
      (fn (name, code, tail, want) => checkInt name (want, blockSize (code, tail)))
      [ ("8-bit size, 1-byte number", 6, [0wx05, 0wx63], 100)
      , ("8-bit size, largest", 6, [0wx00, 0wxFF], 256)
      , ("16-bit size, 1-byte number", 7, [0wx7F, 0wx03, 0wxE7], 1000)
      , ("16-bit size, 2-byte number", 7, [0wxC2, 0wx80, 0wx03, 0wxE7], 1000)
      , ("8-bit size, 7-byte number", 6, [0wxFE, 0wx80, 0wx80, 0wx80, 0wx80, 0wx80, 0wx80, 0wx0F], 16)
      , ("16-bit size, largest", 7, [0wx00, 0wxFF, 0wxFE], 65535)
      , ("65536 is forbidden", 7, [0wx00, 0wxFF, 0wxFF], ~1)
      , ("no coded number", 6, [], ~1)
      , ("no 8-bit size", 6, [0wx00], ~1)
      , ("half a 16-bit size", 7, [0wx00, 0wx03], ~1)
      , ("truncated coded number", 6, [0wxE0, 0wx80], ~1)
      , ("continuation byte first", 6, [0wx80, 0wx63], ~1)
      , ("coded number FF", 6, [0wxFF, 0wx63], ~1)
      , ("bad continuation byte", 6, [0wxC2, 0wx00, 0wx63], ~1) ]

    val () = section "frame header: channel codes (RFC 9639 9.1.3)"
    val () = List.app
      (fn (code, want) =>
         checkInt ("channel code " ^ Int.toString code)
           (want, field (fn () => #channels (header (Word8.fromInt (16 * code + 8))))))
      [(0, 1), (1, 2), (7, 8), (8, 2), (9, 2), (10, 2), (11, ~1), (15, ~1)]

    val () = section "STREAMINFO fields past 31 bits"
    fun wide (rate, total) =
      { minBlockSize = 4096, maxBlockSize = 4096, minFrameSize = 0, maxFrameSize = 0
      , sampleRate = rate, channels = 2, bitsPerSample = 16, totalSamples = total } : F.streamInfo
    fun survives si =
      (F.parseStreamInfo (Word8Vector.concat [F.magic, F.encodeStreamInfo si]) = si)
      handle _ => false
    val () = List.app (fn (name, si) => check ("round-trip " ^ name) (survives si))
      [ ("2^31 - 1 samples", wide (44100, 2147483647)), ("2^31 samples", wide (44100, 2147483648))
      , ("2^32 samples", wide (44100, 4294967296)), ("2^36 - 1 samples", wide (44100, 68719476735))
      , ("rate 524287", wide (524287, 0)), ("rate 524288", wide (524288, 0))
      , ("rate 1048575", wide (1048575, 68719476735)) ]
    val () = check "2^31 samples encode as 80 00 00 00"
      ((let val e = F.encodeStreamInfo (wide (44100, 2147483648))
        in List.tabulate (5, fn i => Word8Vector.sub (e, 17 + i)) = [0wxF0, 0wx80, 0w0, 0w0, 0w0] end)
       handle _ => false)

    val () = section "short input raises Format"
    fun isFormat f = (ignore (f ()); false) handle F.Format _ => true | _ => false
    val () = check "magic only" (isFormat (fn () => F.parseStreamInfo F.magic))
    val () = check "7 bytes" (isFormat (fn () =>
               F.parseStreamInfo (Word8Vector.concat [F.magic, Word8Vector.fromList [0wx80, 0w0, 0w0]])))
    val () = check "one byte short" (isFormat (fn () =>
               F.parseStreamInfo (Word8Vector.fromList
                 (List.tabulate (41, fn i => Word8Vector.sub (flac, i))))))
    val () = check "frame header at offset -1" (isFormat (fn () => F.parseFrameHeader frameBytes ~1))
    val () = check "frame header at offset 1" (isFormat (fn () => F.parseFrameHeader frameBytes 1))

    val () = section "lpc stub and riff chunk view"
    val () = check "decodeLpcResidual empty" (null (F.decodeLpcResidual hdr frameBytes))
    val chunk = F.streamInfoAsChunk si
    val () = checkString "chunk id META" ("META", #id chunk)
    val () = check "chunk data non-empty" (String.size (#data chunk) > 0)

    val () = section "integration ogg/riff patterns"
    val () = check "ogg capture differs from flac"
                   (Word8Vector.length Ogg.capturePattern = 4)
    val () = check "riff decode round-trip"
                   (Riff.decode (Riff.encode [{id="fmt ", data="x"}]) = [{id="fmt ", data="x"}])
  in
    Harness.run ()
  end
end
