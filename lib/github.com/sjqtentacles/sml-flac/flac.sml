structure Flac :> FLAC =
struct
  exception Format of string

  val magic = Word8Vector.fromList [0wx66, 0wx4C, 0wx61, 0wx43]

  fun isFlac v =
      Word8Vector.length v >= 4
      andalso Word8Vector.sub (v, 0) = 0wx66
      andalso Word8Vector.sub (v, 1) = 0wx4C
      andalso Word8Vector.sub (v, 2) = 0wx61
      andalso Word8Vector.sub (v, 3) = 0wx43

  fun u16 v off =
      (Word8.toInt (Word8Vector.sub (v, off)) * 256)
      + Word8.toInt (Word8Vector.sub (v, off + 1))

  fun u24 v off =
      (Word8.toInt (Word8Vector.sub (v, off)) * 65536)
      + (Word8.toInt (Word8Vector.sub (v, off + 1)) * 256)
      + Word8.toInt (Word8Vector.sub (v, off + 2))

  (* 32-bit fields are LargeInt: they do not fit MLton's default int *)
  fun u32 v off =
      LargeInt.fromInt (u16 v off) * 65536 + LargeInt.fromInt (u16 v (off + 2))

  fun putU16 n =
      Word8.fromInt ((n div 256) mod 256) :: Word8.fromInt (n mod 256) :: []

  fun putU24 n =
      Word8.fromInt ((n div 65536) mod 256)
      :: Word8.fromInt ((n div 256) mod 256)
      :: Word8.fromInt (n mod 256) :: []

  fun putU32 (n : LargeInt.int) =
      putU16 (LargeInt.toInt ((n div 65536) mod 65536))
      @ putU16 (LargeInt.toInt (n mod 65536))

  type streamInfo =
    { minBlockSize : int
    , maxBlockSize : int
    , minFrameSize : int
    , maxFrameSize : int
    , sampleRate : int
    , channels : int
    , bitsPerSample : int
    , totalSamples : LargeInt.int
    }

  (* The limits of RFC 9639 section 8.2 that the field widths do not imply *)
  fun checkStreamInfo (si : streamInfo) =
      let
        fun range (what, n, lo, hi) =
            if n < lo orelse n > hi then raise Format ("STREAMINFO " ^ what ^ " out of range")
            else ()
      in
        range ("minimum block size", #minBlockSize si, 16, 65535);
        range ("maximum block size", #maxBlockSize si, 16, 65535);
        if #minBlockSize si > #maxBlockSize si
        then raise Format "STREAMINFO minimum block size above maximum" else ();
        range ("bits per sample", #bitsPerSample si, 4, 32);
        (* always true of parsed values *)
        range ("minimum frame size", #minFrameSize si, 0, 16777215);
        range ("maximum frame size", #maxFrameSize si, 0, 16777215);
        range ("sample rate", #sampleRate si, 0, 1048575);
        range ("channels", #channels si, 1, 8);
        if #totalSamples si < 0 orelse #totalSamples si > 68719476735   (* 2^36 - 1 *)
        then raise Format "STREAMINFO total samples out of range" else ()
      end

  fun parseStreamInfoBlock data off =
      if Word8Vector.length data < off + 34 then raise Format "STREAMINFO too short"
      else
        let
          val minBs = u16 data off
          val maxBs = u16 data (off + 2)
          val minFs = u24 data (off + 4)
          val maxFs = u24 data (off + 7)
          val w0 = u32 data (off + 10)
          val w1 = u32 data (off + 14)
          val sr = LargeInt.toInt (w0 div 4096)
          val ch = LargeInt.toInt ((w0 div 512) mod 8) + 1
          val bps = LargeInt.toInt ((w0 div 16) mod 32) + 1
          val total = (w0 mod 16) * 4294967296 + w1
          val si =
            { minBlockSize = minBs, maxBlockSize = maxBs
            , minFrameSize = minFs, maxFrameSize = maxFs
            , sampleRate = sr, channels = ch, bitsPerSample = bps
            , totalSamples = total }
        in checkStreamInfo si; si end

  fun parseStreamInfo v =
      if not (isFlac v) then raise Format "missing fLaC magic"
      else if Word8Vector.length v < 8 then raise Format "STREAMINFO too short"
      else
        let
          val b0 = Word8.toInt (Word8Vector.sub (v, 4))
          val typ = b0 mod 128
          val len = u24 v 5
        in
          if typ <> 0 then raise Format "first metadata block is not STREAMINFO"
          else if len <> 34 then raise Format "STREAMINFO length must be 34"
          else parseStreamInfoBlock v 8
        end

  fun encodeStreamInfo si =
      let
        val () = checkStreamInfo si
        val { minBlockSize = minBs, maxBlockSize = maxBs
            , minFrameSize = minFs, maxFrameSize = maxFs
            , sampleRate = sr, channels, bitsPerSample
            , totalSamples = total } = si
        val ch = channels - 1
        val bps = bitsPerSample - 1
        val hi = LargeInt.div (total, 4294967296)
        val lo = LargeInt.mod (total, 4294967296)
        val w0 = LargeInt.fromInt sr * 4096 + LargeInt.fromInt ch * 512
                 + LargeInt.fromInt bps * 16 + hi
        val dataBytes =
            putU16 minBs @ putU16 maxBs
            @ putU24 minFs @ putU24 maxFs
            @ putU32 w0 @ putU32 lo
            @ List.tabulate (16, fn _ => Word8.fromInt 0)
        val header = [0wx80, 0wx00, 0wx00, 0wx22]
      in Word8Vector.fromList (header @ dataBytes) end

  type frameHeader =
    { blockSize : int, sampleRate : int, channels : int, bitsPerSample : int }

  (* Offset just past the coded number at `off`: a UTF-8-like code of 1 to 7
     bytes (RFC 9639 section 9.1.5). *)
  fun skipCodedNumber v off =
      let
        fun byte i =
            if i < Word8Vector.length v then Word8Vector.sub (v, i)
            else raise Format "frame header too short"
        val b = byte off
        val extra =
            if b < 0wx80 then 0
            else if b < 0wxC0 then raise Format "bad coded number"
            else if b < 0wxE0 then 1 else if b < 0wxF0 then 2
            else if b < 0wxF8 then 3 else if b < 0wxFC then 4
            else if b < 0wxFE then 5 else if b < 0wxFF then 6
            else raise Format "bad coded number"
        fun go (i, 0) = i
          | go (i, k) =
              if Word8.andb (byte i, 0wxC0) = 0wx80 then go (i + 1, k - 1)
              else raise Format "bad coded number"
      in go (off + 1, extra) end

  (* The values that the block-size and sample-rate codes can put after the
     coded number, which starts 4 bytes into the frame: first the block size,
     then the sample rate. *)
  fun storedAt v at bytes =
      if at + bytes > Word8Vector.length v then raise Format "frame header too short"
      else if bytes = 1 then Word8.toInt (Word8Vector.sub (v, at))
      else u16 v at

  (* RFC 9639 sections 9.1.1 and 9.1.6. Codes 6 and 7 store the size minus 1
     in 8 or 16 bits. *)
  fun blockSizeFromCode v off code =
      let
        fun stored bytes =
            case storedAt v (skipCodedNumber v (off + 4)) bytes of
                65535 => raise Format "forbidden block size"
              | n => n + 1
      in
        case code of
            1 => 192 | 2 => 576 | 3 => 1152 | 4 => 2304 | 5 => 4608
          | 6 => stored 1 | 7 => stored 2
          | 8 => 256 | 9 => 512 | 10 => 1024 | 11 => 2048 | 12 => 4096
          | 13 => 8192 | 14 => 16384 | 15 => 32768
          | _ => raise Format "reserved block size"
      end

  (* RFC 9639 sections 9.1.2 and 9.1.7; 0 stands for "see STREAMINFO". Codes
     12-14 store the rate in kHz, Hz or tens of Hz. *)
  fun sampleRateFromCode v off blockCode code =
      let
        fun stored bytes =
            let val sizeBytes = case blockCode of 6 => 1 | 7 => 2 | _ => 0
            in storedAt v (skipCodedNumber v (off + 4) + sizeBytes) bytes end
      in
        case code of
            0 => 0 | 1 => 88200 | 2 => 176400 | 3 => 192000
          | 4 => 8000 | 5 => 16000 | 6 => 22050 | 7 => 24000
          | 8 => 32000 | 9 => 44100 | 10 => 48000 | 11 => 96000
          | 12 => stored 1 * 1000 | 13 => stored 2 | 14 => stored 2 * 10
          | _ => raise Format "forbidden sample rate"
      end

  (* RFC 9639 section 9.1.4; 0 stands for "see STREAMINFO" *)
  fun bitsFromCode code =
      case code of
          0 => 0 | 1 => 8 | 2 => 12 | 4 => 16 | 5 => 20 | 6 => 24 | 7 => 32
        | _ => raise Format "reserved bit depth"

  (* RFC 9639 section 9.1.3; 8-10 are left/side, side/right and mid/side *)
  fun channelsFromCode code =
      if code <= 7 then code + 1
      else if code <= 10 then 2
      else raise Format "reserved channel assignment"

  fun parseFrameHeader v off =
      if off < 0 orelse off > Word8Vector.length v - 4 then raise Format "frame header too short"
      else if Word8Vector.sub (v, off) <> 0wxFF then raise Format "frame sync"
      else
        let
          val b1 = Word8.toInt (Word8Vector.sub (v, off + 1))
          val b2 = Word8.toInt (Word8Vector.sub (v, off + 2))
          val b3 = Word8.toInt (Word8Vector.sub (v, off + 3))
        in
          (* 15 sync bits, then the blocking strategy bit *)
          if Word8.andb (Word8.fromInt b1, 0wxFE) <> 0wxF8 then raise Format "bad sync"
          else if b3 mod 2 <> 0 then raise Format "reserved header bit is set"
          else
            { blockSize = blockSizeFromCode v off (b2 div 16)
            , sampleRate = sampleRateFromCode v off (b2 div 16) (b2 mod 16)
            , channels = channelsFromCode (b3 div 16)
            , bitsPerSample = bitsFromCode ((b3 div 2) mod 8)
            }
        end

  fun decodeLpcResidual _ _ = []

  val metadataChunkId = "META"

  fun vectorToString v =
      String.implode
        (List.tabulate (Word8Vector.length v,
                        fn i => Char.chr (Word8.toInt (Word8Vector.sub (v, i)))))

  fun streamInfoAsChunk si =
      { id = metadataChunkId, data = vectorToString (encodeStreamInfo si) }
end
