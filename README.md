# sml-flac

[![CI](https://github.com/sjqtentacles/sml-flac/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-flac/actions/workflows/ci.yml)

Wave 3 FLAC stream helper: `fLaC` detection, STREAMINFO parse/encode round-trip,
frame header parsing, and an LPC residual decode **stub** (tested empty).

Builds on **sml-ogg** page framing patterns and **sml-riff** chunk idioms.
**sml-fft** is vendored under `lib/` for future LPC work but is **not linked**
in `flac.mlb` — loading FFT triggers Poly/ML FP codegen crashes (same class of
issue as sml-geodesy).

## API sketch

```sml
Flac.isFlac bytes
val si = Flac.parseStreamInfo bytes
val hdr = Flac.parseFrameHeader frameBytes 0
Flac.decodeLpcResidual hdr frameBytes   (* stub: [] *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
round-trips a hand-built STREAMINFO block through encode/parse, converts it to
a RIFF chunk, and parses a synthetic frame header (output is byte-identical
under MLton and Poly/ML):

```
FLAC demo
isFlac(magic + zero padding) = true
round-trip STREAMINFO: sampleRate=44100 channels=2 bitsPerSample=16 totalSamples=1000000
streamInfo as RIFF chunk: id=META dataLen=38
frame header: blockSize=1024 sampleRate=44100 channels=2 bitsPerSample=16
decodeLpcResidual stub length = 0
```

## Building

```sh
make all-tests   # MLton + Poly/ML
```

## License

MIT. See [LICENSE](LICENSE).
