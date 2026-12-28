{ lib, runCommandLocal, fetchurl }:
let
  archives = lib.mapAttrsToList
    (name: hash: fetchurl {
      url = "https://github.com/k2-fsa/sherpa-onnx/releases/download/asr-models/sherpa-onnx-${name}.tar.bz2";
      inherit hash;
    })
    {
      "moonshine-tiny-en-quantized-2026-02-27" = "sha256-nsMbNC2PoyQMO4G4+C4c9+OsRnyTylqZm3QdWIcWT40=";
      "whisper-tiny.en" = "sha256-K9bPllyLs+Bo75+iGROH7mOp36Kk43WCqBCWQcIABd0=";
      "nemo-parakeet-tdt-0.6b-v2-int8" = "sha256-MhOOV2tPB0FVuzxR86fCQsdBlItfzixuZwz79DzNR3U=";
    };
  peel = lib.mapAttrsToList
    (path: hash: fetchurl {
      url = "https://huggingface.co/BananaPeelLabs/peel-listen-1/resolve/53107e98fa259856a11193e615781767f2d0a968/${path}";
      inherit hash;
    })
    {
      "71mb/encoder.int8.onnx" = "sha256-HUrr+IdpwyopsMV6J7ZstuhXsoFqQlQ/RHFakruQMpk=";
      "71mb/decoder.int8.onnx" = "sha256-9WMTBlEzfMRsBRsWEP7KEMVG7+CDHUqeSt0luJZUO6o=";
      "71mb/joiner.int8.onnx" = "sha256-eqgKDzT8mJLO0Hhso1LkeUYjhtuiZXiFNaGY+nGLLLc=";
      "71mb/tokens.txt" = "sha256-oji3oPpnqmvpmMoT3RKdacUGOZcFg+MiMt0UnlRIIQo=";
      "bpe.vocab" = "sha256-YbHRBBkg8sSKNRpid1qgMXCpDcG6HMvF2mAKjqlIY7E=";
    };
in
runCommandLocal "collar-voice-models" { } ''
  mkdir -p "$out/peel-listen-1"
  for file in ${toString peel}; do
    ln -s "$file" "$out/peel-listen-1/''${file#*-}"
  done
  # voice.cc reads the int8 Whisper files, not the full-precision ones.
  for archive in ${toString archives}; do
    tar -xjf "$archive" -C "$out" --exclude=test_wavs --exclude='tiny.en-*coder.onnx'
  done
  cd "$out/sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8"
  # NeMo exports the BPE pieces in merge order, with a final transducer blank.
  awk '$1 != "<blk>" {printf "%s\t%.1f\n", $1, ($2 ? 1-$2 : 0)}' tokens.txt >bpe.vocab
''
