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
in
runCommandLocal "collar-voice-models" { } ''
  mkdir "$out"
  # voice.cc reads the int8 Whisper files, not the full-precision ones.
  for archive in ${toString archives}; do
    tar -xjf "$archive" -C "$out" --exclude=test_wavs --exclude='tiny.en-*coder.onnx'
  done
  cd "$out/sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8"
  # NeMo exports the BPE pieces in merge order, with a final transducer blank.
  awk '$1 != "<blk>" {printf "%s\t%.1f\n", $1, ($2 ? 1-$2 : 0)}' tokens.txt >bpe.vocab
''
