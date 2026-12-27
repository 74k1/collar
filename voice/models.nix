{ lib, runCommandLocal, fetchurl, gzip }:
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
  tinyasrRev = "7a22af6ecb5b28aab96afb92be6b528b079a4d7d";
  tinyasrFiles = lib.mapAttrs
    (name: hash: fetchurl {
      url = "https://huggingface.co/TelegramMessenger/TinyASR/resolve/${tinyasrRev}/models/${name}.gz";
      inherit hash;
    })
    {
      "en-ru-uk.tzf" = "sha256-UhXU5skLnBGfEmeGLYODO6W26pwoxd9Ovv5CZeJvL1M=";
      "fr-de.tzf" = "sha256-utgkUDriJQq6uQBONuhjdG5UAgngEgCiKUMU4YWmsiY=";
      "bg-sr-hr-bs-sl-mk.tzf" = "sha256-WggY+IEptMoVpuVoSQEymgVmYdm4uAJdaayLskLZ0Yk=";
      "tinylid.bin" = "sha256-QCN5Y9YBKzGsimKj7+iH8KGhoH7W3Zm/Cz5ItzkCmHY=";
      "silero_vad.onnx" = "sha256-T0/QlPfQWoUtA3xcGQyR/SwLhwR/T3iNpjrXMi5/vBM=";
    };
in
runCommandLocal "collar-voice-models" { nativeBuildInputs = [ gzip ]; } ''
  mkdir -p "$out/tinyasr"
  # voice.cc reads the int8 Whisper files, not the full-precision ones.
  for archive in ${toString archives}; do
    tar -xjf "$archive" -C "$out" --exclude=test_wavs --exclude='tiny.en-*coder.onnx'
  done
  ${lib.concatStringsSep "\n" (lib.mapAttrsToList (name: file: ''
    gzip -dc ${file} > "$out/tinyasr/${name}"
  '') tinyasrFiles)}
  cd "$out/sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8"
  # NeMo exports the BPE pieces in merge order, with a final transducer blank.
  awk '$1 != "<blk>" {printf "%s\t%.1f\n", $1, ($2 ? 1-$2 : 0)}' tokens.txt >bpe.vocab
''
