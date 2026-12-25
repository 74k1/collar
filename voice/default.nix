{ stdenv, sherpa-onnx, pipewire, makeWrapper }:
stdenv.mkDerivation {
  name = "collar-voice";
  src = ./.;
  buildInputs = [ sherpa-onnx ];
  nativeBuildInputs = [ makeWrapper ];
  buildPhase = ''
    $CXX -std=c++17 -Wall -Wextra -pthread voice.cc -lsherpa-onnx-cxx-api -o collar-voice
  '';
  installPhase = ''
    install -Dm755 collar-voice "$out/bin/collar-voice"
    wrapProgram "$out/bin/collar-voice" --prefix PATH : ${pipewire}/bin \
      --run 'if [[ $1 != meter ]]; then cd "''${XDG_CACHE_HOME:-$HOME/.cache}/voice" || exit 1; fi'
    ln -s ${pipewire}/bin/pw-dump "$out/bin/collar-voice-inputs"
  '';
}
