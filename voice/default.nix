{ lib, callPackage, stdenv, sherpa-onnx, pipewire, makeWrapper }:
let
  tinyasr = callPackage ./tinyasr.nix { };
in
stdenv.mkDerivation {
  name = "collar-voice";
  src = ./.;
  # A remote builder would receive a copy of the models.
  preferLocalBuild = true;
  buildInputs = [ sherpa-onnx tinyasr ];
  nativeBuildInputs = [ makeWrapper ];
  buildPhase = ''
    $CXX -std=c++17 -Wall -Wextra -pthread voice.cc -lsherpa-onnx-cxx-api -ltinyasr -o collar-voice
  '';
  installPhase = ''
    install -Dm755 collar-voice "$out/bin/collar-voice"
    wrapProgram "$out/bin/collar-voice" --prefix PATH : ${pipewire}/bin \
      --chdir ${callPackage ./models.nix { }}
    ln -s ${pipewire}/bin/pw-dump "$out/bin/collar-voice-inputs"
  '';
  meta.license = lib.licenses.gpl3Plus;
}
