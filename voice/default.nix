{ callPackage, stdenv, sherpa-onnx, pipewire, makeWrapper }:
stdenv.mkDerivation {
  name = "collar-voice";
  src = ./.;
  # A remote builder would receive a copy of the models.
  preferLocalBuild = true;
  buildInputs = [ sherpa-onnx ];
  nativeBuildInputs = [ makeWrapper ];
  buildPhase = ''
    $CXX -std=c++17 -Wall -Wextra -pthread voice.cc -lsherpa-onnx-cxx-api -o collar-voice
  '';
  installPhase = ''
    install -Dm755 collar-voice "$out/bin/collar-voice"
    wrapProgram "$out/bin/collar-voice" --prefix PATH : ${pipewire}/bin \
      --chdir ${callPackage ./models.nix { }}
    ln -s ${pipewire}/bin/pw-dump "$out/bin/collar-voice-inputs"
  '';
}
