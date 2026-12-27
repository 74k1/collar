{ lib, stdenv, fetchFromGitHub, rustc }:
stdenv.mkDerivation {
  pname = "tinyasr";
  version = "0.1.0-unstable-2026-12-23";

  src = fetchFromGitHub {
    owner = "dkaraush";
    repo = "tinyasr";
    rev = "39021c5372df3d311c9968583c60331e03ab097b";
    hash = "sha256-af6n/iOLawtk1VceNq8AN3500NjX+GBVQEG8yCAeAz8=";
  };

  nativeBuildInputs = [ rustc ];

  buildPhase = ''
    runHook preBuild
    rustc --crate-name tinyasr --crate-type staticlib --edition 2024 \
      -C opt-level=3 -C lto=thin -C codegen-units=1 -C panic=abort \
      --cfg 'feature="std"' --cfg 'feature="c-api"' \
      src/lib.rs -o libtinyasr.a
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -Dm644 libtinyasr.a "$out/lib/libtinyasr.a"
    install -Dm644 include/tinyasr.h "$out/include/tinyasr.h"
    install -Dm644 include/tinylid.h "$out/include/tinylid.h"
    runHook postInstall
  '';

  meta = {
    description = "Lightweight quantized INT4 on-device speech recognition library";
    homepage = "https://github.com/dkaraush/tinyasr";
    license = lib.licenses.gpl3Plus;
    platforms = lib.platforms.unix;
  };
}
