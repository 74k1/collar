{
  lib,
  stdenv,
  chicken,
  curl,
  bash,
  source,
}:

stdenv.mkDerivation {
  pname = "collar";
  version = "0.3.0";
  src = source;

  nativeBuildInputs = [ chicken ];

  buildPhase = ''
    runHook preBuild
    rm -rf collar collar-core build
    make build \
      CSC="${chicken}/bin/csc" \
      COLLAR_DEFAULT_CURL="${curl}/bin/curl" \
      COLLAR_DEFAULT_BASH="${bash}/bin/bash"
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin"
    install -m 0755 collar "$out/bin/collar-core"
    ln -s collar-core "$out/bin/collar"
    install -Dm 0644 man/collar.1 "$out/share/man/man1/collar.1"
    runHook postInstall
  '';

  meta = with lib; {
    description = "Minimal single-shell Scheme TUI agent harness (Freehand PoC)";
    license = licenses.isc;
    platforms = platforms.unix;
    mainProgram = "collar";
  };
}
