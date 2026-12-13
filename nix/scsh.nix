{
  lib,
  stdenv,
  chicken,
  curl,
  bash,
  source,
}:

stdenv.mkDerivation {
  pname = "scsh";
  version = "0.2.0";
  src = source;

  nativeBuildInputs = [ chicken ];

  buildPhase = ''
    runHook preBuild
    rm -rf scsh scsh-core build
    make build \
      CSC="${chicken}/bin/csc" \
      SCSH_DEFAULT_CURL="${curl}/bin/curl" \
      SCSH_DEFAULT_BASH="${bash}/bin/bash"
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin"
    install -m 0755 scsh "$out/bin/scsh-core"
    ln -s scsh-core "$out/bin/scsh"
    runHook postInstall
  '';

  meta = with lib; {
    description = "Minimal single-shell Scheme TUI agent harness (Freehand PoC)";
    license = licenses.isc;
    platforms = platforms.unix;
    mainProgram = "scsh";
  };
}
