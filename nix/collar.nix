{
  lib,
  stdenv,
  chicken,
  curl,
  bash,
  version ? "0.6.0",
}:

let
  wsCurl = curl.override { websocketSupport = true; };
in
stdenv.mkDerivation {
  pname = "collar";
  inherit version;

  # Only what a build reads, so that a change to anything else is not a reason to build again.
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../Makefile
      ../VERSION
      ../src
      ../man
    ];
  };

  nativeBuildInputs = [ chicken ];
  buildInputs = [ wsCurl ] ++ lib.optional (stdenv.cc.libc ? static) stdenv.cc.libc.static;

  buildPhase = ''
    runHook preBuild
    make build \
      CSC="${chicken}/bin/csc" \
      COLLAR_VERSION="${version}" \
      COLLAR_DEFAULT_CURL="${wsCurl}/bin/curl" \
      COLLAR_DEFAULT_BASH="${bash}/bin/bash"
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    make install PREFIX="$out"
    runHook postInstall
  '';

  meta = with lib; {
    description = "Minimal single-shell Scheme TUI agent harness (Freehand PoC)";
    license = licenses.isc;
    platforms = platforms.linux;
    mainProgram = "collar";
  };
}
