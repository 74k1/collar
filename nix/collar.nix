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
    mkdir -p "$out/bin"
    install -m 0755 build/collar "$out/bin/collar-core"
    install -m 0755 build/collar-ws "$out/bin/collar-ws"
    ln -s collar-core "$out/bin/collar"
    install -Dm 0644 man/collar.1 "$out/share/man/man1/collar.1"
    runHook postInstall
  '';

  meta = with lib; {
    description = "Minimal single-shell Scheme TUI agent harness (Freehand PoC)";
    license = licenses.isc;
    platforms = platforms.linux;
    mainProgram = "collar";
  };
}
