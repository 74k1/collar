{
  description = "collar — minimal single-shell Scheme TUI agent harness (Freehand PoC)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # Its own nixpkgs, so that the binaries in its cache fit.
    tixpkgs.url = "github:74k1/tixpkgs";
  };

  outputs = { self, nixpkgs, tixpkgs }:
    let
      baseVersion = nixpkgs.lib.trim (builtins.readFile ./VERSION);
      collarVersion =
        if self ? shortRev then "${baseVersion}+g${self.shortRev}"
        else if self ? dirtyShortRev then "${baseVersion}+g${self.dirtyShortRev}"
        else baseVersion;
      systems = nixpkgs.lib.intersectLists nixpkgs.lib.systems.flakeExposed [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      packages = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        rec {
          collar-core = pkgs.callPackage ./nix/collar.nix { version = collarVersion; };
          collar = self.lib.mkCollar {
            inherit pkgs;
            aliases = [ "cl" "lsh" ];
            systemPrompt = ./templates/collar/system.md;
            defaultMemory = ./templates/collar/memory.md;
            extraShellPackages = [ pkgs.fq ]
              ++ pkgs.lib.optional (pkgs ? libtexprintf) pkgs.libtexprintf
              ++ [ pkgs.resvg ]
              ++ builtins.attrValues (builtins.intersectAttrs
                { ratex = null; pele-svg = null; mermaid-ascii = null; }
                (tixpkgs.packages.${system} or { }));
          };
          default = collar;
        } // pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux rec {
          collar-voice = pkgs.callPackage ./voice { };
          default = self.packages.${system}.collar.override (old: {
            extraShellPackages = old.extraShellPackages ++ [ collar-voice ];
          });
        });

      lib.mkCollar = { pkgs, ... }@args:
        pkgs.callPackage ./nix/mk-collar.nix ({
          collarCore = self.packages.${pkgs.stdenv.hostPlatform.system}.collar-core;
        } // removeAttrs args [ "pkgs" ]);

      templates.default = {
        path = ./templates/collar;
        description = "A config flake that builds your own configured collar";
      };

      devShells = forAllSystems (system:
        let pkgs = nixpkgs.legacyPackages.${system}; in {
          default = pkgs.mkShell {
            packages = with pkgs; [
              chicken
              gcc
              gnumake
              bash
              nushell
              jq
              util-linux
            ] ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [ wl-clipboard ];
            inherit (self.packages.${system}.collar-core) buildInputs;
          };
        });

      checks = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          core = self.packages.${system}.collar-core;
          # What the tests read. A change to anything else does not run them again.
          testSrc = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [ ./Makefile ./VERSION ./src ./man ./tests ];
          };
        in
        {
          collar-package-configured = self.lib.mkCollar {
            inherit pkgs;
            name = "fh";
            aliases = [ "f" ];
            shell = "nu";
            systemPrompt = "Be brief.\n";
            defaultMemory = "<!-- if:nixos -->\nNixOS\n<!-- endif -->\nHello\n";
            extraShellPackages = [ pkgs.nushell ];
            settings = {
              spinner = "pendulum";
              spinnerLabel = "random";
              nsfw = false;
              copyOnSelect = true;
              showHardwareCursor = false;
              defaultTimeoutS = 120;
            };
            secretEnv.ANTHROPIC_API_KEY = "/run/agenix/anthropic";
            providers.local = {
              baseUrl = "http://127.0.0.1:8080/v1";
              api = "openai-chat";
              apiKeyFile = "/run/agenix/local";
              models = [ "local-model" ];
            };
          };

          collar-runtime-path-guards =
            let
              secretStore = builtins.tryEval (self.lib.mkCollar {
                inherit pkgs;
                secretEnv.LEAK = "${self}/Makefile";
              });
              providerStore = builtins.tryEval (self.lib.mkCollar {
                inherit pkgs;
                providers.bad = {
                  baseUrl = "http://localhost";
                  api = "openai-chat";
                  apiKeyFile = "${self}/Makefile";
                };
              });
              inlineKey = builtins.tryEval (self.lib.mkCollar {
                inherit pkgs;
                providers.bad = {
                  baseUrl = "http://localhost";
                  api = "openai-chat";
                  apiKey = "sk-inline-secret";
                };
              });
            in
            if secretStore.success then
              throw "collar: mkCollar accepted a store path for secretEnv"
            else if providerStore.success then
              throw "collar: mkCollar accepted a store path for providers.*.apiKeyFile"
            else if inlineKey.success then
              throw "collar: mkCollar accepted an inline providers.*.apiKey"
            else
              pkgs.runCommand "collar-runtime-path-guards" { } "mkdir -p $out";

          collar-unit-tests = pkgs.runCommand "collar-unit-tests"
            {
              nativeBuildInputs = [
                pkgs.chicken pkgs.gcc pkgs.gnumake pkgs.bash pkgs.curl pkgs.coreutils
              ];
            } ''
            export HOME="$TMPDIR"
            cp -r ${testSrc} src
            chmod -R u+w src
            cd src
            # the tests run the binary of the package, which is newer than the sources just copied
            mkdir -p build
            install -m 0755 ${core}/bin/collar-core build/collar
            make test \
              CSC="${pkgs.chicken}/bin/csc" \
              COLLAR_VERSION="${collarVersion}" \
              COLLAR_DEFAULT_CURL="${pkgs.curl}/bin/curl" \
              COLLAR_DEFAULT_BASH="${pkgs.bash}/bin/bash"
            mkdir -p "$out"
          '';

          collar-tui-smoke = pkgs.runCommand "collar-tui-smoke"
            {
              nativeBuildInputs = [
                pkgs.bash pkgs.coreutils pkgs.util-linux pkgs.chicken pkgs.gcc
                core self.packages.${system}.collar
              ];
            } ''
            export HOME="$TMPDIR"
            cp -r ${testSrc} src
            chmod -R u+w src
            cd src
            bash ./tests/tui-smoke.sh "${core}/bin/collar"
            bash ./tests/tui-smoke.sh "${self.packages.${system}.collar}/bin/collar"
            mkdir -p "$out"
          '';

          collar-startup-bench = pkgs.runCommand "collar-startup-bench"
            {
              nativeBuildInputs = [
                pkgs.bash pkgs.coreutils pkgs.gcc
                core self.packages.${system}.collar
              ];
            } ''
            export HOME="$TMPDIR"
            cp -r ${testSrc} src
            chmod -R u+w src
            cd src
            bash ./tests/startup-bench.sh "${core}/bin/collar"
            bash ./tests/startup-bench.sh "${self.packages.${system}.collar}/bin/collar"
            mkdir -p "$out"
          '';
        });
    };
}
