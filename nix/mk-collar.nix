# Configurable collar wrapper with zero-shell-overhead C execv shim.
#
# Secrets never enter the Nix store: `secretEnv` and `providers.<p>.apiKeyFile`
# must be runtime paths (e.g. /run/agenix/...) and are validated at eval time.
# Secret files are read lazily inside collar only when making an API request, so
# frame-0 startup latency stays unaffected even with multiple secret files.
{
  lib,
  stdenv,
  writeText,
  collarCore,
  name ? "collar",
  # More names for the same command, links to it in bin/, such as [ "cl" "lsh" ].
  aliases ? [ ],
  shell ? "bash",
  settings ? {
    spinner = "random";
    spinnerLabel = "random";
    nsfw = true;
    copyOnSelect = true;
    showHardwareCursor = false;
    defaultTimeoutS = 120;
  },
  defaultProvider ? null,
  defaultModel ? null,
  defaultThinking ? null,
  defaultMemory ? null,
  systemPrompt ? null,
  base16 ? null,
  providers ? null,
  secretEnv ? { },
  extraShellPackages ? [ ],
}:

assert lib.assertMsg (builtins.match "[a-zA-Z][a-zA-Z0-9_-]*" name != null)
  "collar: name must be a command name (letters, digits, _ or -), got \"${name}\"";
assert lib.assertMsg
  (builtins.all (a: builtins.isString a && builtins.match "[a-zA-Z][a-zA-Z0-9_-]*" a != null && a != name) aliases)
  "collar: aliases must be command names other than name (letters, digits, _ or -)";
assert lib.assertMsg (builtins.isString shell && shell != "")
  "collar: shell must be a non-empty string";
assert lib.assertMsg
  (defaultMemory == null || lib.isPath defaultMemory || lib.isDerivation defaultMemory || builtins.isString defaultMemory)
  "collar: defaultMemory must be null, a path, a derivation, or a string";
assert lib.assertMsg
  (systemPrompt == null || lib.isPath systemPrompt || lib.isDerivation systemPrompt || builtins.isString systemPrompt)
  "collar: systemPrompt must be null, a path, a derivation, or a string";

let
  runtimePath = what: path:
    lib.throwIf (lib.isPath path || lib.hasPrefix builtins.storeDir (toString path))
      "collar: ${what} must be a runtime path (e.g. config.age.secrets.<name>.path); a store path would leak the secret"
      (toString path);

  escapeStr = s:
    "\"" + (lib.replaceStrings [ "\\" "\"" "\n" "\r" "\t" ] [ "\\\\" "\\\"" "\\n" "\\r" "\\t" ] s) + "\"";

  toSexp = v:
    if v == null then "#f"
    else if builtins.isBool v then (if v then "#t" else "#f")
    else if builtins.isInt v || builtins.isFloat v then toString v
    else if builtins.isString v then escapeStr v
    else if builtins.isList v then "(" + lib.concatMapStringsSep " " toSexp v + ")"
    else if builtins.isAttrs v then
      "(" + lib.concatStringsSep " " (lib.mapAttrsToList (k: val: "(${escapeStr k} . ${toSexp val})") v) + ")"
    else throw "collar: unsupported config value type";

  checkedSecretEnv = lib.mapAttrs
    (var: path: runtimePath "secretEnv.${var}" path)
    secretEnv;

  checkedProviders =
    if providers == null then null
    else
      lib.mapAttrs
        (pname: pcfg:
          if pcfg ? apiKey then
            throw "collar: providers.${pname}.apiKey must not contain an inline secret; use apiKeyFile with a runtime path"
          else
            (removeAttrs pcfg [ "apiKeyFile" ])
            // lib.optionalAttrs (pcfg ? apiKeyFile && pcfg.apiKeyFile != null) {
              apiKeyFile = runtimePath "providers.${pname}.apiKeyFile" pcfg.apiKeyFile;
            })
        providers;

  defaultMemoryPath =
    if defaultMemory == null then null
    else if lib.isPath defaultMemory || lib.isDerivation defaultMemory then "${defaultMemory}"
    else "${writeText "${name}-default-memory.md" defaultMemory}";

  systemPromptPath =
    if systemPrompt == null then null
    else if lib.isPath systemPrompt || lib.isDerivation systemPrompt then "${systemPrompt}"
    else "${writeText "${name}-system-prompt.md" systemPrompt}";

  configSexp = writeText "${name}-config.sexp" ''
    (collar-config-v1
      (name . ${escapeStr name})
      (shell . ${escapeStr shell})
      (default-provider . ${toSexp defaultProvider})
      (default-model . ${toSexp defaultModel})
      (default-thinking . ${toSexp defaultThinking})
      (default-memory . ${toSexp defaultMemoryPath})
      (system-prompt . ${toSexp systemPromptPath})
      (base16 . ${toSexp base16})
      (settings . ${toSexp settings})
      (providers . ${toSexp checkedProviders})
      (secret-env . ${toSexp checkedSecretEnv}))
  '';

  extraPath = lib.makeBinPath extraShellPackages;

  shimSource = writeText "${name}-shim.c" ''
    #include <stdio.h>
    #include <stdlib.h>
    #include <string.h>
    #include <unistd.h>

    int main(int argc, char **argv) {
        (void)argc;
        setenv("COLLAR_DECLARED_CONFIG", COLLAR_CONFIG_PATH, 0);
        setenv("COLLAR_BIN_NAME", COLLAR_NAME, 0);
        if (COLLAR_EXTRA_PATH[0] != '\0') {
            const char *old = getenv("PATH");
            size_t len = strlen(COLLAR_EXTRA_PATH) + (old ? strlen(old) + 2 : 1);
            char *buf = malloc(len);
            if (buf != NULL) {
                if (old != NULL && old[0] != '\0')
                    snprintf(buf, len, "%s:%s", COLLAR_EXTRA_PATH, old);
                else
                    snprintf(buf, len, "%s", COLLAR_EXTRA_PATH);
                setenv("PATH", buf, 1);
            }
        }
        execv(COLLAR_CORE_BIN, argv);
        perror("collar: execv");
        return 127;
    }
  '';
in
assert builtins.deepSeq checkedSecretEnv true;
assert builtins.deepSeq checkedProviders true;
stdenv.mkDerivation {
  pname = name;
  version = collarCore.version;
  dontUnpack = true;

  buildPhase = ''
    runHook preBuild
    $CC -O2 -Wall -Wextra -Werror \
      -DCOLLAR_CONFIG_PATH='"${configSexp}"' \
      -DCOLLAR_NAME='"${name}"' \
      -DCOLLAR_CORE_BIN='"${collarCore}/bin/collar-core"' \
      -DCOLLAR_EXTRA_PATH='"${extraPath}"' \
      ${shimSource} -o "${name}"
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin"
    install -m 0755 "${name}" "$out/bin/${name}"
    ${lib.concatMapStringsSep "\n" (a: ''ln -s "${name}" "$out/bin/${a}"'') aliases}
    runHook postInstall
  '';

  meta = collarCore.meta // {
    mainProgram = name;
  };
}
