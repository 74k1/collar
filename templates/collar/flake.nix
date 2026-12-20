{
  description = "My collar, configured here";

  inputs.collar.url = "path:../..";

  # Install: nix profile add .
  outputs = { collar, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
    in
    {
      packages = collar.inputs.nixpkgs.lib.genAttrs systems (system:
        let
          pkgs = collar.inputs.nixpkgs.legacyPackages.${system};
        in
        {
          default = collar.lib.mkCollar {
            inherit pkgs;

            # Every argument is optional; these are the defaults.
            name = "collar"; # binary name + ANSI Shadow logo
            aliases = [ ]; # more names for it in bin/, such as [ "cl" "lsh" ]
            shell = "bash"; # single shell tool: "bash", "nu", "zsh", "sh"

            settings = {
              style = "leash";          # "leash" | "buckle" | "heel" | "choker"
              palette = "default";      # "default" | "terminal" | Base16 preset | "custom"
              themeBackground = false;  # false: transparent terminal bg (btop-style), true: theme base00
              panel = "frameless";      # "frameless" | "hairline" | "recessed"
              detail = "compact";       # "collapsed" | "compact" | "expanded"
              showThoughts = true;
              diff = "difftastic";      # "difftastic" | "unified"
              diffLimit = 50;
              bell = "unfocused";       # "off" | "unfocused" | "always"
              notify = "unfocused";     # "off" | "unfocused" | "always"
              progress = true;
              kittyKeys = true;
              egressGate = "ask";       # "ask" | "redact" | "off"
              leash = "off";            # "off" | "vault-shield" | "workspace" (Linux Landlock)
              # budget = 5.0;           # optional USD spend cap per session
              spinner = "random";
              spinnerLabel = "random";
              nsfw = true;
              copyOnSelect = true;
              showHardwareCursor = false;
              defaultTimeoutS = 120;
            };

            # Optional Base16 theme (e.g. Stylix `config.lib.stylix.colors.withHashtag`):
            # base16 = { base00 = "#07060b"; ... base0F = "#b967ff"; };

            # Optional immutable operator instructions (stored read-only in /nix/store):
            systemPrompt = ./system.md;

            # Optional seed copied once to ~/.local/state/collar/memory.md on a fresh machine.
            # Supports <!-- if:nixos --> / <!-- if:not-nixos --> / <!-- else --> / <!-- endif -->.
            defaultMemory = ./memory.md;

            # Secrets read lazily from runtime paths (agenix / sops-nix):
            # secretEnv.ANTHROPIC_API_KEY = "/run/agenix/anthropic";
            # secretEnv.OPENROUTER_API_KEY = "/run/agenix/openrouter";

            # Custom providers; apiKeyFile stays out of the store:
            # defaultProvider = "my-proxy";
            # defaultModel = "claude-sonnet-4-5";
            # defaultThinking = "medium"; # for a model that has this level and remembers none; see collar(1), Thinking
            # providers.my-proxy = {
            #   baseUrl = "https://llm.example.com/v1";
            #   api = "openai-chat"; # "anthropic" | "openai-chat" | "openai-responses"
            #   apiKeyFile = "/run/agenix/llm-proxy";
            #   models = [ "claude-sonnet-4-5" ];
            # };
          };
        });
    };
}
