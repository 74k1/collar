{
  description = "My scsh, configured here";

  inputs.scsh.url = "path:../..";

  # Install: nix profile add .
  outputs = { scsh, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
    in
    {
      packages = scsh.inputs.nixpkgs.lib.genAttrs systems (system:
        let
          pkgs = scsh.inputs.nixpkgs.legacyPackages.${system};
        in
        {
          default = scsh.lib.mkScsh {
            inherit pkgs;

            # Every argument is optional; these are the defaults.
            name = "scsh"; # binary name + ANSI Shadow logo
            shell = "bash"; # single shell tool: "bash", "nu", "zsh", "sh"

            settings = {
              spinner = "random";
              spinnerLabel = "random";
              nsfw = true;
              copyOnSelect = true;
              showHardwareCursor = false;
              defaultTimeoutS = 120;
            };

            # Secrets read lazily from runtime paths (agenix / sops-nix):
            # secretEnv.ANTHROPIC_API_KEY = "/run/agenix/anthropic";
            # secretEnv.OPENROUTER_API_KEY = "/run/agenix/openrouter";

            # Custom providers; apiKeyFile stays out of the store:
            # defaultProvider = "my-proxy";
            # defaultModel = "claude-sonnet-4-5";
            # defaultThinking = "medium"; # "off" | "minimal" | "low" | "medium" | "high" | "xhigh" | "max"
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
