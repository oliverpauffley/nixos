{
  flake.modules.homeManager.base =
    {
      config,
      lib,
      pkgs,
      nix-colors,
      ...
    }:
    {
      programs.nushell = {
        enable = true;
        loadSessionVariables = true;
        environmentVariables = {
          "NODE_EXTRA_CA_CERTS" = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
        };
        extraEnv = ''
                    use std "path add"

                    path add "/run/current-system/sw/bin"
                    path add "/nix/var/nix/profiles/default/bin"

                    path add "${config.home.homeDirectory}/.nix-profile/bin"
                    path add "/etc/profiles/per-user/${config.home.username}/bin"
          	        path add "/run/wrappers/bin"
                    path add "~/.local/bin"

        '';
        extraConfig = ''
          let carapace_completer = {|place|
            ${lib.getExe pkgs.carapace} $place.command.0 nushell ...$place.command | from json
          }
          $env.config = {
           show_banner: false,
           completions: {
           case_sensitive: false # case-sensitive completions
           quick: true    # set to false to prevent auto-selecting completions
           partial: true    # set to false to prevent partial filling of the prompt
           algorithm: "fuzzy"    # prefix or fuzzy
           external: {
           # set to false to prevent nushell looking into $env.PATH to find more suggestions
               enable: true
           # set to lower can improve completion performance at the cost of omitting some options
               max_results: 100
               completer: $carapace_completer # check 'carapace_completer'
             }
           }
          }
        '';
      };
      programs.carapace = {
        enable = true;
        enableNushellIntegration = true;
      };
      programs.direnv.enableNushellIntegration = true;
      programs.nix-index.enableNushellIntegration = true;
      programs.zoxide.enableNushellIntegration = true;
      home.shell.enableNushellIntegration = true;

      services.gpg-agent.enableNushellIntegration = true;

    };
}
