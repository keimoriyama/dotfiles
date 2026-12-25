{
  sources,
  pkgs,
  ...
}: let
  sessionStart = ''
    #!${pkgs.bash}/bin/bash
    export CLAUDE_PLUGIN_ROOT=${sources.superpowers.src}
    exec ${pkgs.bash}/bin/bash ${sources.superpowers.src}/hooks/session-start
  '';
in {
  home.file = {
    # Codex には plugin の仕組みがないので、SessionStart hook を自前で配線する。
    ".local/share/superpowers/session-start" = {
      text = sessionStart;
      executable = true;
    };

    ".codex/hooks.json".text = builtins.toJSON {
      hooks.SessionStart = [
        {
          matcher = "startup|resume|clear|compact|fork";
          hooks = [
            {
              type = "command";
              command = "$HOME/.local/share/superpowers/session-start";
              additionalContextLimit = 5000;
            }
          ];
        }
      ];
    };
  };

  xdg.configFile."opencode/plugins/superpowers".source = sources.superpowers.src;
}
