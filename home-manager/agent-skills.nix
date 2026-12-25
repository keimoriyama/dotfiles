{
  sources,
  lib,
  ...
}: let
  emacs-skills = sources.emacs-skills.src;
  suiko = sources.suiko.src;
  superpowers = sources.superpowers.src;
  natural-japanese = sources.natural-japanese.src;

  # Claude Code には plugin として入れる source。~/.claude/skills にも置くと
  # 同じ skill が二重に見えるので、共有の ~/.agents/skills にだけ置く。
  claudePluginSources = {inherit superpowers natural-japanese;};

  skillNames = src:
    lib.attrNames
    (lib.filterAttrs (_: type: type == "directory")
      (builtins.readDir "${src}/skills"));

  agentsOnly = from: src:
    lib.genAttrs (skillNames src) (_: {
      inherit from;
      agents = ["agents"];
    });
in {
  programs.agent-skills = {
    enable = true;

    # idPrefix を付けると skills/emacs/<name>/SKILL.md とネストされ、
    # エージェント側の探索がトップレベルのみだと拾われない。各 source の
    # skill ID に衝突はないのでフラットに置く。
    sources =
      {
        emacs = {
          path = emacs-skills;
          subdir = "skills";
        };
        suiko = {
          path = suiko;
          subdir = "skills";
        };
        personal = {
          path = ./agents/skills;
        };
      }
      // lib.mapAttrs (_: path: {
        inherit path;
        subdir = "skills";
      })
      claudePluginSources;
    # emacs-skills は実際に使う skill だけを入れる。
    skills.enable = ["emacsclient"];
    skills.enableAll = [
      "personal"
      "suiko"
    ];
    skills.explicit = lib.concatMapAttrs agentsOnly claudePluginSources;
    targets.agents.enable = true;
    targets.claude.enable = true;
  };
}
