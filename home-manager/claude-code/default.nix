{
  config,
  sources,
  lib,
  pkgs,
  isWork ? false,
  ...
}: let
  # リポジトリ同梱の .claude-plugin/marketplace.json を持つ plugin。
  # settings.json の extraKnownMarketplaces がこの置き場を指し、Claude Code は
  # コピーせずにこの場所から直接読む。skill や hook の配線は Claude Code に任せる。
  # Claude Code 以外へ skill を配るのは agent-skills.nix の役目。
  marketplaces = {
    superpowers = sources.superpowers.src;
    natural-japanese = sources.natural-japanese.src;
  };
  # dotfiles 側を実体にして symlink する。編集が switch なしで即反映される。
  link = path: config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/ghq/github.com/keimoriyama/dotfiles/home-manager/claude-code/${path}";

  # statusline の出し分け。仕事用は Enterprise 契約でレート制限が stdin に来ず、
  # OAuth 経由の Org バー (今月のクレジット消費) だけが意味を持つ。
  # 個人用は Pro/Max で 5h/7d の使用率が stdin に来るので、OAuth 取得は止めて
  # Org バーも隠す。
  statuslineArgs =
    if isWork
    then ""
    else " --hide org";
  statuslineScript = pkgs.writeShellScript "claude-statusline" ''
    ${pkgs.lib.optionalString (!isWork) "export CLAUDE_USAGE_LINE_NO_FETCH=1"}
    exec claude-usage-line${statuslineArgs}
  '';

  pathGuard =
    pkgs.writers.writePython3 "claude-path-guard" {
      libraries = [pkgs.python3Packages.pydantic];
    }
    (builtins.readFile ./path-guard.py);
in {
  home.file =
    lib.mapAttrs' (name: src:
      lib.nameValuePair ".local/share/claude-marketplaces/${name}" {source = src;})
    marketplaces
    // {
      ".claude/settings.json" = {
        source = link "settings.json";
        force = true;
      };

      # settings.json からはこのスクリプトを呼ぶだけにして、
      # 仕事用と個人用の差分をここに閉じ込める。
      ".claude/statusline.sh".source = statuslineScript;

      # ファイル系ツールの PreToolUse hook。Bash 側は settings.json の sandbox が受け持つ。
      ".claude/path-guard".source = pathGuard;

      # PreToolUse hook が読む。危険な操作をブロックしつつ代替手段を伝える。
      ".config/guard-and-guide/rules.toml".source = link "guard-and-guide-rules.toml";
    };
}
