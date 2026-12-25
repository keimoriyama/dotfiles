{
  pkgs,
  lib,
  inputs,
  sources,
  isWork ? false,
  ...
}: let
  inherit (pkgs.stdenv.hostPlatform) system isDarwin;

  opencodeSandbox = pkgs.callPackage ./opencode/sandbox-plugin.nix {};

  # LIMITATION: Bash ツールを OS で隔離するのは macOS だけ。Linux では bubblewrap と ripgrep が
  # 要るが未検証なので、external_directory の制限しか効かない。
  # superpowers の skill は plugin が Nix store から直接登録するので、
  # skill が参照する補助ファイルを読めるようにする。
  # 属性名には store パスの文字列コンテキストを持たせられないので外す。
  # store パスへの依存は superpowers.nix の plugin の symlink が保つ。
  superpowersPath = builtins.unsafeDiscardStringContext "${sources.superpowers.src}";
  opencodeConfig =
    lib.recursiveUpdate (lib.importJSON ./opencode/opencode.json) {
      permission.external_directory."${superpowersPath}/**" = "allow";
    }
    // lib.optionalAttrs isDarwin {
      plugin = ["file://${opencodeSandbox}/lib/node_modules/opencode-sandbox/dist/index.js"];
    };

  # ユーザースコープの MCP サーバーは ~/.claude.json に入り、CLI が書き換えるので Nix で管理できない。
  # 代わりに起動時に --mcp-config で渡す。
  # --mcp-config は可変長なので、= で値を結合しないと後続のプロンプトやサブコマンドを取り込んでしまう。
  # LIMITATION: claude-agent-acp 経由のセッションにはこの MCP サーバーは渡らない。
  claudeMcpConfig = pkgs.writeText "claude-mcp.json" (builtins.toJSON {
    mcpServers.textlint = {
      type = "stdio";
      command = "textlint";
      args = ["--mcp"];
      # ToolSearch による遅延読み込みをせず、ツール定義を常にコンテキストへ載せる。
      alwaysLoad = true;
    };
  });
  # 業務用マシンの opencode.json は Nix で管理しないので、MCP サーバーだけを
  # OPENCODE_CONFIG で重ねる。agent-shell の Sarashina チャットは自前の値で上書きする。
  opencodeMcpConfig = pkgs.writeText "opencode-mcp.json" (builtins.toJSON {
    inherit (opencodeConfig) mcp;
  });
  opencode = inputs.llm-agents.packages.${system}.opencode;
  opencodeWithMcp = pkgs.symlinkJoin {
    name = "opencode-with-mcp";
    paths = [opencode];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      wrapProgram $out/bin/opencode --set-default OPENCODE_CONFIG ${opencodeMcpConfig}
    '';
    inherit (opencode) meta;
  };

  claude-code = pkgs.symlinkJoin {
    name = "claude-code-with-mcp";
    paths = [inputs.llm-agents.packages.${system}.claude-code];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      wrapProgram $out/bin/claude --add-flags "--mcp-config=${claudeMcpConfig}"
    '';
  };
in {
  home.packages = with inputs.llm-agents.packages.${system};
    [
      claude-code
      claude-agent-acp
      (
        if isWork
        then opencodeWithMcp
        else opencode
      )
      pi
    ]
    # 業務用マシンでは codex 系を入れない。
    ++ lib.optionals (!isWork) ([codex-acp] ++ lib.optional isDarwin pkgs.chatgpt);

  # プロジェクト外のパスは ~/ghq とスキル置き場だけ許す。
  # 業務用マシンでは既存の opencode.json を上書きしないよう管理しない。
  xdg.configFile."opencode/opencode.json" = lib.mkIf (!isWork) {
    text = builtins.toJSON opencodeConfig;
  };

  # Bash ツールはホーム配下では ~/ghq だけを読み書きでき、通信先は許可リストに限る。
  # 設定はプロジェクト外に置き、サンドボックス内のコマンドから書き換えられないようにする。
  xdg.configFile."opencode-sandbox/config.json" = lib.mkIf isDarwin {
    source = ./opencode/sandbox-config.json;
  };

  # agent-shell の Sarashina チャットが OPENCODE_CONFIG で渡す設定。
  # ファイル名が opencode.json ではないので、素の opencode は読み込まない。
  xdg.configFile."opencode/sarashina.json".source = ./opencode/sarashina.json;
}
