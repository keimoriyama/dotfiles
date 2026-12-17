# AI エージェントが org-files を任意のディレクトリから読むための CLI。
{pkgs, ...}: let
  # TODO・agenda・journal・org-roam ノードの解析は org_query.py が担う。
  # 行長は ruff (120) に合わせ、flake8 の既定 (79) では検査しない。
  orgQuery = pkgs.writers.writePython3 "org-query" {
    flakeIgnore = ["E501" "W503"];
  } (builtins.readFile ./org_query.py);
in {
  home.packages = [
    (pkgs.writeShellApplication {
      name = "org-files";
      runtimeInputs = with pkgs; [ripgrep fd coreutils];
      text = ''
        root="''${ORG_FILES_ROOT:-$HOME/ghq/github.com/keimoriyama/org-files}"
        export ORG_FILES_ROOT="$root"
        cmd="''${1:-}"
        [ "$#" -gt 0 ] && shift

        # list と search は既定で archive/ を除く。先頭に --include-archive を付けると含める。
        archive=exclude
        if [ "$cmd" = list ] || [ "$cmd" = search ]; then
          if [ "''${1:-}" = --include-archive ]; then
            archive=include
            shift
          fi
        fi

        case "$cmd" in
        root)
          echo "$root"
          ;;
        list)
          # 引数は fd にそのまま渡す (例: org-files list -e org tasks)
          if [ "$archive" = exclude ]; then
            fd --type f --extension org --exclude archive "$@" . "$root"
          else
            fd --type f --extension org "$@" . "$root"
          fi
          ;;
        search)
          # 引数は rg にそのまま渡す (例: org-files search -i 'TODO.*foo')
          if [ "$archive" = exclude ]; then
            rg --glob '*.org' --glob '!archive' "$@" "$root"
          else
            rg --glob '*.org' "$@" "$root"
          fi
          ;;
        cat)
          # root からの相対パスを受け取る
          cat "$root/$1"
          ;;
        write | append)
          # 標準入力を root からの相対パスへ書く (write は上書き、append は追記)。
          # 絶対パスと .. を含むパスは root の外に出るので拒否する。
          path="''${1:-}"
          case "$path" in
          "" | /* | *..*)
            echo "org-files $cmd: 相対パスを root 配下で指定すること" >&2
            exit 2
            ;;
          esac
          mkdir -p "$(dirname "$root/$path")"
          if [ "$cmd" = write ]; then
            cat >"$root/$path"
          else
            cat >>"$root/$path"
          fi
          ;;
        todo | agenda | journal | journal-add | node)
          exec ${orgQuery} "$cmd" "$@"
          ;;
        *)
          echo "usage: org-files {root|list|search|cat|write|append|todo|agenda|journal|journal-add|node} [args...]" >&2
          exit 2
          ;;
        esac
      '';
    })
  ];
}
