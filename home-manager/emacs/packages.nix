{
  pkgs,
  epkgs,
  sources,
}: let
  inherit (pkgs) lib;

  # テストは配置しないので、パッケージのソースからも外す。
  elispSource = dir:
    lib.fileset.toSource {
      root = dir;
      fileset =
        lib.fileset.difference
        (lib.fileset.fileFilter (file: file.hasExt "el") dir)
        (lib.fileset.fileFilter (file: lib.hasSuffix "-tests.el" file.name) dir);
    };

  marimoRendererAssets = pkgs.stdenvNoCC.mkDerivation {
    pname = "marimo-renderer";
    version = "0.18.3";
    src = pkgs.fetchurl {
      name = "marimo-team.vscode-marimo-0.18.3.vsix";
      url = "https://open-vsx.org/api/marimo-team/vscode-marimo/0.18.3/file/marimo-team.vscode-marimo-0.18.3.vsix";
      sha256 = "e36ddf808c7ef60ecc28869f4d96b1904ee1d037488ae655c25098bfb3c1d661";
    };
    nativeBuildInputs = [pkgs.unzip];
    dontUnpack = true;
    installPhase = ''
      runHook preInstall
      mkdir -p "$out" "$TMPDIR/marimo-renderer"
      unzip -q "$src" "extension/dist/*" "extension/LICENSE.txt" \
        -d "$TMPDIR/marimo-renderer"
      cp -R "$TMPDIR/marimo-renderer/extension/dist/." "$out/"
      install -m 644 "$TMPDIR/marimo-renderer/extension/LICENSE.txt" "$out/LICENSE.txt"
      test -f "$out/renderer.mjs"
      runHook postInstall
    '';
  };
in rec {
  kei-lisp = epkgs.trivialBuild {
    pname = "kei-lisp";
    version = "0.1.0";
    src = elispSource ./lisp;
    packageRequires = [epkgs.agent-shell];
  };
  org-notion-sync = epkgs.trivialBuild {
    pname = "org-notion-sync";
    version = "0.1.0";
    src = elispSource ./org-notion-sync;
  };
  docudebug = epkgs.trivialBuild {
    pname = "docudebug";
    version = "0.1.0";
    src = elispSource ./docudebug;
  };
  # marimo.el と marimo-renderer.el は load-file-name と同じディレクトリから
  # 資源ファイルを探すので、.el と並べて配置する。
  marimo = epkgs.trivialBuild {
    pname = "marimo";
    version = "0.1.0";
    src = elispSource ./marimo;
    packageRequires = [emacs-egui];
    postInstall = ''
      lisp="$out/share/emacs/site-lisp"
      install -m 644 ${./marimo/marimo-renderer.html} "$lisp/marimo-renderer.html"
      install -m 644 ${./marimo/marimo-lsp-compat.py} "$lisp/marimo-lsp-compat.py"
      # .nosearch で、資源ディレクトリを load-path の自動追加から外す。
      mkdir "$lisp/marimo-renderer-vendor"
      touch "$lisp/marimo-renderer-vendor/.nosearch"
      cp -Rs ${marimoRendererAssets}/. "$lisp/marimo-renderer-vendor/"
    '';
  };
  yatex = epkgs.melpaBuild {
    pname = "yatex";
    version = "0.0.1";
    src = sources.emacs-yatex.src;
    patches = [./patches/yatexlib.diff];
    ignoreCompilationError = true;
  };
  nano-modeline = epkgs.melpaBuild {
    pname = "nano-modeline";
    src = sources.emacs-nano-modeline.src;
    version = "0.0.1";
  };
  typst-ts-mode = epkgs.melpaBuild {
    pname = "typst-ts-mode";
    src = sources.emacs-typst-ts-mode.src;
    version = "0.0.1";
    # LIMITATION: upstream marks `define-compilation-mode` with an autoload
    # cookie, so the whole form is copied into the autoloads file and runs
    # before compile.el is loaded (void-function define-compilation-mode).
    postPatch = ''
      sed -i '/^;;;###autoload$/{N;/\n(define-compilation-mode/s/^;;;###autoload\n//}' typst-ts-compile.el
    '';
  };
  eglot-x = epkgs.melpaBuild {
    pname = "eglot-x";
    src = sources.emacs-eglot-x.src;
    version = "0.0.1";
    packageRequires = [
      epkgs.project
      epkgs.eglot
      epkgs.xref
    ];
  };
  agent-shell-notifications = epkgs.melpaBuild {
    pname = "agent-shell-notifications";
    src = sources.emacs-agent-shell-notifications.src;
    version = "0.1.0";
    # The knockknock provider requires the knockknock package, which isn't
    # packaged in nixpkgs, so byte-compiling it would fail. We use a custom
    # macOS provider anyway (libnotify needs D-Bus, absent on darwin), so drop
    # it along with the test file rather than disabling error checking wholesale.
    preBuild = ''
      rm -f agent-shell-notifications-knockknock.el agent-shell-notifications-tests.el
    '';
    packageRequires = [epkgs.agent-shell];
  };
  agent-shell-attention = epkgs.melpaBuild {
    pname = "agent-shell-attention";
    src = sources.emacs-agent-shell-attention.src;
    version = "0.0.5";
    packageRequires = [epkgs.agent-shell];
  };
  agent-shell-tramp = epkgs.melpaBuild {
    pname = "agent-shell-tramp";
    src = sources.emacs-agent-shell-tramp.src;
    version = "0.2.0";
    preBuild = ''
      rm -f agent-shell-tramp-tests.el
    '';
    packageRequires = [
      epkgs.agent-shell
      epkgs.acp
    ];
  };
  arto = epkgs.melpaBuild {
    pname = "arto";
    src = sources.emcas-arto.src;
    version = "0.0.1";
  };
  rsync-mode = epkgs.melpaBuild {
    pname = "rsync-mode";
    src = ./rsync-mode;
    version = "0.1.0";
    files = ''("rsync-mode.el")'';
    packageRequires = [epkgs.spinner];
  };
  emacs-egui = epkgs.melpaBuild {
    pname = "emacs-egui";
    version = "0.1.0-unstable-${sources.emacs-egui.date}";
    src = sources.emacs-egui.src;
    patches = [./patches/emacs-egui-utf8.diff];
    files = ''("lisp/*.el")'';
    postPatch = ''
      # marimo's official renderer and its chunks use the .mjs extension.
      substituteInPlace lisp/emacs-egui.el \
        --replace-fail '("js"   "text/javascript; charset=utf-8")' '((or "js" "mjs") "text/javascript; charset=utf-8")'
    '';
    meta = {
      description = "Web and native runtimes for egui applications in Emacs";
      homepage = "https://github.com/nohzafk/emacs-egui";
      license = pkgs.lib.licenses.mit;
    };
  };
}
