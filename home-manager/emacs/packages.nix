{
  pkgs,
  epkgs,
  sources,
}: {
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
  agent-shell-dashboard = epkgs.melpaBuild {
    pname = "agent-shell-dashboard";
    src = sources.emacs-agent-shell-dashboard.src;
    version = "0.1.0";
    packageRequires = [
      epkgs.agent-shell
      # Optional at runtime — (require 'modus-themes nil t) — but needed so
      # byte-compilation resolves its faces. projectile stays out: it's only
      # reached through fboundp guards.
      epkgs.modus-themes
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
