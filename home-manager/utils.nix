{pkgs, ...}: {
  home.packages = with pkgs; [
    tree-sitter
    curl
    rsync
    ghq
    gh
    ripgrep
    ghostscript
    nvfetcher
    hugo
    fzf
    tree
    udev-gothic
    nerd-fonts.symbols-only
  ];
}
