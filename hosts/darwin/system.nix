{
  pkgs,
  username,
  ...
}: let
  macskk = pkgs.brewCasks.macskk;

  # 署名を保つため、公式の dmg から pkg を無加工で取り出す。
  macskkPkg = pkgs.runCommand "macSKK-${macskk.version}.pkg" {nativeBuildInputs = [pkgs._7zz];} ''
    7zz x ${macskk.src}
    cp macSKK-${macskk.version}.pkg $out
  '';
in {
  # Determinate Nix manages the Nix installation via its own daemon, which
  # conflicts with nix-darwin's native management. Disabling it lets the two
  # coexist. With nix.enable = false, nix-darwin refuses to manage any other
  # nix.* option (package/settings/optimise), so those are configured through
  # Determinate instead (e.g. /etc/nix/nix.custom.conf); it enables flakes and
  # nix-command by default.
  nix.enable = false;

  system = {
    primaryUser = username;
    stateVersion = 6;
    defaults = {
      NSGlobalDomain = {
        AppleShowAllExtensions = true;
        "com.apple.sound.beep.feedback" = 0;
        "com.apple.sound.beep.volume" = 0.0;
      };
      finder = {
        AppleShowAllFiles = false;
        AppleShowAllExtensions = true;
      };
      dock = {
        autohide = true;
        show-recents = false;
        orientation = "bottom";
        static-only = true;
        tilesize = 32;
      };
    };
    keyboard = {
      enableKeyMapping = true;
      remapCapsLockToControl = true;
    };
  };

  # 入力メソッドは /Library/Input Methods に実体が必要なため、署名済みの pkg を installer で入れる。
  # アプリ側で先に更新した版を巻き戻さないよう、更新の有無は最後に入れた pkg のパスで判定する。
  system.activationScripts.extraActivation.text = ''
    macskkPkg="${macskkPkg}"
    macskkStamp="/var/db/nix-darwin-macskk"
    if [ ! -d "/Library/Input Methods/macSKK.app" ] ||
      [ "$(/bin/cat "$macskkStamp" 2>/dev/null || true)" != "$macskkPkg" ]; then
      echo "installing macSKK..." >&2
      if /usr/sbin/installer -pkg "$macskkPkg" -target /; then
        echo "$macskkPkg" > "$macskkStamp"
      else
        echo "warning: macSKK をインストールできませんでした。次回の適用時に再試行します。" >&2
      fi
    fi
  '';
}
