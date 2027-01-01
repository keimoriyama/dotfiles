{
  pkgs,
  lib,
  isWork ? false,
  ...
}: {
  home.packages = lib.optionals pkgs.stdenv.hostPlatform.isDarwin (
    # 業務用マシンでは Chrome は会社の配布物を使う。
    lib.optional (!isWork) pkgs.google-chrome
    # 業務用マシンでは Zoom は会社の配布物を使う。
    ++ lib.optional (!isWork) pkgs.brewCasks.zoom
  );
}
