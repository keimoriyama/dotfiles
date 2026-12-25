# nixpkgs に無いツール。
{
  pkgs,
  lib,
  inputs,
  sources,
  ...
}: {
  home.packages =
    [
      (pkgs.callPackage ./suiko {suiko = sources.suiko.src;})
    ]
    ++ lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
      inputs.arto.packages.${pkgs.stdenv.hostPlatform.system}.default
      inputs.mole.packages.${pkgs.stdenv.hostPlatform.system}.mole
    ];
}
