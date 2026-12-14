# nixpkgs に無いツール。
{
  pkgs,
  lib,
  inputs,
  ...
}: {
  home.packages =
    [
      (pkgs.callPackage ./suiko {inherit (inputs) suiko;})
    ]
    ++ lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
      inputs.arto.packages.${pkgs.stdenv.hostPlatform.system}.default
      inputs.mole.packages.${pkgs.stdenv.hostPlatform.system}.mole
    ];
}
