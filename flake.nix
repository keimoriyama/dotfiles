{
  description = "My flake";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-darwin = {
      url = "github:LnL7/nix-darwin";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-tramp-rpc = {
      url = "github:ArthurHeymans/emacs-tramp-rpc";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    org-babel.url = "github:emacs-twist/org-babel";
    flake-parts.url = "github:hercules-ci/flake-parts";
    brew-nix = {
      url = "github:BatteredBunny/brew-nix";
      inputs.nix-darwin.follows = "nix-darwin";
      inputs.brew-api.follows = "brew-api";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    brew-api = {
      url = "github:BatteredBunny/brew-api";
      flake = false;
    };
    llm-agents.url = "github:numtide/llm-agents.nix";
    agent-skills-nix = {
      url = "github:Kyure-A/agent-skills-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-skills = {
      url = "github:xenodium/emacs-skills";
      flake = false;
    };
    suiko = {
      url = "github:nwiizo/suiko";
      flake = false;
    };
    superpowers = {
      url = "github:obra/superpowers";
      flake = false;
    };
    # 仕事の日本語文書を書く・直す skill (natural-japanese, critical-thinking)。
    natural-japanese = {
      url = "github:coji/natural-japanese";
      flake = false;
    };
    # Markdown ビューア。上流 flake でソースからビルドする。
    arto = {
      url = "github:arto-app/Arto";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    mole = {
      url = "github:tw93/mole/main";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixos-wsl = {
      url = "github:nix-community/NixOS-WSL";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # PreToolUse hook で危険な読み取り・コマンド実行をブロックし、代替手段を提示する。
    guard-and-guide = {
      url = "github:kawarimidoll/guard-and-guide";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Claude Code の transcript と設定を集計し、利用状況や失敗傾向を診断する。
    cclens = {
      url = "github:lambdalisue/cclens";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs @ {
    flake-parts,
    nixpkgs,
    nix-darwin,
    home-manager,
    nixos-wsl,
    agent-skills-nix,
    emacs-overlay,
    emacs-tramp-rpc,
    brew-nix,
    ...
  }:
    flake-parts.lib.mkFlake {inherit inputs;} ({self, ...}: let
      darwinSystem = "aarch64-darwin";
      nixosSystem = "x86_64-linux";
      username = "kei";
      workUsername = "kei.moriyama";

      # システムと home-manager で同じ pkgs を共有する。
      nixpkgsConfig = {
        config.allowUnfree = true;
        overlays = [
          (import emacs-overlay)
          emacs-tramp-rpc.overlays.default
          brew-nix.overlays.default
        ];
      };

      # flake input は個別に渡さず `inputs` にまとめ、各モジュールで inputs.<name> として参照する。
      mkSpecialArgs = username: isWork: {
        inherit inputs username isWork;
      };

      homeModules = [
        ./home-manager/default.nix
        agent-skills-nix.homeManagerModules.default
      ];

      # nix-darwin / NixOS に home-manager を組み込むモジュール。
      mkHomeManagerModule = specialArgs: {
        nixpkgs = nixpkgsConfig;
        home-manager = {
          useGlobalPkgs = true;
          useUserPackages = true;
          extraSpecialArgs = specialArgs;
          users.${specialArgs.username}.imports = homeModules;
        };
      };

      mkDarwinConfiguration = username: isWork: let
        specialArgs = mkSpecialArgs username isWork;
      in
        nix-darwin.lib.darwinSystem {
          system = darwinSystem;
          inherit specialArgs;
          modules = [
            ./hosts/darwin/default.nix
            home-manager.darwinModules.home-manager
            (mkHomeManagerModule specialArgs)
          ];
        };
    in {
      systems = [darwinSystem nixosSystem];

      perSystem = {pkgs, ...}: {
        apps.update = {
          type = "app";
          program = toString (pkgs.writeShellScript "update-script" ''
            set -e
            config="''${1:-my-config}"
            echo "Updating nix-darwin and home-manager ($config)..."
            sudo env HOME="$HOME" USER="$USER" LOGNAME="$LOGNAME" \
              nix run path:${nix-darwin} -- switch --flake ${self.outPath}#"$config"
            echo "update complete"
          '');
        };

        formatter = pkgs.alejandra;
      };

      flake = {
        darwinConfigurations.my-config = mkDarwinConfiguration username false;
        darwinConfigurations.work-config = mkDarwinConfiguration workUsername true;

        homeConfigurations.myHomeConfig = home-manager.lib.homeManagerConfiguration {
          pkgs = import nixpkgs (nixpkgsConfig // {system = darwinSystem;});
          extraSpecialArgs = mkSpecialArgs username false;
          modules = homeModules;
        };

        nixosConfigurations.my-config = let
          specialArgs = mkSpecialArgs username false;
        in
          nixpkgs.lib.nixosSystem {
            system = nixosSystem;
            inherit specialArgs;
            modules = [
              nixos-wsl.nixosModules.wsl
              ./hosts/nixos-wsl/default.nix
              home-manager.nixosModules.home-manager
              (mkHomeManagerModule specialArgs)
            ];
          };
      };
    });
}
