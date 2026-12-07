{
  description = "Suvash's NixOS+Darwin Flakes";

  nixConfig = {
    extra-substituters = [
      "https://nix-community.cachix.org"
      "https://cache.nixos-cuda.org"
      "https://cache.numtide.com"
      "https://suvash.cachix.org"
    ];
    extra-trusted-public-keys = [
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M="
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
      "suvash.cachix.org-1:ZJaRn/gUWxarb/rtYiP3njBLUBw+JYpKSg9dDS0NKjM="
    ];
  };

  inputs = {
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    nixpkgs-stable.url = "github:nixos/nixpkgs/nixos-26.11";
    nixpkgs-master.url = "github:nixos/nixpkgs/master";

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.11";
      inputs.nixpkgs.follows = "nixpkgs-stable";
    };

    nixos-hardware.url = "github:nixos/nixos-hardware";

    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs-stable";
    };

    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs-stable";
    };

    llama-cpp = {
      url = "github:ggml-org/llama.cpp/b13043";
      flake = false;
    };

    nixpkgs-llama-cpp = {
      # llama.cpp is expensive to build, so update its recipe/toolchain only deliberately
      url = "github:nixos/nixpkgs/2610b126a83c34d9dfb49c2981860d1699d885ae";
    };

    llm-agents = {
      url = "github:numtide/llm-agents.nix";
    };

    lsp-zero-nvim-3 = {
      url = "github:VonHeikemen/lsp-zero.nvim/v3.x";
      flake = false;
    };
  };

  outputs = {
    self,
    nixpkgs-unstable,
    nixpkgs-stable,
    home-manager,
    nix-darwin,
    ...
  } @ inputs: let
    inherit (self) outputs;
    # Supported systems for your flake packages, shell, etc.
    x86linux = "x86_64-linux";
    adarwin = "aarch64-darwin";
    systems = [x86linux adarwin];
    forAllSystems = nixpkgs-stable.lib.genAttrs systems;
  in {
    # Custom packages, available through 'nix build', 'nix shell', etc
    packages =
      forAllSystems
      (system: import ./pkgs nixpkgs-stable.legacyPackages.${system});
    # nix fmt
    formatter =
      forAllSystems
      (system: nixpkgs-unstable.legacyPackages.${system}.alejandra);
    # overlays
    overlays = import ./overlays {inherit inputs;};
    # shareable nixos modules
    nixosModules = import ./modules/nixos;
    # shareable darwin modules
    darwinModules = import ./modules/darwin;
    # shareable home manager modules
    homeManagerModules = import ./modules/home-manager;

    # devshell
    devShells =
      forAllSystems
      (system: let
        pkgs = nixpkgs-unstable.legacyPackages.${system};
      in {
        default = pkgs.mkShell {
          packages = with pkgs; [
            # Nix tooling
            nil
            nix-tree

            # Secrets
            sops
            age
            ssh-to-age

            # dev
            bun
          ];
        };
      });

    # sudo nixos-rebuild switch --flake .#hostname
    nixosConfigurations = {
      paathshala = nixpkgs-stable.lib.nixosSystem rec {
        system = x86linux;
        specialArgs = {inherit inputs outputs;};
        modules = [./hosts/paathshala/configuration.nix];
      };

      lle = nixpkgs-stable.lib.nixosSystem rec {
        system = x86linux;
        specialArgs = {inherit inputs outputs;};
        modules = [./hosts/lle/configuration.nix];
      };

      karkhana = nixpkgs-stable.lib.nixosSystem rec {
        system = x86linux;
        specialArgs = {inherit inputs outputs;};
        modules = [./hosts/karkhana/configuration.nix];
      };
    };

    # First time: nix run nix-darwin -- switch --flake .#nepathya
    # darwin-rebuild build --flake .#hostname
    darwinConfigurations = {
      nepathya = nix-darwin.lib.darwinSystem rec {
        specialArgs = {inherit inputs outputs;};
        modules = [./hosts/nepathya/configuration.nix];
      };
    };

    # First time : nix run home-manager/release-26.11 -- switch --flake .#username@hostname
    # Then after : home-manager switch --flake .#username@hostname
    homeConfigurations = {
      "suvash@paathshala" = home-manager.lib.homeManagerConfiguration {
        pkgs =
          nixpkgs-stable.legacyPackages.${x86linux}; # required by home-manager
        extraSpecialArgs = {inherit inputs outputs;};
        modules = [./hosts/paathshala/home-manager.nix];
      };

      "suvash@karkhana" = home-manager.lib.homeManagerConfiguration {
        pkgs =
          nixpkgs-stable.legacyPackages.${x86linux}; # required by home-manager
        extraSpecialArgs = {inherit inputs outputs;};
        modules = [./hosts/karkhana/home-manager.nix];
      };

      "suvash@nepathya" = home-manager.lib.homeManagerConfiguration {
        pkgs =
          nixpkgs-stable.legacyPackages.${adarwin}; # required by home-manager
        extraSpecialArgs = {inherit inputs outputs;};
        modules = [./hosts/nepathya/home-manager.nix];
      };
    };
  };
}
