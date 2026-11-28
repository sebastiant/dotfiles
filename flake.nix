{
  description = "NixOS, nix-darwin and home-manager configurations for a ThinkPad T14 (NixOS and Debian) and a MacBook";
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    nixos-hardware.url = "github:nixos/nixos-hardware/master";
    nur.url = "github:nix-community/nur";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # nixpkgs dropped x86_64-darwin in 26.11; 26.05 supports it until the end of 2026
    nixpkgs-darwin.url = "github:nixos/nixpkgs/nixpkgs-26.05-darwin";
    home-manager-darwin = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs-darwin";
    };
    darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.05";
      inputs.nixpkgs.follows = "nixpkgs-darwin";
    };
    syncorate-el.url = "github:sebastiant/syncorate.el";
    git-mob = {
      url = "github:frost/git-mob/main";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    swarm = {
      url = "github:swarm-game/swarm";
      flake = false;
    };
    combobulate = {
      url = "github:mickeynp/combobulate";
      flake = false;
    };
  };

  outputs = { combobulate, swarm, git-mob, syncorate-el, darwin, home-manager-darwin, home-manager, nur, nixos-hardware, nixpkgs, ... }:
    let
      overlays = [
        nur.overlays.default
        syncorate-el.overlays.emacs
        (import ./programs/emacs/swarm.nix swarm)
        (import ./programs/emacs/combobulate.nix combobulate.outPath)
        (import ./programs/emacs/overlay.nix)
        git-mob.overlays.default
      ];
      homeManagerFor = host: {
        home-manager.useUserPackages = true;
        home-manager.users.sebastian = {
          nixpkgs.overlays = overlays;
          imports = [ ./hosts/${host}/home.nix ];
        };
      };
    in {
      nixosConfigurations.t14 = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        modules = [
          nixos-hardware.nixosModules.lenovo-thinkpad-t14
          ./hosts/t14-nixos/configuration.nix
          home-manager.nixosModules.home-manager
          (homeManagerFor "t14-nixos")
        ];
      };
      darwinConfigurations.macbook = darwin.lib.darwinSystem {
        system = "x86_64-darwin";
        modules = [
          ./hosts/macbook/darwin-configuration.nix
          home-manager-darwin.darwinModules.home-manager
          (homeManagerFor "macbook")
        ];
      };
      # Standalone home-manager setup for Debian on the T14. No longer in use,
      # kept buildable for reference.
      homeConfigurations.debian = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          system = "x86_64-linux";
          inherit overlays;
        };
        modules = [
          ./hosts/t14-debian/home.nix
          {
            home = {
              username = "sebastian";
              homeDirectory = "/home/sebastian";
              stateVersion = "26.05";
            };
          }
        ];
      };
    };
}
