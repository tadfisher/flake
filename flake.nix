{
  description = "Tad's Nix configurations";

  inputs = {
    agent-shell = {
      url = "github:xenodium/agent-shell";
      flake = false;
    };
    android-nixpkgs = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:tadfisher/android-nixpkgs";
    };
    claude-code-ide = {
      url = "github:manzaltu/claude-code-ide.el";
      flake = false;
    };
    claude-code-nix = {
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:sadjow/claude-code-nix";
    };
    eglot-booster = {
      url = "github:jdtsmith/eglot-booster";
      flake = false;
    };
    emacs-overlay = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:nix-community/emacs-overlay";
    };
    firefox-gnome-theme = {
      url = "github:rafaelmardojai/firefox-gnome-theme";
      flake = false;
    };
    home-manager = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:nix-community/home-manager";
    };
    ligature-el = {
      url = "github:mickeynp/ligature.el";
      flake = false;
    };
    notmuch-notify = {
      url = "git+https://git.celti.name/Celti/notmuch-notify?ref=trunk";
      flake = false;
    };
    nix-direnv = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:nix-community/nix-direnv";
    };
    nixos-hardware.url = "github:nixos/nixos-hardware";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    paperwm = {
      url = "github:paperwm/PaperWM/develop";
      flake = false;
    };
    password-store-otp-el = {
      url = "github:tadfisher/password-store-otp.el/executable-vars";
      flake = false;
    };
    rycee = {
      url = "gitlab:rycee/nur-expressions";
      flake = false;
    };
    sedcli = {
      url = "github:gjoyce-ibm/sedcli/kernel-keyring";
      flake = false;
    };
    tree-sitter-blueprint = {
      url = "github:huanie/tree-sitter-blueprint";
      flake = false;
    };
    tree-sitter-typespec = {
      url = "github:happenslol/tree-sitter-typespec";
      flake = false;
    };
    vertical-overview = {
      url = "github:RensAlthuis/vertical-overview";
      flake = false;
    };
  };

  outputs =
    { self, ... }@inputs:
    with inputs.nixpkgs.lib;

    let
      systems = [ "x86_64-linux" ];

      eachSystem = genAttrs systems;

      mkPkgs =
        {
          system,
          overlays ? [ ],
        }:
        import inputs.nixpkgs {
          inherit system;

          config =
            let
              profiles = import ./nixpkgs { profiles = [ "games" ]; };
            in
            {
              allowAliases = true;
              allowUnfree = true;
              android_sdk.accept_license = true;
              permittedInsecurePackages = [
                "figma-linux-0.10.0"
              ];
            }
            // profiles.games;

          overlays = [
            (inputs.android-nixpkgs.overlays.default)
            (inputs.claude-code-nix.overlays.default)
            (inputs.nix-direnv.overlays.default)
            (self.overlays.default)
          ]
          ++ overlays;
        };

      pkgsBySystem = eachSystem (system: mkPkgs { inherit system; });

      mkHomeModule =
        homeConfig:
        {
          config,
          lib,
          pkgs,
          ...
        }:
        {
          imports = [
            inputs.android-nixpkgs.hmModule
            (import inputs.rycee { inherit pkgs; }).hmModules.emacs-init
            self.hmModules.programs.devhelp
            self.hmModules.programs.emacs-lsp
            self.hmModules.programs.inkscape
            self.hmModules.programs.notmuch-notify
            self.hmModules.programs.pass-git-helper
            self.hmModules.services.adb
            self.hmModules.services.gnirehtet
            homeConfig
          ];

          systemd.user.sessionVariables."NIX_PATH" =
            mkForce "nixpkgs=${config.xdg.dataHome}/nixpkgs\${NIX_PATH:+:}$NIX_PATH";
        };

      mkNixosSystem =
        {
          name,
          system,
          config,
          modules ? [ ],
          home ? null,
          pkgs ? pkgsBySystem.${system},
          specialArgs ? { },
          revision ? self.rev or null,
        }:
        nixosSystem {
          inherit system specialArgs;

          modules =
            modules
            ++ [
              self.nixosModules.boot.opal-unlock
              self.nixosModules.services.pia-vpn

              {
                environment.etc.nixpkgs.source = inputs.nixpkgs;
                networking.hostName = name;
                nix = {
                  settings.experimental-features = [
                    "nix-command"
                    "flakes"
                    "auto-allocate-uids"
                  ];
                  nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];
                  registry = {
                    self.flake = self;
                    nixpkgs = {
                      from = {
                        id = "nixpkgs";
                        type = "indirect";
                      };
                      flake = inputs.nixpkgs;
                    };
                  };
                };
                nixpkgs.pkgs = pkgs;
                system.configurationRevision = mkIf (revision != null) revision;
              }

              config
            ]
            ++ (optionals (home != null) [
              inputs.home-manager.nixosModules.home-manager
              {
                home-manager = {
                  useGlobalPkgs = true;
                  useUserPackages = true;
                  extraSpecialArgs = specialArgs;
                  users.tad = mkHomeModule home;
                };
              }
            ]);
        };

      homeHosts = {
        kepler = ./home/hosts/kepler.nix;
        tycho = ./home/hosts/tycho.nix;
      };

      mkNixosConfiguration =
        name: args:
        mkNixosSystem (
          {
            inherit name;
            home = homeHosts.${name} or null;
          }
          // args
        );

    in
    {
      formatter = eachSystem (system: pkgsBySystem.${system}.nixfmt);

      lib = {
        inherit mkHomeModule mkNixosSystem mkPkgs;
      };

      hmConfigurations = mapAttrs (_: mkHomeModule) homeHosts;

      hmModules = {
        programs = {
          devhelp = import ./home/modules/programs/devhelp.nix;
          emacs-init = import ./home/modules/programs/emacs-init.nix;
          emacs-lsp = import ./home/modules/programs/emacs-lsp.nix;
          inkscape = import ./home/modules/programs/inkscape.nix;
          notmuch-notify = import ./home/modules/programs/notmuch-notify.nix;
          pass-git-helper = import ./home/modules/programs/pass-git-helper.nix;
        };

        services = {
          adb = import ./home/modules/services/adb.nix;
          gnirehtet = import ./home/modules/services/gnirehtet.nix;
        };
      };

      nixosConfigurations = mapAttrs mkNixosConfiguration {
        installer = {
          system = "x86_64-linux";
          config = ./nixos/hosts/installer.nix;
          modules = [
            (import "${inputs.nixpkgs}/nixos/modules/installer/cd-dvd/installation-cd-graphical-gnome.nix")
          ];
        };
        kepler = {
          system = "x86_64-linux";
          config = ./nixos/hosts/kepler.nix;
          modules = [
            inputs.nixos-hardware.nixosModules.common-cpu-intel
          ];
        };
        tycho = {
          system = "x86_64-linux";
          config = ./nixos/hosts/tycho.nix;
          modules = [
            inputs.nixos-hardware.nixosModules.common-cpu-amd
          ];
        };
      };

      nixosModules = {
        boot.opal-unlock = ./nixos/modules/opal-unlock.nix;
        programs.steam = ./nixos/modules/steam.nix;
        services.pia-vpn = ./nixos/modules/pia-vpn.nix;
      };

      overlays = {
        overlay = final: prev: import ./pkgs/overlay.nix inputs final prev;

        pkgs =
          final: prev:
          import ./pkgs {
            inherit inputs;
            pkgs = final;
          };

        # There's probably an easier way to merge attributes in `overlays' into a
        # single function.
        default = final: prev: (self.overlays.pkgs final prev) // (self.overlays.overlay final prev);
      };

      packages = eachSystem (
        system:
        import ./pkgs {
          inherit inputs;
          pkgs = pkgsBySystem.${system};
        }
        // {
          inherit (pkgsBySystem.${system}) ccid vaultwarden;
          nixos-iso = self.nixosConfigurations.installer.config.system.build.isoImage;
          nixos-rebuild = inputs.nixpkgs.legacyPackages.${system}.nixos-rebuild;
        }
      );
    };
}
