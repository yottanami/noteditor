{
  description = "noteditor — an Emacs-based IDE and EXWM window manager";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  # Only for the Home Manager module's check (ideas#1153).
  inputs.home-manager = {
    url = "github:nix-community/home-manager"; # master, which matches nixos-unstable
    inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      home-manager,
    }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
      # The working tree, for the flake's builds; nix/package.nix fetches the
      # release tag (ideas#1144).
      localSrc = nixpkgs.lib.cleanSource ./.;
    in
    {
      # Overlay exposing `pkgs.noteditor` (and `pkgs.noteditorEmacs`), so the
      # NixOS module's `mkPackageOption pkgs "noteditor"` resolves.
      overlays.default = final: prev: {
        # The by-name package (nix/package.nix), on the working tree.
        noteditor = (final.callPackage ./nix/package.nix { }).overrideAttrs { src = localSrc; };
        noteditorEmacs = final.noteditor.emacs;
      };

      packages = forAllSystems (
        pkgs:
        let
          noteditor = (pkgs.callPackage ./nix/package.nix { }).overrideAttrs { src = localSrc; };
          noteditorEmacs = noteditor.emacs;
        in
        {
          default = noteditor;
          inherit noteditor noteditorEmacs;
          # docs/plugins.org, from the manifest (ideas#1143).
          plugins-doc = pkgs.writeText "plugins.org" (import ./nix/plugins-doc.nix { inherit (pkgs) lib; });
        }
      );

      apps = forAllSystems (pkgs: {
        default = {
          type = "app";
          program = "${self.packages.${pkgs.system}.noteditor}/bin/noteditor";
        };
        wm = {
          type = "app";
          program = "${self.packages.${pkgs.system}.noteditor}/bin/noteditor-wm";
        };
      });

      devShells = forAllSystems (pkgs: {
        default = import ./shell.nix { inherit pkgs; };
      });

      checks = forAllSystems (
        pkgs:
        {
          # A NixOS VM boots into the session (ideas#1145).
          session = self.packages.${pkgs.stdenv.hostPlatform.system}.noteditor.tests.session;

          # docs/plugins.org is the manifest's (ideas#1143).
          plugins-doc = pkgs.runCommand "noteditor-plugins-doc-check" { } ''
            if ! diff -u ${./docs/plugins.org} ${
              self.packages.${pkgs.stdenv.hostPlatform.system}.plugins-doc
            }; then
              echo "docs/plugins.org doesn't match nix/plugins.nix. Regenerate it:"
              echo "  nix build .#plugins-doc && cp result docs/plugins.org"
              exit 1
            fi
            touch $out
          '';

          # The plugin manifest matches the tree (ideas#1150).
          manifest = pkgs.callPackage ./nix/manifest-check.nix {
            inherit (self.packages.${pkgs.system}) noteditor noteditorEmacs;
            src = ./.;
          };
        }
        # Plugin choices (ideas#1151): minimal, full, bindings, nixos-plugins.
        // import ./nix/checks.nix {
          inherit pkgs;
          inherit (pkgs) lib runCommand;
          inherit (self.packages.${pkgs.system}) noteditor;
          inherit (nixpkgs.lib) nixosSystem;
          nixosModule = self.nixosModules.default;
          overlay = self.overlays.default;
        }
        // {
          # Home Manager (ideas#1153 c1).
          home-manager = import ./nix/hm-check.nix {
            inherit pkgs;
            inherit (pkgs) lib runCommand;
            inherit (home-manager.lib) homeManagerConfiguration;
            hmModule = self.homeManagerModules.default;
          };
        }
      );

      nixosModules.default = ./nix/nixos-module.nix;

      # Home Manager, for Nix on any distribution (ideas#1153).  The package
      # defaults to this flake's, so no overlay is needed.
      homeManagerModules.default =
        { pkgs, lib, ... }:
        {
          imports = [ ./nix/hm-module.nix ];
          programs.noteditor.package =
            lib.mkDefault
              self.packages.${pkgs.stdenv.hostPlatform.system}.noteditor;
        };

      formatter = forAllSystems (pkgs: pkgs.nixfmt-rfc-style);
    };
}
