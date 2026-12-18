{
  description = "noteditor — an Emacs-based IDE and EXWM window manager";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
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
      );

      nixosModules.default = ./nix/nixos-module.nix;

      formatter = forAllSystems (pkgs: pkgs.nixfmt-rfc-style);
    };
}
