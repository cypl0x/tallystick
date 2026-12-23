{
  description = "tallystick: agent usage at a glance, written in Lean 4";

  # nixos-unstable still carries Lean 4.35; this revision of nixpkgs has Lean 4.37.1 prebuilt in
  # cache.nixos.org. Move back to the channel once it catches up.
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/623fa923d2dd99177c30c5e256ca54cceb82f32e";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" ];
      forAll = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      packages = forAll (pkgs: rec {
        tallystick = pkgs.callPackage ./nix/package.nix { };
        default = tallystick;
      });

      overlays.default = final: _prev: {
        tallystick = final.callPackage ./nix/package.nix { };
      };

      homeManagerModules.default = import ./nix/hm-module.nix self;

      checks = forAll (pkgs: { inherit (self.packages.${pkgs.stdenv.hostPlatform.system}) tallystick; });

      devShells = forAll (pkgs: {
        default = pkgs.mkShell {
          packages = [
            pkgs.lean4
            pkgs.pkg-config
            pkgs.gtk4
            pkgs.gtk4-layer-shell
            pkgs.curl
            # Pictures: a headless compositor to draw the panel in, and the social preview.
            pkgs.cage
            pkgs.librsvg
          ];
          # The font of the pictures, on any machine.
          FONTCONFIG_FILE = pkgs.makeFontsConf {
            fontDirectories = [ pkgs.maple-mono.NF pkgs.dejavu_fonts pkgs.nerd-fonts.symbols-only ];
          };
        };
      });
    };
}
