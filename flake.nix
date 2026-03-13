{
  description = "GPipe font rendering library using FreeType2 texture atlases";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-24.11";
    flake-utils.url = "github:numtide/flake-utils";

    gpipe-core-src = {
      url = "github:lambdael/GPipe-Core";
      flake = false;
    };
    gpipe-glfw-src = {
      url = "github:lambdael/GPipe-GLFW";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, flake-utils, gpipe-core-src, gpipe-glfw-src }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        haskellPackages = pkgs.haskellPackages.override {
          overrides = hself: hsuper: {
            GPipe = hself.callCabal2nix "GPipe"
              "${gpipe-core-src}/GPipe-Core" {};
            GPipe-GLFW = (hself.callCabal2nix "GPipe-GLFW"
              "${gpipe-glfw-src}/GPipe-GLFW" {}).overrideAttrs (old: {
                # GPipe-GLFW needs pkg-config for glfw
                buildInputs = (old.buildInputs or []) ++ [ pkgs.glfw ];
              });
            gpipe-freetype = hself.callCabal2nix "gpipe-freetype"
              (pkgs.lib.cleanSource ./.) {};
          };
        };

        gpipe-freetype = haskellPackages.gpipe-freetype;
      in
      {
        packages.default = gpipe-freetype;

        apps.default = {
          type = "app";
          program = "${gpipe-freetype}/bin/gpipe-hello-text";
        };

        devShells.default = haskellPackages.shellFor {
          packages = p: [ p.gpipe-freetype ];
          nativeBuildInputs = with pkgs; [
            cabal-install
            haskellPackages.haskell-language-server
            pkg-config
            freetype
            glfw
          ];
        };
      }
    );
}
