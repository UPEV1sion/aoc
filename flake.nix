{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.05";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };
      in {
        devShell = pkgs.mkShell {
          packages = with pkgs; [
            fish
          ];
          nativeBuildInputs = with pkgs; [
            (haskellPackages.ghcWithPackages (p: [ 
              p.split 
              p.MissingH
              p.cryptonite
              p.vector
              p.regex-pcre
            ]))
          ];
          shellHook = ''
            fish
          '';
        };
      }
    );
}

