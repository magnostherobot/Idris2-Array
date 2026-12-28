{
  description = "TODO: fill this in";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    packageset.url = "github:mattpolzin/nix-idris2-packages";
  };

  outputs = { self, nixpkgs, flake-utils, packageset, ... }:
    flake-utils.lib.eachDefaultSystem (system:
    let
      pkgs = nixpkgs.legacyPackages.${system};
      ipkgs = packageset.packages.${system};
      idris2Packages = packageset.packages.${system}.idris2Packages;
      buildIdris = packageset.buildIdris.${system};
      buildIdris' = packageset.buildIdris'.${system};

    in rec {
      packages = rec {
        array-c = pkgs.stdenv.mkDerivation {
          name = "idris2-llvm-c-api-c";
          src = ./src/c;
          installFlags = [ "PREFIX=$(out)" ];
        };

        array-idr = buildIdris' {
          ipkgName = "array";
          src = ./src/idr;
          idrisLibraries = [];
          buildInputs = [ array-c ];
        };

        default = array-idr;
      };

      devShells = rec {
        array-idr = pkgs.mkShell {
          packages = [
            ipkgs.idris2
            ipkgs.idris2Lsp
          ];
          inputsFrom = [ packages.array-idr ];
        };
        default = array-idr;
      };
    }
    );

  }
