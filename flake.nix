{
  description = "haskell_svgs — small command-line tools for drawing: diagrams and icons to JSON, grid cells, tables settled row by row";

  # the same nixpkgs as flagman: one GHC in the store
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/6201e203d09599479a3b3450ed24fa81537ebc4e";

  outputs = { self, nixpkgs, ... }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      hp = pkgs.haskellPackages;
      # cabal test runs as it is built
      tools = hp.callCabal2nix "haskell-svgs" (pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions [ ./haskell-svgs.cabal ./LICENSE ./src ./app ./test ];
      }) { };
    in
    {
      packages.${system}.default = pkgs.haskell.lib.justStaticExecutables tools;
      devShells.${system}.default = hp.shellFor {
        packages = _: [ tools ];
        nativeBuildInputs = [ pkgs.cabal-install hp.haskell-language-server ];
      };
    };
}
