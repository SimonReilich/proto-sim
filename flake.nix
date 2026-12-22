{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
  };

  outputs =
    { self, nixpkgs, ... }:
    let
      systems = [
        "x86_64-linux"
      ];
      devSystem = "x86_64-linux";
      forAllSystems =
        f:
        builtins.listToAttrs (
          map (system: {
            name = system;
            value = f system;
          }) systems
        );
      name = "proto-sim";
      mkProtoSim = pkgs: pkgs.haskellPackages.callCabal2nix name ./. { };
    in
    {
      packages = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          pkg = mkProtoSim pkgs;
        in
        {
          default = self.packages.${system}.proto-sim;
          proto-sim = pkg;
          library = pkg;
        }
      );

      checks = forAllSystems (system: {
        package = self.packages.${system}.default;
      });

      apps = forAllSystems (system: {
        default = {
          type = "app";
          program = "${self.packages.${system}.default}/bin/${name}";
          meta = {
            description = "${name} is a simulator for population protocols with snipers";
          };
        };
      });

      devShells.${devSystem}.default =
        let
          pkgs = nixpkgs.legacyPackages.${devSystem};
          pkg = mkProtoSim pkgs;
        in
        pkgs.haskellPackages.shellFor {
          packages = _: [ pkg ];
          withHoogle = true;
          nativeBuildInputs = [
            pkgs.haskellPackages.cabal-install
            pkgs.haskell-language-server
            pkgs.ormolu
          ];
          shellHook = ''
            echo -e "\nloaded proto-sim development environment (GHC ${pkgs.haskellPackages.ghc.version})\n"
          '';
        };
    };
}
