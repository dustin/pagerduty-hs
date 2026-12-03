{
  description = "pagerduty";
  nixConfig.bash-prompt = "\[pagerduty-dev\]$ ";

  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem
      (system:
        let pkgs = nixpkgs.legacyPackages.${system}; in
        {
          packages.default = pkgs.haskellPackages.callCabal2nix "pagerduty-hs" self { };
          devShells.default = import ./shell.nix { inherit pkgs; };
        }
      );
}
