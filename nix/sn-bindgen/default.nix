{ inputs, ... }:
{
  perSystem = { pkgs, system, ... }: {
    packages.sn-bindgen = pkgs.callPackage ./_package.nix {
      llvmPackages = inputs.nixpkgs-llvm17.legacyPackages.${system}.llvmPackages_17;
    };
  };
}
