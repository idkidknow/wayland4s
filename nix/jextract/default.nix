{
  perSystem = { pkgs, ... }: {
    packages.jextract = pkgs.callPackage ./_package.nix { };
  };
}
