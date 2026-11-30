{
  description = "fs2-wayland dev";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { nixpkgs, ... }:
    let
      forAllSystems = nixpkgs.lib.genAttrs [
        "x86_64-linux"
        "aarch64-linux"
      ];
    in
    {
      devShells = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          mkShell = pkgs.mkShell.override { stdenv = pkgs.clangStdenv; };
        in
        {
          default = mkShell {
            packages = with pkgs; [
              jdk21_headless
              curl
              llvmPackages.llvm
              metals

              pkg-config
              wayland-scanner
              wayland-protocols
            ];

            buildInputs = with pkgs; [
              libffi
              libunwind
              zlib
              boehmgc

              wayland
            ];
            shellHook = ''
              export LD_LIBRARY_PATH="${pkgs.lib.makeLibraryPath [ pkgs.wayland ]}''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
            '';
          };
        });
    };
}
