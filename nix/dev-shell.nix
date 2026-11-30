{
  perSystem = { config, pkgs, ... }:
    let
      mkShell = pkgs.mkShell.override { stdenv = pkgs.clangStdenv; };
    in
    {
      devShells.default = mkShell {
        packages = with pkgs; [
          jdk25_headless
          config.packages.jextract
          config.packages.sn-bindgen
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
    };
}
