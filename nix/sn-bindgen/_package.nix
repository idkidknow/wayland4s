{
  lib,
  stdenvNoCC,
  fetchurl,
  autoPatchelfHook,
  makeWrapper,
  llvmPackages,
}:
let
  hashes = {
    x86_64-linux = "sha256-oCWK1V95/Mx5PF5cA0RU4WZXT+ilCcaagmpJNJEMTjU=";
    aarch64-linux = "sha256-+w7cseigZ9ZSRWph88kV9l+ABs6N3SH+dZyPlDlX3CI=";
  };
in
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "sn-bindgen";
  version = "0.4.5";

  src = fetchurl {
    url = "https://github.com/indoorvivants/sn-bindgen/releases/download/v${finalAttrs.version}/sn-bindgen-${stdenvNoCC.hostPlatform.parsed.cpu.name}-pc-linux";
    hash = hashes.${stdenvNoCC.hostPlatform.system};
  };

  dontUnpack = true;
  nativeBuildInputs = [ autoPatchelfHook makeWrapper ];
  buildInputs = [ (lib.getLib llvmPackages.libclang) ];

  installPhase = ''
    runHook preInstall
    install -Dm755 "$src" "$out/bin/sn-bindgen"
    patchelf --replace-needed libclang-17.so.17 libclang.so.17 "$out/bin/sn-bindgen"
    wrapProgram "$out/bin/sn-bindgen" --prefix PATH : "${lib.makeBinPath [ llvmPackages.clang ]}"
    runHook postInstall
  '';

  meta = {
    homepage = "https://sn-bindgen.indoorvivants.com";
    license = lib.licenses.asl20;
    mainProgram = "sn-bindgen";
    platforms = builtins.attrNames hashes;
  };
})
