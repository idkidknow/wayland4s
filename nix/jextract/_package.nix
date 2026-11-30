{
  lib,
  stdenvNoCC,
  fetchurl,
  autoPatchelfHook,
  makeWrapper,
  coreutils,
  glibc,
  zlib,
}:
let
  archives = {
    x86_64-linux = {
      arch = "x64";
      hash = "sha256-0MxIGrwa2xb7lRThxeC/wI04wpIovs5mf7UFTOr/qkI=";
    };
    aarch64-linux = {
      arch = "aarch64";
      hash = "sha256-DiXm9u+gQvh1jq7GWoc4h/0iR/zy4+Itz9fkF5/IsK4=";
    };
  };
  archive = archives.${stdenvNoCC.hostPlatform.system};
in
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "jextract";
  version = "25-jextract+2-4";

  src = fetchurl {
    url = "https://download.java.net/java/early_access/jextract/25/2/openjdk-${finalAttrs.version}_linux-${archive.arch}_bin.tar.gz";
    inherit (archive) hash;
  };

  nativeBuildInputs = [ autoPatchelfHook makeWrapper ];
  buildInputs = [ zlib ];
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 bin/jextract "$out/bin/jextract"
    cp -r runtime "$out/runtime"
    wrapProgram "$out/bin/jextract" \
      --suffix PATH : "${lib.makeBinPath [ coreutils ]}" \
      --add-flag --include-dir --add-flag "${lib.getDev glibc}/include"
    runHook postInstall
  '';

  meta = {
    homepage = "https://jdk.java.net/jextract/";
    license = with lib.licenses; WITH gpl2Only classpathException20;
    mainProgram = "jextract";
    platforms = builtins.attrNames archives;
  };
})
