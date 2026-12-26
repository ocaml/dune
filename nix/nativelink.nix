{
  lib,
  stdenv,
  fetchurl,
}:

let
  version = "1.10.3";
  sources = {
    "x86_64-linux" = {
      target = "x86_64-unknown-linux-musl";
      sha256 = "3385b09797af75c4e53d5a61c24662e909ffa8096e1942d781bd21e67095eda7";
    };
    "aarch64-linux" = {
      target = "aarch64-unknown-linux-musl";
      sha256 = "d8a53a461f4d736515c6f1d990db3a6f91a4f59210177f310096701840822074";
    };
    "aarch64-darwin" = {
      target = "aarch64-apple-darwin";
      sha256 = "b3fac39791144861aeeda36641235970fae785d6d91d73ca730219935fddcefe";
    };
  };
  source = sources.${stdenv.hostPlatform.system} or null;
in
if source == null then
  null
else
  stdenv.mkDerivation {
    pname = "nativelink";
    inherit version;

    src = fetchurl {
      url = "https://github.com/TraceMachina/nativelink/releases/download/v${version}/nativelink-${version}-${source.target}.tar.gz";
      inherit (source) sha256;
    };

    sourceRoot = ".";
    dontConfigure = true;
    dontBuild = true;
    dontStrip = true;

    installPhase = ''
      runHook preInstall
      mkdir -p "$out/bin"
      bin=$(find . -maxdepth 3 -type f -name nativelink | head -n 1)
      test -n "$bin"
      install -m755 "$bin" "$out/bin/nativelink"
      runHook postInstall
    '';

    doInstallCheck = true;
    installCheckPhase = ''
      "$out/bin/nativelink" --version
    '';

    meta = {
      description = "High-performance Bazel Remote Execution API (REAPI) cache and execution server";
      homepage = "https://github.com/TraceMachina/nativelink";
      license = lib.licenses.asl20;
      platforms = builtins.attrNames sources;
      mainProgram = "nativelink";
    };
  }
