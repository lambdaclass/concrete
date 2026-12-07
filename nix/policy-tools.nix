{ pkgs, lean, module, program }:
pkgs.llvmPackages_21.stdenv.mkDerivation {
  pname = "concrete-${program}";
  version = "2";
  src = pkgs.lib.fileset.toSource {
    root = ../.;
    fileset = pkgs.lib.fileset.unions [ ./NativePolicy.lean ./PolicyGraph.lean (./. + "/${module}.lean")
      ../Concrete/Artifact/Sha256.lean ];
  };
  nativeBuildInputs = [ lean ];
  buildInputs = pkgs.lib.optionals pkgs.stdenv.isDarwin [ pkgs.apple-sdk_15 ];
  dontConfigure = true;
  buildPhase = ''
    runHook preBuild
    export LEAN_PATH=.
    export LEAN_CC="$NIX_CC/bin/clang"
    cp nix/*.lean .
    for module in Concrete/Artifact/Sha256 NativePolicy PolicyGraph ${module}; do
      lean -o "$module.olean" -c "$module.c" "$module.lean"
      leanc -O3 -c "$module.c" -o "$module.o"
    done
    leanc -o ${program} Concrete/Artifact/Sha256.o NativePolicy.o PolicyGraph.o ${module}.o
    runHook postBuild
  '';
  installPhase = ''
    runHook preInstall
    install -Dm755 ${program} "$out/bin/${program}"
    runHook postInstall
  '';
}
