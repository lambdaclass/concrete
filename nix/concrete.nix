{ pkgs, lean, policy }:
let
  inherit (pkgs) lib;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  manifest = builtins.fromJSON (builtins.readFile ../lake-manifest.json);
  lcb = lib.findFirst (entry: entry.name == "«lean-compiler-backend»")
    (throw "Concrete packaging requires a locked LCB dependency") manifest.packages;
  lcbSource = pkgs.fetchurl {
    url = "https://codeload.github.com/lambdaclass/lean-compiler-backend/tar.gz/${lcb.rev}";
    hash = "sha256-+kAG5jCMmTYN868kxRhe+H55ezAGv+B2ma1ZvCOCOTw=";
  };
  # Materialize Lake's locked dependency offline in the writable build tree.
  overrides = pkgs.writeText "concrete-lake-packages.json" (builtins.toJSON {
    inherit (manifest) version;
    packages = [ (builtins.removeAttrs lcb [ "url" "rev" "inputRev" "subDir" ] // {
      type = "path";
      dir = ".lake/packages/lean-compiler-backend";
    }) ];
  });
  userland = with pkgs; [ bash coreutils diffutils ];
in pkgs.llvmPackages_21.stdenv.mkDerivation {
  pname = "concrete";
  version = (builtins.fromTOML (builtins.readFile ../lakefile.toml)).version;
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions (map (path: ../. + path) [
      "/Main.lean" "/Concrete.lean" "/Concrete" "/ConcreteSpec.lean" "/ConcreteSpec"
      "/lakefile.toml" "/lake-manifest.json" "/lean-toolchain"
      "/scripts/checks/lib/slice0_native.sh" "/scripts/checks/lib/slice0_publish.py"
      "/scripts/checks/lib/slice0_write.py"
    ]);
  };
  nativeBuildInputs = [ lean pkgs.makeWrapper ];
  buildInputs = lib.optionals (!linux) [ pkgs.apple-sdk_15 ];
  LEAN_NUM_THREADS = "4";
  SOURCE_DATE_EPOCH = "1";
  dontConfigure = true;
  dontStrip = true;
  buildPhase = ''
    runHook preBuild
    export LEAN_CC="$NIX_CC/bin/clang"
  '' + lib.optionalString (!linux) ''
    export NIX_LDFLAGS="$NIX_LDFLAGS -no_uuid -adhoc_codesign"
  '' + ''
    mkdir -p .lake/packages/lean-compiler-backend
    tar -xzf ${lcbSource} --strip-components=1 -C .lake/packages/lean-compiler-backend
    lake --no-cache --fail-fast --packages=${overrides} build concrete
    runHook postBuild
  '';
  installPhase = ''
    runHook preInstall
    # Main resolves this Lake-shaped layout until the 7d.2 runner lands.
    install -Dm755 .lake/build/bin/concrete "$out/.lake/build/bin/concrete"
    install -Dm755 .lake/packages/lean-compiler-backend/.lake/build/bin/lcb \
      "$out/.lake/packages/lean-compiler-backend/.lake/build/bin/lcb"
    for helper in scripts/checks/lib/slice0_{native.sh,publish.py,write.py}; do
      install -Dm644 "$helper" "$out/$helper"
    done
    install -Dm644 ${policy}/tool-policy.json "$out/share/concrete/tool-policy.json"
    install -Dm644 ${./legacy-driver.py} "$out/share/concrete/legacy-driver.py"
    makeWrapper ${pkgs.python3}/bin/python3 "$out/libexec/native-driver" \
      --add-flags "-I $out/share/concrete/legacy-driver.py"
    makeWrapper ${pkgs.python3}/bin/python3 "$out/libexec/python3" --add-flags -I
    makeWrapper "$out/.lake/build/bin/concrete" "$out/bin/concrete" \
      --set PATH "$out/libexec:${lib.makeBinPath userland}" \
      --set HOME /homeless-shelter \
      --set CONCRETE_SLICE0_CLANG "$out/libexec/native-driver" \
      --set CONCRETE_SLICE0_REFERENCE_CLANG "$out/libexec/native-driver"
    runHook postInstall
  '';
  meta.mainProgram = "concrete";
}
