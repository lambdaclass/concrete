{ pkgs, lean, policy }:
let
  inherit (pkgs) lib;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  manifest = builtins.fromJSON (builtins.readFile ../lake-manifest.json);
  lcb = lib.findFirst (entry: entry.name == "«lean-compiler-backend»")
    (throw "Concrete packaging requires a locked LCB dependency") manifest.packages;
  lcbSource = assert lcb.url == "https://github.com/lambdaclass/lean-compiler-backend" && lcb.subDir == null;
    pkgs.fetchFromGitHub {
      owner = "lambdaclass";
      repo = "lean-compiler-backend";
      inherit (lcb) rev;
      hash = "sha256-qc0waSHxBV1ad0NcIXTosONdRndA66UKGLVNQaRC6eY=";
    };
  overrides = pkgs.writeText "concrete-lake-packages.json" (builtins.toJSON {
    inherit (manifest) version;
    packages = [ (builtins.removeAttrs lcb [ "url" "rev" "inputRev" "subDir" ] // {
      type = "path";
      dir = ".lake/packages/lean-compiler-backend";
    }) ];
  });
in pkgs.llvmPackages_21.stdenv.mkDerivation {
  outputs = [ "out" "fixtures" ];
  pname = "concrete";
  version = "0.1.0";
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../Concrete ../ConcreteSpec ../ConcreteSpec.lean ../lakefile.toml ../lake-manifest.json
      ../lean-toolchain ./PackageMain.lean ./NativePolicy.lean ./EmitPolicyFixtures.lean
      ../tests/slice0/answer.con ../tests/slice0/trap.con
    ];
  };
  nativeBuildInputs = [ lean ];
  buildInputs = lib.optionals (!linux) [ pkgs.apple-sdk_15 ];
  LEAN_NUM_THREADS = "4";
  LC_ALL = "C";
  TZ = "UTC";
  ZERO_AR_DATE = "1";
  SOURCE_DATE_EPOCH = "1";
  dontConfigure = true;
  dontStrip = true;
  buildPhase = ''
    runHook preBuild
    export LEAN_CC="$NIX_CC/bin/clang"
  '' + (if linux then ''
    export NIX_LDFLAGS="$NIX_LDFLAGS --build-id=none"
  '' else ''
    export NIX_LDFLAGS="$NIX_LDFLAGS -no_uuid -adhoc_codesign"
  '') + ''
    mkdir -p .lake/packages/lean-compiler-backend
    cp -R --no-preserve=mode ${lcbSource}/. .lake/packages/lean-compiler-backend/
    cp nix/{NativePolicy,PackageMain,EmitPolicyFixtures}.lean .
    cp ${policy}/PolicyAnchor.lean .
    printf 'def packageVersion : String := "%s"\n' "$version" > PackageVersion.lean
    cat >> lakefile.toml <<'LAKE'

    [[lean_lib]]
    name = "NativePolicy"

    [[lean_lib]]
    name = "PolicyAnchor"

    [[lean_lib]]
    name = "PackageVersion"

    [[lean_exe]]
    name = "emit-policy-fixtures"
    root = "EmitPolicyFixtures"

    [[lean_exe]]
    name = "packaged-concrete"
    root = "PackageMain"
    LAKE
    lake --no-cache --fail-fast --packages=${overrides} build packaged-concrete emit-policy-fixtures
    runHook postBuild
  '';
  installPhase = ''
    runHook preInstall
    install -Dm755 .lake/build/bin/packaged-concrete "$out/bin/concrete"
    install -Dm644 ${policy}/tool-policy.json "$out/share/concrete/tool-policy.json"
    for label in first second; do
      mkdir -p "fixture-work/$label"
      (
        cd "fixture-work/$label"
        ../../.lake/build/bin/emit-policy-fixtures ${pkgs.stdenv.hostPlatform.system} \
          ../../tests/slice0/answer.con ../../tests/slice0/trap.con "$fixtures/$label"
      )
    done
    runHook postInstall
  '';
  meta.mainProgram = "concrete";
}
