{ pkgs, lean, policy }:
let
  inherit (pkgs) lib;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  manifest = builtins.fromJSON (builtins.readFile ../lake-manifest.json);
  lcb = lib.findFirst (entry: entry.name == "«lean-compiler-backend»")
    (throw "Concrete packaging requires a locked LCB dependency") manifest.packages;
  lcbSource = assert lcb.url == "https://github.com/lambdaclass/lean-compiler-backend" && lcb.subDir == null;
    # Fetch the locked tree during evaluation, without a fetchzip build.
    (builtins.fetchTree {
      type = "github";
      owner = "lambdaclass";
      repo = "lean-compiler-backend";
      inherit (lcb) rev;
      narHash = "sha256-qc0waSHxBV1ad0NcIXTosONdRndA66UKGLVNQaRC6eY=";
    }).outPath;
  overrides = pkgs.writeText "concrete-lake-packages.json" (builtins.toJSON {
    inherit (manifest) version;
    packages = [ (builtins.removeAttrs lcb [ "url" "rev" "inputRev" "subDir" ] // {
      type = "path";
      dir = ".lake/packages/lean-compiler-backend";
    }) ];
  });
  version = "0.1.0";
  versionModule = pkgs.writeText "PackageVersion.lean" ''
    def packageVersion : String := "${version}"
  '';
  platform = import ./policy-platform.nix { inherit pkgs; };
  config = pkgs.writeText "concrete-package-lake.toml" (builtins.readFile ../lakefile.toml + ''

    [[lean_lib]]
    name = "PolicyPlatform"

    [[lean_lib]]
    name = "NativePolicy"
    leanOptions = { autoImplicit = false }

    [[lean_lib]]
    name = "PolicyHarness"

    [[lean_lib]]
    name = "PolicyAnchor"

    [[lean_lib]]
    name = "PackageVersion"

    [[lean_exe]]
    name = "emit-policy-fixtures"
    root = "EmitPolicyFixtures"

    [[lean_exe]]
    name = "runner-controls"
    root = "RunnerControls"
    leanOptions = { autoImplicit = false }

    [[lean_exe]]
    name = "policy-controls"
    root = "PolicyControls"
    leanOptions = { autoImplicit = false }

    [[lean_exe]]
    name = "packaged-concrete"
    root = "PackageMain"
    leanOptions = { autoImplicit = false }
  '' + lib.optionalString linux ''
    moreLinkArgs = ["-static-pie", "-L${pkgs.glibc.static}/lib"]
  '');
in pkgs.llvmPackages_21.stdenv.mkDerivation {
  outputs = [ "out" "fixtures" ];
  pname = "concrete";
  inherit version;
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../Concrete ../ConcreteSpec ../ConcreteSpec.lean ../vendor/deepmind-arm64 ../lakefile.toml ../lake-manifest.json
      ../lean-toolchain ./PackageMain.lean ./NativePolicy.lean ./EmitPolicyFixtures.lean ./BuildPackage.lean
      ./PolicyControls.lean ./PolicyHarness.lean ./RunnerControls.lean
      ../scripts/checks/compiler/spawn-audit
      ../tests/slice0/answer.con ../tests/slice0/trap.con
    ];
  };
  # The build runs `nix hash path` (nix/PolicyControls.lean) and needs only Nix's command-line
  # component: the full `pkgs.nix` also depends on its manual, whose link checker is built by a Rust
  # toolchain that bootstraps from an upstream binary, which would join the from-source toolchain's
  # trusted seed (ROADMAP R-0761, nix/toolchain-from-source.nix).
  nativeBuildInputs = [ lean pkgs.nix.nix-cli pkgs.coreutils ];
  inherit (platform) buildInputs;
  LEAN_NUM_THREADS = "4";
  LC_ALL = "C";
  TZ = "UTC";
  ZERO_AR_DATE = "1";
  SOURCE_DATE_EPOCH = "1";
  dontConfigure = true;
  dontStrip = true;
  # Keep the installed executable byte-identical to the one recorded by the spawn audit.
  dontPatchELF = true;
  dontBuild = true;
  installPhase = ''
    lean -DautoImplicit=false --run nix/BuildPackage.lean package ${config} ${platform.leanModule} "${platform.launcher}" ${versionModule} ${policy} ${lcbSource} ${overrides} ${pkgs.stdenv.hostPlatform.system} "$out" "$fixtures" "${lib.optionalString linux "${pkgs.glibc.static}/lib"}"
  '';
  meta.mainProgram = "concrete";
}
