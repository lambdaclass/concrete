{ pkgs, lean, module, program }:
let
  platform = import ./policy-platform.nix { inherit pkgs; };
  config = pkgs.writeText "concrete-policy-lake.toml" ''
    name = "concrete-policy"

    [leanOptions]
    autoImplicit = false
    warningAsError = true

    [[lean_lib]]
    name = "Concrete.Artifact.Sha256"

    [[lean_lib]]
    name = "Concrete.Native.Entry"

    [[lean_lib]]
    name = "Concrete.Native.Policy"

    [[lean_lib]]
    name = "Concrete.Native.Process"

    [[lean_lib]]
    name = "PolicyPlatform"

    [[lean_lib]]
    name = "NativePolicy"

    [[lean_lib]]
    name = "PolicyHarness"

    [[lean_lib]]
    name = "PolicyGraph"

    [[lean_exe]]
    name = "${program}"
    root = "${module}"
  '';
in pkgs.llvmPackages_21.stdenv.mkDerivation {
  pname = "concrete-${program}";
  version = "2";
  src = pkgs.lib.fileset.toSource {
    root = ../.;
    fileset = pkgs.lib.fileset.unions [ ./BuildPackage.lean ./NativePolicy.lean ./PolicyGraph.lean ./PolicyHarness.lean
      (./. + "/${module}.lean") ../Concrete/Artifact/Sha256.lean ../Concrete/Native/Entry.lean ../Concrete/Native/Policy.lean
      ../Concrete/Native/Process.lean ];
  };
  nativeBuildInputs = [ lean ];
  inherit (platform) buildInputs;
  LEAN_NUM_THREADS = "4";
  dontConfigure = true;
  dontBuild = true;
  installPhase = ''
    lean -DautoImplicit=false --run nix/BuildPackage.lean tools ${config} "${platform.leanModule}" "${if module == "GeneratePolicy" then "" else platform.launcher}" ${program} "$out"
  '';
}
