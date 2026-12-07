{ pkgs }:
let
  darwin = pkgs.stdenv.hostPlatform.isDarwin;
  # Lean 4.35.0 bundles libcrypto objects built for macOS 15.0.
  deploymentTarget = "15.0";
in {
  # The clean-environment launcher as a program argument ("-" when the host needs none).
  launcher = if darwin then "${pkgs.coreutils}/bin/env" else "-";
  buildInputs = pkgs.lib.optionals darwin [
    pkgs.apple-sdk_15
    (pkgs.darwinMinVersionHook deploymentTarget)
  ];
  leanModule = pkgs.writeText "PolicyPlatform.lean" ''
    import Concrete.Native.Policy

    namespace Concrete.NativePolicy

    -- The job constructors' deployment target is the one the package and its tools build for.
    example : macOSDeploymentTarget = "${deploymentTarget}" := rfl

    def macOSDeploymentVersion : Nat :=
      ${pkgs.lib.versions.major deploymentTarget} * 65536 + ${pkgs.lib.versions.minor deploymentTarget} * 256

    def cleanEnvironmentLauncher : Option String :=
      ${if darwin then ''some "${pkgs.coreutils}/bin/env"'' else "none"}

    end Concrete.NativePolicy
  '';
}
