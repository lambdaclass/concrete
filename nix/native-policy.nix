{ pkgs, lean }:
let
  llvm = pkgs.llvmPackages_21;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  musl = pkgs.pkgsStatic.musl;
  sdk = pkgs.apple-sdk_15;
  policyTool = module: program: import ./policy-tools.nix { inherit pkgs lean module program; };
  roots = [ llvm.clang-unwrapped llvm.lld llvm.llvm ] ++ (if linux then [ musl ] else [ sdk ]);
  systemName = pkgs.stdenv.hostPlatform.system;
in {
  policy = pkgs.runCommand "concrete-native-tool-policy" {
    __structuredAttrs = true;
    nativeBuildInputs = [ (policyTool "GeneratePolicy" "generate-policy") ];
    exportReferencesGraph.nativeClosure = roots;
    inherit systemName;
    nativeInputs = {
      clang = "${llvm.clang-unwrapped}/bin/clang";
      linker = "${llvm.lld}/bin/${if linux then "ld.lld" else "ld64.lld"}";
      objdump = "${llvm.llvm}/bin/llvm-objdump";
      sysroot = if linux then "${musl}" else sdk.sdkroot;
      revision = llvm.llvm.version;
    } // pkgs.lib.optionalAttrs linux {
      readelf = "${llvm.llvm}/bin/llvm-readelf";
    };
  } ''
    generate-policy "$NIX_ATTRS_JSON_FILE" "''${outputs[out]}"
  '';
  check = concrete: pkgs.runCommand "concrete-native-tool-policy-check" ({
    __structuredAttrs = true;
    nativeBuildInputs = [ (policyTool "QualifyPolicy" "qualify-policy") ];
    exportReferencesGraph = { nativeClosure = roots; packageClosure = [ concrete ]; };
    inherit systemName;
    package = "${concrete}";
    fixtures = "${concrete.fixtures}";
    qualificationRoots = {
      clang = "${llvm.clang-unwrapped}";
      lld = "${llvm.lld}";
      llvm = "${llvm.llvm}";
      sysroot = if linux then "${musl}" else sdk.sdkroot;
      revision = llvm.llvm.version;
    };
  } // pkgs.lib.optionalAttrs (!linux) {
    __impureHostDeps = [ "/usr/bin/codesign" ];
  }) ''
    mkdir -p installation/bin installation/share/concrete
    cp -p ${concrete}/bin/concrete installation/bin/
    qualify-policy "$NIX_ATTRS_JSON_FILE" "''${outputs[out]}"
  '';
}
