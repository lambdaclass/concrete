{ pkgs, lean }:
let
  llvm = pkgs.llvmPackages_21;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  inherit (import ./policy-platform.nix { inherit pkgs; }) launcher;
  musl = pkgs.pkgsStatic.musl;
  sdk = pkgs.apple-sdk_15;
  policyTool = module: program: import ./policy-tools.nix { inherit pkgs lean module program; };
  roots = [ llvm.clang-unwrapped llvm.lld llvm.llvm ] ++
    (if linux then [ musl ] else [ sdk pkgs.coreutils ]);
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
    } // pkgs.lib.optionalAttrs (!linux) { inherit launcher; };
  } ''
    generate-policy "$NIX_ATTRS_JSON_FILE" "''${outputs[out]}"
  '';
  check = concrete:
    let
      expectedCompiler = pkgs.llvmPackages_21.clang-unwrapped;
      expectedLinker = pkgs.llvmPackages_21.lld;
      expectedTools = pkgs.llvmPackages_21.llvm;
      platform = pkgs.stdenv.hostPlatform;
      expectedSysroot = if platform.isLinux then pkgs.pkgsStatic.musl else pkgs.apple-sdk_15;
    in pkgs.runCommand "concrete-native-tool-policy-check" ({
      __structuredAttrs = true;
      nativeBuildInputs = [ (policyTool "QualifyPolicy" "qualify-policy") ];
      exportReferencesGraph = {
        nativeClosure = [ expectedCompiler expectedLinker expectedTools expectedSysroot ]
          ++ pkgs.lib.optional platform.isDarwin pkgs.coreutils;
        packageClosure = [ concrete ];
      };
      systemName = platform.system;
      package = "${concrete}";
      fixtures = "${concrete.fixtures}";
      redirfd = "${pkgs.execline}/bin/redirfd";
      ln = "${pkgs.coreutils}/bin/ln";
      qualificationRoots = {
        clang = "${expectedCompiler}";
        lld = "${expectedLinker}";
        llvm = "${expectedTools}";
        sysroot = if platform.isLinux then "${expectedSysroot}" else expectedSysroot.sdkroot;
        revision = expectedTools.version;
      } // pkgs.lib.optionalAttrs platform.isLinux {
        patchelf = "${pkgs.patchelf}/bin/patchelf";
      } // pkgs.lib.optionalAttrs platform.isDarwin {
        coreutils = "${pkgs.coreutils}";
      };
    } // pkgs.lib.optionalAttrs platform.isLinux {
      # The committed slice-0 images of this system, which the native build must reproduce
      # (ROADMAP R-0754: the census reads them; this is where the other system's are rebuilt).
      goldenImages = "${builtins.path {
        path = ../tests/golden/native_image + "/${platform.system}";
        name = "native-image-${platform.system}";
      }}";
    }) ''
      qualify-policy "$NIX_ATTRS_JSON_FILE" "''${outputs[out]}"
    '';
}
