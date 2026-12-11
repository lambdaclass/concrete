{ pkgs, lean }:
let
  llvm = pkgs.llvmPackages_21;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  inherit (import ./policy-platform.nix { inherit pkgs; }) launcher;
  musl = pkgs.pkgsStatic.musl;
  sdk = pkgs.apple-sdk_15;
  policyTool = module: program: import ./policy-tools.nix { inherit pkgs lean module program; };
  systemName = pkgs.stdenv.hostPlatform.system;
  # The freestanding profile's entry object for `target` (R-0754, round 6): the Lean-rendered text of
  # Concrete/Native/Entry.lean, assembled by this host's pinned clang with the policy's assembler
  # flags. It is the profile's whole sysroot (`lib/entry.o`).
  entryFor = target: pkgs.runCommand "concrete-native-entry-${target}" {
    nativeBuildInputs = [ (policyTool "RenderEntry" "render-entry") ];
  } ''
    render-entry ${target} ${llvm.clang-unwrapped}/bin/clang "$out"
  '';
  # One policy for `target` built from this host's pinned LLVM. `profile` is the link profile:
  # "musl" (static musl), "freestanding" (no libc, the entry object; aarch64-linux only) or "darwin".
  mkPolicy = { target, profile }:
    let
      sysroot = if profile == "musl" then musl else if profile == "freestanding" then entryFor target
        else sdk;
      roots = [ llvm.clang-unwrapped llvm.lld llvm.llvm ] ++
        (if profile == "darwin" then [ sdk pkgs.coreutils ] else [ sysroot ]);
    in pkgs.runCommand "concrete-native-tool-policy-${target}-${profile}" {
      __structuredAttrs = true;
      nativeBuildInputs = [ (policyTool "GeneratePolicy" "generate-policy") ];
      exportReferencesGraph.nativeClosure = roots;
      systemName = target;
      nativeInputs = {
        clang = "${llvm.clang-unwrapped}/bin/clang";
        linker = "${llvm.lld}/bin/${if profile == "darwin" then "ld64.lld" else "ld.lld"}";
        objdump = "${llvm.llvm}/bin/llvm-objdump";
        sysroot = if profile == "darwin" then sdk.sdkroot else "${sysroot}";
        revision = llvm.llvm.version;
      } // pkgs.lib.optionalAttrs (profile != "darwin") {
        readelf = "${llvm.llvm}/bin/llvm-readelf";
      } // pkgs.lib.optionalAttrs (profile == "freestanding") {
        entry = "${sysroot}/lib/entry.o";
      } // pkgs.lib.optionalAttrs (profile == "darwin") { inherit launcher; };
    } ''
      generate-policy "$NIX_ATTRS_JSON_FILE" "''${outputs[out]}"
    '';
  # Slice 0's checked profile of this system: freestanding on aarch64-linux (owner decision
  # 2026-12-10), static musl on x86_64-linux until its own round, the SDK on Darwin.
  checkedProfile = if systemName == "aarch64-linux" then "freestanding" else if linux then "musl"
    else "darwin";
in {
  policy = mkPolicy { target = systemName; profile = checkedProfile; };
  # The static-musl comparison build of the freestanding system (decisions.md 2026-12-10, item 1):
  # the Nix package check links the same objects with it and compares what both images do.
  comparisonPolicy = if checkedProfile == "freestanding"
    then mkPolicy { target = systemName; profile = "musl"; } else null;
  # The aarch64-linux freestanding policy built from this host's LLVM, for the census check's fresh
  # build of the aarch64-linux images on any Linux host (scripts/checks/compiler/native_image_census.lean).
  aarch64FreestandingPolicy = if linux
    then mkPolicy { target = "aarch64-linux"; profile = "freestanding"; } else null;
  check = concrete:
    let
      expectedCompiler = pkgs.llvmPackages_21.clang-unwrapped;
      expectedLinker = pkgs.llvmPackages_21.lld;
      expectedTools = pkgs.llvmPackages_21.llvm;
      platform = pkgs.stdenv.hostPlatform;
      # Selected independently of the policy (the qualification roots): the checked profile's
      # link-input root of this system.
      expectedSysroot = if checkedProfile == "freestanding" then entryFor systemName
        else if platform.isLinux then pkgs.pkgsStatic.musl else pkgs.apple-sdk_15;
      comparison = mkPolicy { target = systemName; profile = "musl"; };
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
    } // pkgs.lib.optionalAttrs (checkedProfile == "freestanding") {
      # The static-musl build the freestanding images are compared with (exit status, stdout and
      # stderr bytes), linked from the same objects.
      comparisonPolicy = "${comparison}/tool-policy.json";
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
