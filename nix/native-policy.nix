{ pkgs }:
let
  inherit (pkgs) lib;
  llvm = pkgs.llvmPackages_21;
  linux = pkgs.stdenv.hostPlatform.isLinux;
  arm = pkgs.stdenv.hostPlatform.isAarch64;
  musl = pkgs.pkgsStatic.musl;
  sdk = pkgs.apple-sdk_15;
  triple = if linux then
    (if arm then "aarch64" else "x86_64") + "-unknown-linux-musl"
    else "arm64-apple-macosx15.0";
  clang = "${llvm.clang-unwrapped}/bin/clang";
  files = {
    clangDriver = clang;
    compiler = clang;
    assembler = clang;
    linker = "${llvm.lld}/bin/${if linux then "ld.lld" else "ld64.lld"}";
    objdump = "${llvm.llvm}/bin/llvm-objdump";
  } // (if linux then {
    inspector = "${llvm.llvm}/bin/llvm-readelf";
    sysroot = "${lib.getDev musl}";
    crt1 = "${musl}/lib/crt1.o";
    crti = "${musl}/lib/crti.o";
    crtn = "${musl}/lib/crtn.o";
    libc = "${musl}/lib/libc.a";
  } else {
    sysroot = sdk.sdkroot;
    libSystem = "${sdk.sdkroot}/usr/lib/libSystem.tbd";
  });
  plan = {
    schemaVersion = 1;
    target = if linux then pkgs.stdenv.hostPlatform.system else "aarch64-macos";
    targetTriple = triple;
    # The unwrapped driver uses its own integrated compiler and assembler.
    clangWrapperConfig = null;
    compileFlags = [
      "--no-default-config" "--target=${triple}" "--sysroot=${files.sysroot}"
      "-fintegrated-as" "-nostdinc" "-c" "-O0" "-g0" "-w"
      "-ffile-prefix-map={stage}=." "-fdebug-prefix-map={stage}=." "-fdebug-compilation-dir=."
    ];
    linkFlags = if linux then [
      "-static" "--build-id=none" "--sysroot=${files.sysroot}"
    ] else [
      "-arch" "arm64" "-platform_version" "macos" "15.0" "15.0"
      "-no_uuid" "-adhoc_codesign" "-syslibroot" files.sysroot
    ];
    linkOrder = if linux then [ "crt1" "crti" "{objects}" "libc" "crtn" ]
      else [ "{objects}" "libSystem" ];
    environment = { LC_ALL = "C"; TZ = "UTC"; SOURCE_DATE_EPOCH = "1"; ZERO_AR_DATE = "1"; };
    executionAssumptions = lib.optionals (!linux) [ "P_macos_dyld" "P_macos_libsystem" ];
    inherit files;
  };
  roots = [ llvm.clang-unwrapped llvm.lld llvm.llvm ]
    ++ (if linux then [ musl (lib.getDev musl) ] else [ sdk ]);
  policyBuild = name: extra: command: pkgs.runCommand name ({
    __structuredAttrs = true;
    nativeBuildInputs = [ pkgs.python3 pkgs.nix ];
    exportReferencesGraph.nativeClosure = roots;
    inherit plan;
  } // extra) (lib.optionalString (command == "check") ''
    python3 -I ${./check-policy-schema.py} ${extra.candidate}
  '' + ''
    python3 -I ${./native-policy.py} ${command} "''${outputs[out]}"
  '');
in rec {
  policy = policyBuild "concrete-native-tool-policy" {} "generate";
  check = concrete: policyBuild "concrete-native-tool-policy-check" {
    exportReferencesGraph = { nativeClosure = roots; packageClosure = [ concrete ]; };
    candidate = "${concrete}/share/concrete/tool-policy.json";
    cli = "${concrete}/bin/concrete";
    fixture = ../tests/slice0/answer.con;
  } "check";
}
