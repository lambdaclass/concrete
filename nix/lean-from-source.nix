{ pkgs }:
# THE PINNED LEAN BUILT FROM SOURCE (ROADMAP R-0761). The package and the devshell use the official
# v4.35.0 release archive (flake.nix, `leanFor`), a binary built by Lean's own CI; this derivation
# builds the same tagged tree through Nix so that the from-source toolchain qualification
# (nix/QualifyToolchain.lean) can compare the `concrete` executable and the slice-0 images built with
# it against those built with the archive. Every input is a source tree pinned by hash. What it
# does NOT reproduce, each a recorded difference from the archive rather than an equivalence:
#   - Lean's stage0 is the C code generated from Lean sources that the tag commits (`stage0/`): Lean
#     bootstraps from it, so it is trusted as source here, as in every Lean build.
#   - The release links its runtime with Lean's bundled LLVM toolchain; this one uses the Nix stdenv.
#   - `leantar` (Lake's cache archiver) is a binary the build would download from GitHub; it is not
#     built, so `bin/leantar` is absent. The slice-0 build runs Lake with `--no-cache` and never calls it.
#   - The `lean4lean` and `nanoda` checkers, which Lean's release CI builds explicitly (they are not in
#     the default build), are not built.
let
  inherit (pkgs) lib fetchFromGitHub;
  version = "4.35.0";
  # The mimalloc and CaDiCaL revisions Lean's CMakeLists.txt at this tag fetches with git at configure
  # time (`GIT_TAG v3.4.5`, `GIT_TAG rel-2.1.2`), pinned here by hash because the sandbox has no network.
  mimalloc = fetchFromGitHub {
    owner = "microsoft";
    repo = "mimalloc";
    rev = "acf2fdd329f9dc2a7ffe3f12a133fe7175e39378";
    hash = "sha256-vNVZw2YsDkf0GcdFTNb/fXMQLQYvoc8P425LupPShpo=";
  };
  # Its build header records the build's `date` and `uname -srmn` in the library (found by the
  # rebuild check of nix/QualifyToolchain.lean, 2026-12-12): both are replaced by constants, so the
  # bytes depend on the source alone. A DATE must stay defined: without it version.cpp uses
  # __DATE__ and __TIME__.
  cadical = (pkgs.cadical.override { version = "2.1.2"; }).overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace scripts/make-build-header.sh \
        --replace-fail '`date 2>/dev/null|' '`echo reproducible|' \
        --replace-fail '`uname -srmn 2>/dev/null`' 'nix'
    '';
    src = fetchFromGitHub {
      owner = "arminbiere";
      repo = "cadical";
      rev = "3ff42f04384489916f017acd6d5e7cbfa7257be7";
      hash = "sha256-fhvQd/f8eaw7OA2/XoOTVOnQxSSxUvugu6VWo2nmpQ0=";
    };
  });
  # Static-only GMP, libuv and OpenSSL, as the release archive bundles them (`lib/libgmp.a`,
  # `libuv.a`, `libssl.a`, `libcrypto.a`): `leanc` links what CMake found, and the package links
  # `concrete` as a static PIE (nix/concrete.nix), which a shared library cannot enter.
  gmp = (pkgs.gmp.override { withStatic = true; }).overrideAttrs (old: {
    configureFlags = (old.configureFlags or [ ]) ++ [ "--disable-shared" ];
  });
  libuv = pkgs.libuv.overrideAttrs (old: {
    configureFlags = (old.configureFlags or [ ]) ++ [ "--disable-shared" ];
    # nixpkgs: separateDebugInfo breaks the static build (NixOS/nixpkgs#219466).
    separateDebugInfo = false;
  });
  openssl = pkgs.openssl.override { static = true; };
in assert builtins.readFile ../lean-toolchain == "leanprover/lean4:v${version}\n";
# Built with the same clang stdenv as the package (nix/concrete.nix); Lean's CMake also queries the
# compiler with clang's `--print-target-triple`.
pkgs.llvmPackages_21.stdenv.mkDerivation (finalAttrs: {
  pname = "lean4-from-source";
  inherit version;
  src = fetchFromGitHub {
    owner = "leanprover";
    repo = "lean4";
    rev = "eb6cafb7290e8bd5f2937522d8d804f58f02bafc";
    hash = "sha256-WjyIRo2BvfnNq13r+YSnTc6VaYupKJIsgfQhFBMa0aU=";
  };
  # git only for configuring the lean4lean and nanoda ExternalProjects, which are not built (gitMinimal:
  # the full git's closure contains a Rust toolchain that bootstraps from an upstream binary).
  nativeBuildInputs = [ pkgs.cmake pkgs.pkg-config pkgs.gitMinimal ];
  buildInputs = [ gmp libuv openssl cadical ];
  # FetchContent finds the populated source directory and does not call git. The stage builds do not
  # receive INSTALL_LEANTAR, so its default is turned off in both stages' sources.
  # `Lean.githash` is the fetched commit, as in the release archive (USE_GITHASH reads a .git
  # directory the source tree does not have); the package's spawn audit requires that revision.
  postPatch = ''
    substituteInPlace src/CMakeLists.txt --replace-fail 'set(GIT_SHA1 "")' 'set(GIT_SHA1 "${finalAttrs.src.rev}")'
  '';
  preConfigure = ''
    patchShebangs stage0/src/bin/ src/bin/
    for file in src/CMakeLists.txt stage0/src/CMakeLists.txt; do
      substituteInPlace "$file" --replace-fail \
        'option(INSTALL_LEANTAR "Install a copy of leantar" ON)' \
        'option(INSTALL_LEANTAR "Install a copy of leantar" OFF)'
    done
    mkdir -p build/mimalloc/src
    cp -R ${mimalloc} build/mimalloc/src/mimalloc
    chmod -R u+w build/mimalloc
  '';
  cmakeFlags = [
    "-DUSE_GITHASH=OFF"
    "-DINSTALL_LICENSE=OFF"
    "-DFETCHCONTENT_FULLY_DISCONNECTED=ON"
    "-DCADICAL=${cadical}/bin/cadical"
    # A path that is never executed: setting it stops the configure-time download, and the
    # INSTALL_LEANTAR default turned off above keeps it out of the stages and the installation.
    "-DLEANTAR=/leantar-not-built"
  ];
  passthru = { inherit mimalloc cadical gmp libuv openssl; };
  meta.mainProgram = "lean";
})
