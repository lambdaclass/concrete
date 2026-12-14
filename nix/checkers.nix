# The independent checkers of slice 0's final roots (ROADMAP R-0762), as fixed-output sources built
# offline with the pinned Lean release. The other two of the five come from that release itself,
# pinned by its archive hash in flake.nix: `leanchecker` and `lake comparator` (Lean v4.35.0 merged
# the standalone comparator into Lake; leanprover/comparator's README deprecates the repository).
#
# con-leche and nanoda are built at the revisions scripts/proofs/external.pins names (R-0702), read
# from that file, so the two builders cannot drift apart: a revision change there without the
# matching hash here fails the fetch. lean4lean is pinned here, at the upstream commit that moved it
# to Lean v4.35.0. The release bundles a lean4lean too, but from a fork branch
# (Kha/lean4lean lean4-bundle-4.35, src/CMakeLists.txt of Lean v4.35.0) built with an older
# toolchain: it refuses v4.35.0 `.olean` files ("incompatible header") and reads only NDJSON.
{ pkgs, lean }:
let
  inherit (pkgs) lib;
  toolchain = "leanprover/lean4:v4.35.0";
  pins = lib.listToAttrs (map (line:
    let m = builtins.match "([A-Z0-9_]+)=(.*)" line;
    in lib.nameValuePair (builtins.elemAt m 0) (builtins.elemAt m 1))
    (builtins.filter (line: builtins.match "[A-Z0-9_]+=.*" line != null)
      (lib.splitString "\n" (builtins.readFile ../scripts/proofs/external.pins))));
  github = owner: repo: rev: hash:
    assert builtins.stringLength rev == 40;
    pkgs.fetchFromGitHub { inherit owner repo rev hash; };
  # A Lake package built offline: each dependency is a fixed-output source handed to Lake as a path
  # package (`--packages`, as nix/concrete.nix does), so Lake never fetches.
  lakeTool = { pname, src, rev, exe, deps ? [ ] }:
    let
      overrides = pkgs.writeText "${pname}-lake-packages.json" (builtins.toJSON {
        version = "1.3.0";
        packages = map (dep: {
          type = "path";
          inherit (dep) name;
          dir = ".lake/packages/${dep.name}";
          scope = "";
          manifestFile = "lake-manifest.json";
          configFile = "lakefile.toml";
          inherited = false;
        }) deps;
      });
    in pkgs.stdenv.mkDerivation {
      inherit pname src;
      version = rev;
      nativeBuildInputs = [ lean ];
      LEAN_NUM_THREADS = "4";
      dontConfigure = true;
      dontStrip = true;
      postUnpack = lib.concatMapStrings (dep: ''
        mkdir -p "$sourceRoot/.lake/packages"
        cp -R ${dep.src} "$sourceRoot/.lake/packages/${dep.name}"
        chmod -R u+w "$sourceRoot/.lake/packages/${dep.name}"
      '') deps;
      buildPhase = ''
        runHook preBuild
        [ "$(cat lean-toolchain)" = "${toolchain}" ] \
          || { echo "${pname}@${rev} declares $(cat lean-toolchain), not ${toolchain}" >&2; exit 1; }
        export HOME=$TMPDIR
        lake --no-cache build --packages=${overrides} ${exe}
        runHook postBuild
      '';
      installPhase = ''
        install -Dm755 .lake/build/bin/${exe} $out/bin/${exe}
        printf '%s\n' ${rev} > $out/rev
      '';
      passthru = { inherit rev; };
    };
in rec {
  # digama0/lean4lean b73a4e7 (2026-11-20), "bump Lean toolchain to v4.35.0": the latest commit
  # whose lean-toolchain is v4.35.0 and whose batteries is v4.35.0, and the base of the upstream
  # arena-v4.35.0 branch (which adds only the NDJSON `--import` runner). Main.lean replays `.olean`
  # environments as leanchecker does, `--fresh` from an empty kernel environment.
  lean4lean = lakeTool rec {
    pname = "lean4lean";
    rev = "b73a4e74c5a6ac59800d64c08f79d3f3b746dd0c";
    src = github "digama0" "lean4lean" rev "sha256-YXVpIUwKXBacKTmVXykus9qsVe83m9vzfovivjqwRQI=";
    exe = "lean4lean";
    # lake-manifest.json at that commit: batteries v4.35.0.
    deps = [ {
      name = "batteries";
      src = github "leanprover-community" "batteries" "66e469188fe07963e5cf666c7d4433f45b8131c5"
        "sha256-NwqmoIl8Ph79liBor3ZaIgJYtA4tXZI0KWMLsd433UE=";
    } ];
  };

  con-leche =
    assert pins.CONLECHE_URL == "https://github.com/leanprover/con-leche";
    assert pins.CONLECHE_TOOLCHAIN == toolchain;
    lakeTool {
      pname = "con-leche";
      rev = pins.CONLECHE_REV;
      src = github "leanprover" "con-leche" pins.CONLECHE_REV "sha256-5eazSzZZGui8ivC7IPj8HAKT6USpAcRT4jTG1eUzabQ=";
      exe = "con-leche";
    };

  nanoda =
    assert pins.NANODA_URL == "https://github.com/ammkrn/nanoda_lib";
    let src = github "ammkrn" "nanoda_lib" pins.NANODA_REV "sha256-O14wwFIIFYEXFWtJyGWbBGtpduvpV94GP4HDtDj9y+Y=";
    in pkgs.rustPlatform.buildRustPackage {
      pname = "nanoda";
      version = pins.NANODA_REV;
      inherit src;
      cargoLock.lockFile = "${src}/Cargo.lock";
      # The thread stack raised from 16 MiB to 256 MiB, as the Lean Kernel Arena and
      # scripts/proofs/lake_tool.sh do; the build fails if the line is not there to patch.
      postPatch = ''
        grep -qF 'STACK_SIZE: usize = 16_777_216;' src/lib.rs
        substituteInPlace src/lib.rs \
          --replace-fail 'STACK_SIZE: usize = 16_777_216;' 'STACK_SIZE: usize = 268_435_456;'
      '';
      doCheck = false;
      postInstall = "printf '%s\\n' ${pins.NANODA_REV} > $out/rev";
      passthru.rev = pins.NANODA_REV;
    };
}
