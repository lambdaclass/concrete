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
{ pkgs, lean, rustBin }:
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
          scope = dep.scope or "";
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
  # A Cargo package built offline from its own Cargo.lock with the given rust-overlay toolchain
  # (`rustBin`, pinned by flake.lock), with no code-generation flags of ours: no `target-cpu=native`
  # and no profile-guided training, so the binary is the same on every builder of a system.
  cargoTool = { pname, src, rev, toolchain, bins, cargoArgs }:
    (pkgs.makeRustPlatform { cargo = toolchain; rustc = toolchain; }).buildRustPackage ({
      inherit pname src;
      version = rev;
      cargoBuildFlags = lib.concatMap (b: [ "--bin" b ]) bins;
      doCheck = false;
      postInstall = "printf '%s\\n' ${rev} > $out/rev";
      passthru = { inherit rev; };
    } // cargoArgs);
in rec {
  # digama0/lean4lean 396a638 (2026-11-20), the head of the upstream arena-v4.35.0 branch: the
  # commit b73a4e7, "bump Lean toolchain to v4.35.0" (lean-toolchain and batteries v4.35.0), plus
  # only "feat: Lean Kernel Arena runner", which adds the NDJSON `--import` runner (Main.lean, and
  # lean4export as a dependency for its parser). Main.lean replays `.olean` environments as
  # leanchecker does, `--fresh` from an empty kernel environment, which is how it checks the roots;
  # the arena's tests (scripts/proofs/final_roots.lean, Q) are NDJSON, which `--import` reads.
  lean4lean = lakeTool rec {
    pname = "lean4lean";
    rev = "396a638ba1c05439045caaefbb57d329840835bc";
    src = github "digama0" "lean4lean" rev "sha256-AqfStY4hsGGuZQhkmLH9O3QdpYR7wD6O810Iwykjmjs=";
    exe = "lean4lean";
    # lake-manifest.json at that commit: batteries v4.35.0 and lean4export v4.35.0, the revision
    # scripts/proofs/external.pins names.
    deps = [ {
      name = "batteries";
      src = github "leanprover-community" "batteries" "66e469188fe07963e5cf666c7d4433f45b8131c5"
        "sha256-NwqmoIl8Ph79liBor3ZaIgJYtA4tXZI0KWMLsd433UE=";
    } {
      name = "lean4export";
      scope = "leanprover";
      src = assert pins.LEAN4EXPORT_URL == "https://github.com/leanprover/lean4export";
        assert pins.LEAN4EXPORT_REV == "5a9a355dc6c5fd82b69058d433e2ae2e8dfbf8fe";
        github "leanprover" "lean4export" pins.LEAN4EXPORT_REV "sha256-LysjGOikBaaOdZdwxA+RwzfnQweTaU3kpFuWc6LxmXc=";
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

  # DmitryKorolev/kefir 9f2ddbe (2026-12-13), the revision the Lean Kernel Arena runs: a Rust checker
  # of lean4export 3.1.0 streams that re-derives recursors. Its Cargo.toml and build.rs require Rust
  # 1.100.1 (rust-toolchain.toml). Built without its PGO script (scripts/pgo.sh, which compiles
  # with `-C target-cpu=native`); the profile changes speed, not what is checked.
  kefir = cargoTool rec {
    pname = "kefir";
    rev = "9f2ddbe16f394b36112cb49e52bdf50e9b95d824";
    src = github "DmitryKorolev" "kefir" rev "sha256-dHilet6XUeQ/eJOgSzb1QwtFtUux/5h2/0CJfofYcUs=";
    toolchain = rustBin.stable."1.100.1".minimal;
    bins = [ "kefir" ];
    cargoArgs.cargoLock.lockFile = "${src}/Cargo.lock";
  };

  # sdiehl/nano-lean v0.4.8 (cd5f470), the revision the Lean Kernel Arena runs: a parallel Rust
  # checker; `nl-fast` reads lean4export streams. rust-toolchain.toml names Rust 1.100.0. Built
  # without its PGO script (scripts/pgo.sh: `-C target-cpu=native` and a downloaded training set).
  nano-lean = cargoTool rec {
    pname = "nano-lean";
    rev = "cd5f470d6be6cd921842e9d119eaa60cf89604ae";
    src = github "sdiehl" "nano-lean" rev "sha256-S/VD4YmURaxtrzWtc/UTFPQfCHiFI9ixrn6+41nN5w0=";
    toolchain = rustBin.stable."1.100.0".minimal;
    bins = [ "nl-fast" ];
    cargoArgs.cargoLock.lockFile = "${src}/Cargo.lock";
  };

  # keithadler/tenet 0.11.4 (5046488), the revision the Lean Kernel Arena runs: a C# checker that
  # reads lean4export streams and `.olean` files. Built for net10.0 only (Directory.Build.props
  # also targets net8.0) as a framework-dependent app on nixpkgs' .NET 10 runtime; its projects
  # reference no NuGet package, so the lockfile (tenet-deps.json, `fetch-deps`) pins none.
  tenet = pkgs.buildDotnetModule rec {
    pname = "tenet";
    version = "0.11.4"; # VersionPrefix in Directory.Build.props at that commit
    rev = "50464880ee2ac902f0a44b7ced3a0a9b51a52363";
    src = github "keithadler" "tenet" rev "sha256-VD4G6NHmSQPf6AC6yodoLQnvZ0e+JCdVEwq73vAreb4=";
    projectFile = "src/Tenet.Cli/Tenet.Cli.csproj";
    nugetDeps = ./tenet-deps.json;
    dotnet-sdk = pkgs.dotnetCorePackages.sdk_10_0;
    dotnet-runtime = pkgs.dotnetCorePackages.runtime_10_0;
    dotnetFlags = [ "-p:TargetFrameworks=net10.0" ];
    dotnetInstallFlags = [ "--framework" "net10.0" ];
    executables = [ "tenet" ];
    doCheck = false;
    postInstall = "printf '%s\\n' ${rev} > $out/rev";
    passthru = { inherit rev; };
  };
}
