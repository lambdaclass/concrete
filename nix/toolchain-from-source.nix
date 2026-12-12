{ pkgs, mkRelease, releaseLean }:
# THE SLICE-0 BUILD WITH ITS TOOLCHAIN BUILT FROM SOURCE (ROADMAP R-0761).
#
# `toolchain-from-source` is the slice-0 release (flake.nix, `mkRelease`) with one substitution: the
# pinned Lean is built from source (nix/lean-from-source.nix) instead of taken from the release
# archive. Its outputs are the `concrete` package and fixtures built with that Lean and the policy
# check, which links the slice-0 corpus images with the policy's clang, lld and sysroot and compares
# them with the committed ones. Nothing here lists toolchain packages by hand: the toolchain is the
# derivation closure of this output, which contains whatever those builds invoke (Lean, the clang
# stdenv, glibc's static libraries, Nix, the policy's LLVM tools and musl or entry object, and every
# derivation they are built from, down to the bootstrap seed).
#
# nix/QualifyToolchain.lean realises that closure with binary substituters disabled, rebuilds every
# derivation of it that is not fixed-output locally with `--check` and records each output's NAR
# hash, names the bootstrap seed the closure starts from and checks it and the binary inputs against
# nix/toolchain-seed.json, and compares the package and images with the ones the release archive's
# Lean builds (`packages.<system>.concrete`, `checks.<system>.native-tool-policy`).
let
  system = pkgs.stdenv.hostPlatform.system;
  lean-from-source = import ./lean-from-source.nix { inherit pkgs; };
  fromSource = mkRelease pkgs lean-from-source;
  # The overlay of the planted-nondeterminism control, used by nothing else: the static musl the
  # Linux policies link (their sysroot) writes 16 random bytes into its output, so two builds of it
  # differ. It replaces only the `pkgsStatic.musl` attribute the policy reads, not the libc of the
  # static cross stdenv, so the control rebuilds musl alone.
  plant = final: prev: {
    pkgsStatic = prev.pkgsStatic // {
      musl = prev.pkgsStatic.musl.overrideAttrs (old: {
        postInstall = (old.postInstall or "") + ''
          head -c 16 /dev/urandom > "$out/lib/planted-nondeterminism"
        '';
      });
    };
  };
in {
  inherit lean-from-source;
  # The outputs it links, also as attributes (passthru, not part of the derivation), so that
  # qualify-toolchain reads their store paths from the evaluation rather than from the links.
  toolchain-from-source = pkgs.runCommand "concrete-toolchain-from-source-${system}" {
    passthru = { inherit (fromSource) concrete check; };
  } ''
    mkdir "$out"
    ln -s ${lean-from-source} "$out/lean"
    ln -s ${fromSource.concrete} "$out/concrete"
    ln -s ${fromSource.concrete.fixtures} "$out/fixtures"
    ln -s ${fromSource.check} "$out/check"
  '';
  qualify-toolchain = import ./policy-tools.nix {
    inherit pkgs;
    lean = releaseLean;
    module = "QualifyToolchain";
    program = "qualify-toolchain";
  };
  controls = {
    musl = pkgs.pkgsStatic.musl;
    planted-musl = (pkgs.extend plant).pkgsStatic.musl;
    # The substituter probe: a small derivation cache.nixos.org serves. The control removes it from
    # the store and realises it the way `record` does, with substituters disabled; it must come back
    # built here, unsigned. Nothing else uses it.
    substituter-probe = pkgs.hello;
  };
}
