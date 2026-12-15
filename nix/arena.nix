# The Lean Kernel Arena's tests at the pinned Lean release (ROADMAP R-0762, the qualification gate
# Q of scripts/proofs/final_roots.lean).
#
# vendor/lean-kernel-arena holds the arena's test sources (tests/ and tutorial/, Apache-2.0, NOTICE)
# copied from leanprover/lean-kernel-arena at `rev`. This derivation first checks them against that
# commit, fetched here as a fixed-output source: every file PROVENANCE lists has its recorded
# SHA-256 and upstream's exact bytes, and the directory holds no other file. Then it builds every
# test of the arena's CI set with the pinned Lean release and its bundled `leanexport`, the way the
# arena's `lka.py build-test` does, and writes `$out/manifest.tsv`, one row per test: its name (the
# test file's path under tests/ without `.yaml`, or `tutorial/<case>` for the tutorial's generated
# cases), the outcome the arena prescribes (accept, reject or either), the arena's time limit in
# seconds (0 when it sets none) and the SHA-256 of `$out/tests/<name>.ndjson`.
#
# The arena's tests are built with Lean v4.36.0 (tests/lean-toolchain); there is no arena commit
# whose tests are at v4.35.0 (they moved from v4.34 to v4.36), so they are rebuilt here at the
# release this repository pins. Static exports (`file:`) are copied unchanged. Tests are left out
# only as `excluded` and `notAtPinned` name them, and the build fails if that is not exactly the set
# left out: a test that stops building fails the build instead of shrinking the set.
{ pkgs, lean }:
let
  inherit (pkgs) lib;
  rev = "96f60f68221ebfc16b0e593fe5c1cf6da4e96b36";
  upstream = pkgs.fetchFromGitHub {
    owner = "leanprover";
    repo = "lean-kernel-arena";
    inherit rev;
    hash = "sha256-hZUukjPR/qMHI9JT8ABusUYbCcO3S947QKHRnlBfgcA=";
  };
  # The arena's own CI skips these (`skip-on-ci: true`): the real-world corpora, each a whole
  # library from Lean or another repository, and one slow performance test. All prescribe accept.
  excluded = [
    "cedar" "con-leche" "cslib" "init" "mathlib" "navier-stokes-euler" "reachability" "std"
    "perf/gf3-matrix-product"
  ];
  # Tests that do not elaborate at the pinned release, with the reason.
  notAtPinned = {
    # `Grind.CommRing.Expr.cancelInvs_cert` and `InvAtoms` are not in Lean v4.35.0.
    "perf/grind-field-kernel-cancel" = "uses grind's cancelInvs certificate, added after v4.35.0";
  };
  lakefile = pkgs.writeText "lakefile.toml" ''
    name = "test"

    [[lean_lib]]
    name = "Test"
  '';
in pkgs.stdenv.mkDerivation {
  pname = "lean-kernel-arena-tests";
  version = rev;
  src = ../vendor/lean-kernel-arena;
  nativeBuildInputs = [ lean pkgs.yq-go pkgs.jq ];
  LEAN_NUM_THREADS = "4";
  dontConfigure = true;
  dontFixup = true;
  buildPhase = ''
    runHook preBuild
    export HOME=$TMPDIR
    fail() { echo "arena: $*" >&2; exit 1; }

    # Provenance: the listed files, their recorded digests, upstream's bytes, nothing else.
    grep -v '^#' PROVENANCE | grep -v '^$' > rows
    while read -r digest path; do
      [ "$(sha256sum "$path" | cut -d' ' -f1)" = "$digest" ] || fail "digest differs: $path"
      cmp -s "$path" "${upstream}/$path" || fail "differs from ${rev}: $path"
    done < rows
    cut -d' ' -f3 rows | sort > listed
    [ "$(sort -u listed | wc -l)" = "$(wc -l < listed)" ] || fail "a path is listed twice"
    find . -type f ! -name PROVENANCE ! -name rows ! -name listed ! -name present | sed 's#^\./##' | sort > present
    [ -z "$(find . -type l)" ] || fail "symbolic link in the vendored tree"
    diff listed present >&2 || fail "the vendored files are not exactly those PROVENANCE lists"
    grep -qx 'LICENSE' listed || fail "LICENSE is not vendored"
    [ "$(cat tests/lean-toolchain)" = "leanprover/lean4:v4.36.0" ] \
      || fail "the arena's tests moved from v4.36.0 to $(cat tests/lean-toolchain); review the pin"

    built=$PWD/built
    mkdir -p "$built/tests" work
    : > manifest
    : > skipped
    record() { # NAME OUTCOME TIMEOUT
      printf '%s\t%s\t%s\t%s\n' "$1" "$2" "$3" "$(sha256sum "$built/tests/$1.ndjson" | cut -d' ' -f1)" >> manifest
    }
    # leanexport MODULE DECLS OUTFILE, in the current Lake workspace: exit 0, nothing on stderr.
    export_module() {
      local module=$1 decls=$2 file=$3
      mkdir -p "$(dirname "$file")"
      if [ -n "$decls" ]; then
        # shellcheck disable=SC2086
        lake env leanexport "$module" -- $decls > "$file" 2> export.err || return 1
      else
        lake env leanexport "$module" > "$file" 2> export.err || return 1
      fi
      [ ! -s export.err ]
    }
    cp -R tutorial work/tutorial
    chmod -R u+w work/tutorial
    echo "${lean.version}" | grep -qx '4.35.0' || fail "built with Lean ${lean.version}"
    printf 'leanprover/lean4:v4.35.0\n' > work/tutorial/lean-toolchain

    for y in $(cd tests && find . -name '*.yaml' | sed 's#^\./##' | sort); do
      name=''${y%.yaml}
      t=$(yq -o=json . "tests/$y")
      get() { jq -r --arg k "$1" '.[$k] // empty | if type == "array" then join(" ") else tostring end' <<< "$t"; }
      if [ "$(get skip-on-ci)" = true ] || [ -n "$(get url)" ]; then
        printf '%s\n' "$name" >> skipped; continue
      fi
      outcome=$(get outcome); timeout=$(get timeout); timeout=''${timeout:-0}
      decls=$(get export-decls)
      if [ -n "$(get file)" ]; then
        mkdir -p "$(dirname "$built/tests/$name")"
        cp "$(get file)" "$built/tests/$name.ndjson"
        record "$name" "$outcome" "$timeout"
      elif [ -n "$(get leanfile)" ]; then
        w=work/$name
        mkdir -p "$w"
        cp "$(get leanfile)" "$w/Test.lean"
        cp ${lakefile} "$w/lakefile.toml"
        printf 'leanprover/lean4:v4.35.0\n' > "$w/lean-toolchain"
        if (cd "$w" && lake build Test > build.log 2>&1 && export_module Test "$decls" "$built/tests/$name.ndjson"); then
          record "$name" "$outcome" "$timeout"
        else
          printf '%s\n' "$name" >> skipped
          echo "arena: $name does not build at v4.35.0: $(tail -c 400 "$w/build.log")" >&2
        fi
      elif [ "$(get dir)" = tutorial ] && [ -n "$(get module)" ]; then
        (cd work/tutorial && lake build "$(get module)" > build.log 2>&1 \
          && export_module "$(get module)" "$decls" "$built/tests/$name.ndjson") \
          || fail "$name: $(tail -c 400 work/tutorial/build.log)"
        record "$name" "$outcome" "$timeout"
      elif [ "$(get dir)" = tutorial ] && [ "$(get multiple)" = true ]; then
        # The run the arena's tutorial.yaml gives: build the test-case DSL, then elaborate the
        # tutorial, which writes each case to $OUT/good or $OUT/bad.
        cases=$PWD/work/cases
        mkdir -p "$cases"
        (cd work/tutorial && lake build Tutorial.Meta > build.log 2>&1 \
          && OUT=$cases LEAN_ABORT_ON_PANIC=1 lake env lean Tutorial.lean > run.log 2>&1) \
          || fail "tutorial: $(tail -c 400 work/tutorial/build.log work/tutorial/run.log)"
        for kind in good bad; do
          for f in "$cases/$kind"/*.ndjson; do
            [ -e "$f" ] || fail "tutorial wrote no $kind case"
            case_name=tutorial/$(basename "$f" .ndjson)
            mkdir -p "$built/tests/tutorial"
            cp "$f" "$built/tests/$case_name.ndjson"
            record "$case_name" "$([ "$kind" = good ] && echo accept || echo reject)" "$timeout"
          done
        done
      else
        fail "$name: a test of a kind this derivation does not build"
      fi
      case "$outcome" in accept|reject|either) ;; *) [ "$(get multiple)" = true ] || fail "$name: outcome '$outcome'";; esac
    done

    sort skipped > skipped.sorted
    printf '%s\n' ${lib.escapeShellArgs (excluded ++ builtins.attrNames notAtPinned)} | sort > expected
    diff expected skipped.sorted >&2 || fail "the tests left out are not exactly excluded and notAtPinned"
    sort manifest > "$built/manifest.tsv"
    runHook postBuild
  '';
  installPhase = ''
    mkdir -p $out
    cp -R built/. $out/
    printf '%s\n' ${rev} > $out/rev
  '';
  passthru = { inherit rev excluded notAtPinned; };
}
