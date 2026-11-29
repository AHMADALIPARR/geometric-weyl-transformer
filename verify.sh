#!/usr/bin/env bash
# This file is part of Geometric Weyl Transformer.
# Copyright (C) 2026 AHMAD ALI PARR / SnapKitty Research Lab
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU Affero General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU Affero General Public License for more details.
#
# You should have received a copy of the GNU Affero General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.

# verify.sh — verification gates G00-G14 for the Geometric Weyl
# Transformer Scala 3 + Liquid Haskell + linear-type integration.
#
# Each gate prints its name, the exact command run, the exit code, and the
# measured result (counts where applicable). A missing dependency reports
# the gate as BLOCKED (gate exit code 2, with the reason printed), never
# as a success.
#
# Usage: ./verify.sh [--work DIR]
#   --work DIR  keep all generated drivers, binaries and logs in DIR
#               (default: a fresh directory under ${TMPDIR:-/tmp}).
#
# Exit code: 0  every required gate PASS
#            1  at least one gate FAIL (verdict REJECT)
#            2  no FAIL but at least one gate BLOCKED (verdict BLOCKED)
#
# No Python anywhere. Bash + the repo's own toolchains only (sbt/Scala 3,
# GHC 9.4.7, Liquid Haskell plugin, Lean 4.19.0 via elan, Alloy 6 jar).
# The script does not install toolchains; it reports a gate BLOCKED when
# a toolchain it needs is absent.

set -u

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$REPO_ROOT"

WORK=""
while [ $# -gt 0 ]; do
  case "$1" in
    --work) WORK="$2"; shift 2 ;;
    *) echo "verify.sh: unknown argument: $1" >&2; exit 2 ;;
  esac
done
if [ -z "$WORK" ]; then
  WORK="$(mktemp -d "${TMPDIR:-/tmp}/gwt-verify.XXXXXX")"
fi
mkdir -p "$WORK"
SUMMARY_FILE="$WORK/summary.tsv"
: > "$SUMMARY_FILE"
echo "verify.sh work directory: $WORK"

ANY_FAIL=0
ANY_BLOCKED=0

# ---------------------------------------------------------------------------
# Toolchain discovery (host paths first, then PATH; never a hard-coded
# offline repo: in CI sbt runs online).
# ---------------------------------------------------------------------------

find_first_executable() {
  for candidate in "$@"; do
    if [ -n "$candidate" ] && [ -x "$candidate" ]; then
      echo "$candidate"
      return 0
    fi
  done
  return 1
}

JAVA_BIN="$(find_first_executable "$(command -v java || true)" \
  "$HOME/workspace/.tools/java/jdk-21.0.13.1+2-jre/bin/java" || true)"
SBT_BIN="$(find_first_executable "$(command -v sbt || true)" \
  "$HOME/workspace/.tools/sbt/bin/sbt" "$HOME/sbt/bin/sbt" || true)"
SCALAC_BIN="$(find_first_executable "$(command -v scalac || true)" \
  "$HOME/workspace/.tools/scala3-3.3.4/bin/scalac" \
  "$HOME/scala3-3.3.4/bin/scalac" || true)"
GHC_BIN="$(find_first_executable "$(command -v ghc || true)" \
  "$HOME/.ghcup/bin/ghc" || true)"
CABAL_BIN="$(find_first_executable "$(command -v cabal || true)" \
  "$HOME/.ghcup/bin/cabal" "$HOME/.cabal/bin/cabal" || true)"
LAKE_BIN="$(find_first_executable \
  "$HOME/.elan/toolchains/leanprover--lean4---v4.19.0/bin/lake" \
  "$(command -v lake || true)" || true)"
_alloy_env="${ALLOY_JAR:-}"
ALLOY_JAR=""
for _alloy_candidate in "$_alloy_env" \
    "$HOME/workspace/.tools/alloy/org.alloytools.alloy.dist.jar" \
    "$HOME/.cache/alloy/org.alloytools.alloy.dist.jar" \
    "$HOME/.local/share/alloy/org.alloytools.alloy.dist.jar"; do
  if [ -n "$_alloy_candidate" ] && [ -f "$_alloy_candidate" ]; then
    ALLOY_JAR="$_alloy_candidate"
    break
  fi
done
unset _alloy_env _alloy_candidate
# The Liquid Haskell package db lives in the cabal store. Prefer the
# ghc-9.4.7 store; fall back to any ghc-*/package.db so a store that
# landed under a different GHC version directory is found and reported
# instead of silently missing. (On the runner the `cabal install --lib`
# step can land the store under a different GHC version than 9.4.7.)
# Last resort: search the whole store tree, in case the layout differs.
LH_PKGDB=""
for _cand in "$HOME/.cabal/store/ghc-9.4.7/package.db" "$HOME"/.cabal/store/*/package.db; do
  if [ -d "$_cand" ]; then LH_PKGDB="$_cand"; break; fi
done
if [ -z "$LH_PKGDB" ]; then
  _found="$(find "$HOME/.cabal/store" -name 'package.db' -type d -print 2>/dev/null | head -1 || true)"
  [ -n "$_found" ] && LH_PKGDB="$_found"
  unset _found
fi
unset _cand

if [ -n "$JAVA_BIN" ]; then
  export PATH="$(dirname "$JAVA_BIN"):$PATH"
fi
# Cabal (and sbt/scalac/lake) locate their compilers through PATH, so the
# directories of every discovered toolchain go on PATH too. Without this,
# `cabal build` fails with "program 'ghc' ... could not be found" even
# though verify.sh itself found ghc by absolute path.
for _tool_bin in "$JAVA_BIN" "$SBT_BIN" "$SCALAC_BIN" "$GHC_BIN" "$CABAL_BIN" "$LAKE_BIN"; do
  if [ -n "$_tool_bin" ]; then
    _tool_dir="$(dirname "$_tool_bin")"
    case ":$PATH:" in
      *":$_tool_dir:"*) ;;
      *) PATH="$_tool_dir:$PATH" ;;
    esac
  fi
done
unset _tool_bin _tool_dir
export ELAN_TOOLCHAIN="${ELAN_TOOLCHAIN:-leanprover/lean4:v4.19.0}"

GHC_VERSION=""
if [ -n "$GHC_BIN" ]; then
  GHC_VERSION="$("$GHC_BIN" --numeric-version 2>/dev/null || true)"
fi

# GHC links against libgmp. Some hosts ship only the versioned runtime
# library (libgmp.so.10) without the unversioned linker name
# (libgmp.so), which breaks every GHC link step. When the linker name is
# missing, provide it in a scratch directory and pass -L to ghc.
GHC_LINK_OPTS=()
GHC_OUTDIR="$WORK/ghc-out"
mkdir -p "$GHC_OUTDIR"
if ! [ -e /usr/lib/x86_64-linux-gnu/libgmp.so ] \
   && ! [ -e /usr/lib/libgmp.so ]; then
  GMP_SO="$(ls /usr/lib/x86_64-linux-gnu/libgmp.so.* \
    /usr/lib/libgmp.so.* 2>/dev/null | head -1 || true)"
  if [ -n "$GMP_SO" ]; then
    mkdir -p "$WORK/gmplib"
    ln -sf "$GMP_SO" "$WORK/gmplib/libgmp.so"
    GHC_LINK_OPTS=(-L"$WORK/gmplib")
    echo "note: no unversioned libgmp.so on this host; using $WORK/gmplib/libgmp.so -> $GMP_SO for GHC links"
  fi
fi

# ---------------------------------------------------------------------------
# Reporting helpers
# ---------------------------------------------------------------------------

record_gate() {
  # record_gate GATE STATUS EXIT_CODE DETAIL
  printf '%s\t%s\t%s\t%s\n' "$1" "$2" "$3" "$4" >> "$SUMMARY_FILE"
  case "$2" in
    FAIL) ANY_FAIL=1 ;;
    BLOCKED) ANY_BLOCKED=1 ;;
  esac
}

gate_header() {
  # gate_header GATE TITLE
  echo ""
  echo "=== $1: $2 ==="
}

gate_command() {
  # gate_command COMMAND-STRING (for display only)
  echo "command: $1"
}

gate_result() {
  # gate_result GATE STATUS EXIT_CODE DETAIL...
  local gate="$1"; shift
  local status="$1"; shift
  local code="$1"; shift
  echo "result: $gate $status (exit $code) $*"
  record_gate "$gate" "$status" "$code" "$*"
}

# ---------------------------------------------------------------------------
# G00 — existing baseline
# ---------------------------------------------------------------------------
gate_g00() {
  gate_header G00 "Existing baseline (Lean DSL + Haskell package validation + broken kernels unchanged)"
  local lake_log="$WORK/g00-lake.log"
  local cabal_log="$WORK/g00-cabal.log"
  local status="PASS" detail="" lake_ec=0 cabal_ec=0

  gate_command "cd lean && lake build CWF"
  if [ -z "$LAKE_BIN" ]; then
    echo "lake not found: Lean build BLOCKED"
    status="BLOCKED"
    detail="lake=BLOCKED(no lake)"
  else
  (cd lean && "$LAKE_BIN" build CWF >"$lake_log" 2>&1) || lake_ec=$?
  local lake_warn
  lake_warn="$(grep -ciE 'warning|error' "$lake_log" || true)"
  echo "lake build CWF exit=$lake_ec warnings/errors=$lake_warn (last line: $(tail -1 "$lake_log"))"
  if [ "$lake_ec" -ne 0 ]; then status="FAIL"; fi
  detail="lake=$lake_ec"
  fi

  if [ -z "$CABAL_BIN" ]; then
    echo "cabal not found: Haskell package validation BLOCKED"
    status="BLOCKED"
    detail="$detail cabal=BLOCKED(no cabal)"
  else
    gate_command "cabal build --dry-run all"
    "$CABAL_BIN" build --dry-run all >"$cabal_log" 2>&1 || cabal_ec=$?
    echo "cabal build --dry-run all exit=$cabal_ec (last line: $(tail -1 "$cabal_log"))"
    if [ "$cabal_ec" -ne 0 ]; then status="FAIL"; fi
    detail="$detail cabal-dry-run=$cabal_ec"
  fi

  if [ -z "$GHC_BIN" ] || [ "$GHC_VERSION" != "9.4.7" ]; then
    echo "GHC 9.4.7 not found (got '${GHC_VERSION:-none}'): broken-kernel check BLOCKED"
    status="BLOCKED"
    detail="$detail broken-kernels=BLOCKED(no GHC 9.4.7)"
  else
    local broken_ok=0 broken_bad=0
    for f in src/ConformalWeyl/Conformal.hs \
             src/ConformalWeyl/ConformalTransport.hs \
             src/ConformalWeyl/StarProduct.hs \
             src/ConformalWeyl/WignerMoyal.hs \
             src/ConformalWeyl/Validation.hs; do
      local out ec first_err
      out="$("$GHC_BIN" -fno-code -package containers -package directory -package filepath -package process -outputdir "$GHC_OUTDIR" -isrc "$f" 2>&1)"; ec=$?
      first_err="$(echo "$out" | grep -m1 -E 'error' | head -c 120 || true)"
      echo "broken-kernel check: $f exit=$ec ${first_err:+:: $first_err}"
      if [ "$ec" -ne 0 ]; then broken_ok=$((broken_ok + 1)); else broken_bad=$((broken_bad + 1)); fi
    done
    echo "broken kernels still failing as expected: $broken_ok/5 (unexpectedly compiling: $broken_bad)"
    detail="$detail broken-kernels-failing=$broken_ok/5"
    if [ "$broken_bad" -gt 0 ]; then status="FAIL"; fi
  fi

  local code=0
  [ "$status" = "FAIL" ] && code=1
  [ "$status" = "BLOCKED" ] && code=2
  gate_result G00 "$status" "$code" "$detail"
}

# ---------------------------------------------------------------------------
# G01 — Scala compilation
# ---------------------------------------------------------------------------
gate_g01() {
  gate_header G01 "Scala compilation (sbt compile)"
  gate_command "cd scala && sbt compile"
  if [ -z "$SBT_BIN" ]; then
    gate_result G01 BLOCKED 2 "sbt not found"
    return
  fi
  if [ -z "$JAVA_BIN" ]; then
    gate_result G01 BLOCKED 2 "java not found"
    return
  fi
  local log="$WORK/g01-sbt-compile.log" ec=0
  (cd scala && "$SBT_BIN" compile >"$log" 2>&1) || ec=$?
  echo "sbt compile exit=$ec (last line: $(tail -1 "$log"))"
  if [ "$ec" -eq 0 ]; then
    gate_result G01 PASS 0 "sbt compile exit 0"
  else
    gate_result G01 FAIL 1 "sbt compile exit $ec; see $log"
  fi
}

# ---------------------------------------------------------------------------
# G02 — Scala geometric type checks
# ---------------------------------------------------------------------------
sbt_test_counts() {
  # sbt_test_counts LOGFILE -> "Total N, Failed F, Errors E, Passed P" or ""
  grep -oE 'Passed: Total [0-9]+, Failed [0-9]+, Errors [0-9]+, Passed [0-9]+' "$1" | tail -1
}

gate_g02() {
  gate_header G02 "Scala geometric type checks (sbt test)"
  gate_command "cd scala && sbt test"
  if [ -z "$SBT_BIN" ] || [ -z "$JAVA_BIN" ]; then
    gate_result G02 BLOCKED 2 "sbt/java not found"
    return
  fi
  local log="$WORK/g02-sbt-test.log" ec=0
  (cd scala && "$SBT_BIN" test >"$log" 2>&1) || ec=$?
  local counts
  counts="$(sbt_test_counts "$log")"
  echo "sbt test exit=$ec counts: ${counts:-<no summary line in log>}"
  if [ "$ec" -eq 0 ] && [ -n "$counts" ]; then
    gate_result G02 PASS 0 "$counts"
    G02_COUNTS="$counts"
  else
    gate_result G02 FAIL 1 "sbt test exit $ec counts=${counts:-none}; see $log"
  fi
}
G02_COUNTS=""

# ---------------------------------------------------------------------------
# G03 — Scala linear-resource verification
# ---------------------------------------------------------------------------
gate_g03() {
  gate_header G03 "Scala linear-resource verification (ResourceCheckerSuite)"
  gate_command "cd scala && sbt \"testOnly weyl.ResourceCheckerSuite\""
  if [ -z "$SBT_BIN" ] || [ -z "$JAVA_BIN" ]; then
    gate_result G03 BLOCKED 2 "sbt/java not found"
    return
  fi
  local log="$WORK/g03-sbt-testonly.log" ec=0
  (cd scala && "$SBT_BIN" "testOnly weyl.ResourceCheckerSuite" >"$log" 2>&1) || ec=$?
  local counts
  counts="$(sbt_test_counts "$log")"
  echo "sbt testOnly weyl.ResourceCheckerSuite exit=$ec counts: ${counts:-<no summary line in log>}"
  if [ "$ec" -eq 0 ] && [ -n "$counts" ]; then
    gate_result G03 PASS 0 "$counts"
  else
    gate_result G03 FAIL 1 "sbt testOnly exit $ec counts=${counts:-none}; see $log"
  fi
}

# ---------------------------------------------------------------------------
# G04 — Canonical IR round-trip (Scala -> JSON -> Haskell -> Scala)
# ---------------------------------------------------------------------------
gate_g04() {
  gate_header G04 "Canonical IR round-trip (Scala encode -> Haskell decode/validate/re-encode -> Scala decode)"
  echo "procedure: Emit.scala (Scala lowering+codec) writes 3 documents"
  echo "  (Rational, ComplexRational, Float) -> RoundTrip.hs (Haskell codec"
  echo "  decode + validator re-check + re-encode) -> Decode.scala (Scala"
  echo "  decode + re-encode); final Scala bytes must equal the originals."
  if [ -z "$SCALAC_BIN" ]; then
    gate_result G04 BLOCKED 2 "scalac not found (need the Scala 3 distribution to compile the round-trip drivers)"
    return
  fi
  if [ -z "$GHC_BIN" ] || [ "$GHC_VERSION" != "9.4.7" ]; then
    gate_result G04 BLOCKED 2 "GHC 9.4.7 not found (got '${GHC_VERSION:-none}')"
    return
  fi
  if [ -z "$SBT_BIN" ] || [ -z "$JAVA_BIN" ]; then
    gate_result G04 BLOCKED 2 "sbt/java not found"
    return
  fi
  local rt="$WORK/g04-roundtrip"
  mkdir -p "$rt/scala" "$rt/haskell" "$rt/back" "$rt/classes"
  local classes="scala/target/scala-3.3.4/classes"
  if [ ! -d "$classes" ]; then
    (cd scala && "$SBT_BIN" compile >"$WORK/g04-sbt-compile.log" 2>&1) || {
      gate_result G04 FAIL 1 "sbt compile failed; see $WORK/g04-sbt-compile.log"
      return
    }
  fi
  local scala3_lib scala_lib
  scala3_lib="$(find "$HOME/workspace/.tools/maven-local" "$HOME/.cache/coursier" \
    -name 'scala3-library_3-3.3.4.jar' 2>/dev/null | head -1 || true)"
  scala_lib="$(find "$HOME/workspace/.tools/maven-local" "$HOME/.cache/coursier" \
    -name 'scala-library-2.13*.jar' 2>/dev/null | head -1 || true)"
  if [ -z "$scala3_lib" ] || [ -z "$scala_lib" ]; then
    gate_result G04 BLOCKED 2 "scala3-library or scala-library jar not found (run sbt compile first)"
    return
  fi
  local cp="$rt/classes:$REPO_ROOT/$classes:$scala3_lib:$scala_lib"

  cat > "$rt/Emit.scala" <<'EOF_EMIT'
// Round-trip emitter (integration verification only, not part of the repo).
// Builds three canonical IR documents (Rational, ComplexRational, Float)
// with the Scala lowering/codec and writes their canonical JSON to a
// directory given as argv(0). Exits non-zero on any construction failure.

package weyl

import java.nio.file.{Files, Path}

@main def emitRoundTrip(outDir: String): Unit =
  val dir = Path.of(outDir)
  Files.createDirectories(dir)

  def rid(s: String): ResourceId =
    ResourceId.create(s) match
      case Right(id) => id
      case Left(err) => throw new IllegalStateException(s"bad resource id $s: $err")

  def emit(name: String, ir: Either[Vector[IRError], CanonicalIR]): Unit =
    ir match
      case Right(doc) =>
        val json = CanonicalCodec.encode(doc)
        Files.writeString(dir.resolve(name), json)
        println(s"EMIT OK $name ${json.length} bytes")
      case Left(errs) =>
        System.err.println(s"EMIT FAIL $name: $errs")
        sys.exit(1)

  emit("rational.json", CanonicalIR.create(
    domain = Domain.MetricTensor,
    manifoldDimension = 2,
    coefficientRepresentation = CoefficientRepresentation.Rational,
    formalDeformationOrder = 0,
    operation = "roundtrip-rational",
    resourceId = rid("weyl:metrictensor:2:roundtrip.0"),
    dependencies = Vector.empty,
    verificationStatus = VerificationStatus.Verified,
    terms = Vector(
      IRTerm(Vector(1, 1), Coefficient.RationalCoeff(Rational(2))),
      IRTerm(Vector(0, 0), Coefficient.RationalCoeff(Rational(2)))
    )
  ))

  emit("complex.json", CanonicalIR.create(
    domain = Domain.WeylFiber,
    manifoldDimension = 1,
    coefficientRepresentation = CoefficientRepresentation.ComplexRational,
    formalDeformationOrder = 1,
    operation = "roundtrip-complex",
    resourceId = rid("weyl:weylfiber:1:roundtrip.0"),
    dependencies = Vector(rid("weyl:weylfiber:1:roundtrip.1")),
    verificationStatus = VerificationStatus.Unverified,
    terms = Vector(
      IRTerm(Vector(1, 1), Coefficient.ComplexRationalCoeff(ComplexRational.One)),
      IRTerm(Vector(0, 0), Coefficient.ComplexRationalCoeff(ComplexRational(Rational(1, 2), Rational.Zero)))
    )
  ))

  emit("float.json", CanonicalIR.create(
    domain = Domain.MetricTensor,
    manifoldDimension = 2,
    coefficientRepresentation = CoefficientRepresentation.Float,
    formalDeformationOrder = 0,
    operation = "roundtrip-float",
    resourceId = rid("weyl:metrictensor:2:roundtrip.0"),
    dependencies = Vector.empty,
    verificationStatus = VerificationStatus.Unverified,
    terms = Vector(
      IRTerm(Vector(1, 1), Coefficient.FloatCoeff(1.0)),
      IRTerm(Vector(0, 0), Coefficient.FloatCoeff(1.5))
    )
  ))
EOF_EMIT

  cat > "$rt/Decode.scala" <<'EOF_DECODE'
// Round-trip decoder (integration verification only, not part of the repo).
// Reads a canonical IR JSON file (argv 0), decodes it with the Scala codec,
// re-encodes it, and writes the result to argv 1. Exits non-zero on any
// decode failure.

package weyl

import java.nio.file.{Files, Path}

@main def decodeRoundTrip(inFile: String, outFile: String): Unit =
  val json = Files.readString(Path.of(inFile))
  CanonicalCodec.decode(json) match
    case Right(doc) =>
      Files.writeString(Path.of(outFile), CanonicalCodec.encode(doc))
      println(s"DECODE OK $inFile -> $outFile")
    case Left(err) =>
      System.err.println(s"DECODE FAIL $inFile: $err")
      sys.exit(1)
EOF_DECODE

  cat > "$rt/RoundTrip.hs" <<'EOF_RT'
-- Round-trip consumer (integration verification only, not part of the repo).
-- Reads a canonical IR JSON file (argv 0), decodes it with the Haskell
-- interchange codec, re-validates it with the validator (never blindly
-- trusting the producer), re-encodes it, and writes the result to argv 1.
-- Exits non-zero on any decode failure, validation failure, or encode
-- failure.

module Main (main) where

import System.Environment (getArgs)
import System.Exit (die)
import ConformalWeyl.Interchange.Codec
  ( decodeDocument, encodeDocument )
import ConformalWeyl.Interchange.Validator
  ( validateDocument, validationValid, validationIssues )

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inFile, outFile] -> do
      input <- readFile inFile
      case decodeDocument input of
        Left err -> die ("HS DECODE FAIL " ++ inFile ++ ": " ++ show err)
        Right doc -> do
          let result = validateDocument doc
          if not (validationValid result)
            then die ("HS VALIDATE FAIL " ++ inFile ++ ": " ++ show (validationIssues result))
            else case encodeDocument doc of
              Left err -> die ("HS ENCODE FAIL " ++ inFile ++ ": " ++ show err)
              Right out -> do
                writeFile outFile out
                putStrLn ("HS OK " ++ inFile ++ " -> " ++ outFile)
    _ -> die "usage: roundtrip <input.json> <output.json>"
EOF_RT

  gate_command "scalac -classpath <sbt classes>:<scala3-library>:<scala-library> -d $rt/classes $rt/Emit.scala $rt/Decode.scala"
  "$SCALAC_BIN" -classpath "$REPO_ROOT/$classes:$scala3_lib:$scala_lib" \
    -d "$rt/classes" "$rt/Emit.scala" "$rt/Decode.scala" >"$WORK/g04-scalac.log" 2>&1
  local ec=$?
  echo "scalac (round-trip drivers) exit=$ec"
  if [ "$ec" -ne 0 ]; then
    gate_result G04 FAIL 1 "scalac exit $ec; see $WORK/g04-scalac.log"
    return
  fi
  gate_command "java -cp <drivers>:<sbt classes>:<scala libs> weyl.emitRoundTrip $rt/scala"
  "$JAVA_BIN" -cp "$cp" weyl.emitRoundTrip "$rt/scala" >"$WORK/g04-emit.log" 2>&1
  ec=$?
  echo "Scala emit exit=$ec"; cat "$WORK/g04-emit.log"
  if [ "$ec" -ne 0 ]; then
    gate_result G04 FAIL 1 "Scala emit exit $ec; see $WORK/g04-emit.log"
    return
  fi
  gate_command "ghc -isrc <GHC_LINK_OPTS> $rt/RoundTrip.hs -o $rt/roundtrip"
  "$GHC_BIN" -isrc -package containers -package directory -package filepath -package process -outputdir "$GHC_OUTDIR" "${GHC_LINK_OPTS[@]}" "$rt/RoundTrip.hs" \
    -o "$rt/roundtrip" >"$WORK/g04-ghc.log" 2>&1
  ec=$?
  echo "ghc (round-trip consumer) exit=$ec"
  if [ "$ec" -ne 0 ]; then
    gate_result G04 FAIL 1 "ghc exit $ec; see $WORK/g04-ghc.log"
    return
  fi
  local doc ok=1 detail=""
  for doc in rational complex float; do
    gate_command "$rt/roundtrip $rt/scala/$doc.json $rt/haskell/$doc.json"
    "$rt/roundtrip" "$rt/scala/$doc.json" "$rt/haskell/$doc.json" >"$WORK/g04-hs-$doc.log" 2>&1
    ec=$?
    echo "Haskell decode/validate/re-encode $doc exit=$ec $(cat "$WORK/g04-hs-$doc.log")"
    if [ "$ec" -ne 0 ]; then ok=0; detail="$detail $doc:hs-exit-$ec"; continue; fi
    gate_command "java -cp ... weyl.decodeRoundTrip $rt/haskell/$doc.json $rt/back/$doc.json"
    "$JAVA_BIN" -cp "$cp" weyl.decodeRoundTrip "$rt/haskell/$doc.json" "$rt/back/$doc.json" >"$WORK/g04-back-$doc.log" 2>&1
    ec=$?
    echo "Scala decode-back $doc exit=$ec $(cat "$WORK/g04-back-$doc.log")"
    if [ "$ec" -ne 0 ]; then ok=0; detail="$detail $doc:scala-back-exit-$ec"; continue; fi
    if cmp -s "$rt/scala/$doc.json" "$rt/back/$doc.json"; then
      echo "$doc: full loop BYTE-IDENTICAL (Scala -> Haskell -> Scala)"
      detail="$detail $doc:byte-identical"
    else
      echo "$doc: full loop DIFFERS"
      diff "$rt/scala/$doc.json" "$rt/back/$doc.json" | head -5 || true
      ok=0; detail="$detail $doc:differs"
    fi
    if cmp -s "$rt/scala/$doc.json" "$rt/haskell/$doc.json"; then
      echo "$doc: intermediate Haskell encoding byte-identical"
    else
      echo "$doc: intermediate Haskell encoding differs (spelling only; see docs/INTEROPERABILITY.md)"
      detail="$detail $doc:hs-spelling-differs"
    fi
  done
  if [ "$ok" -eq 1 ]; then
    gate_result G04 PASS 0 "3/3 documents byte-identical on the full loop;$detail"
  else
    gate_result G04 FAIL 1 "round-trip failed;$detail"
  fi
}

# ---------------------------------------------------------------------------
# G05 — Haskell compilation of the new modules
# ---------------------------------------------------------------------------
gate_g05() {
  gate_header G05 "Haskell compilation (ghc -fno-code -Wall on the new modules; cabal dry-run)"
  if [ -z "$GHC_BIN" ] || [ "$GHC_VERSION" != "9.4.7" ]; then
    gate_result G05 BLOCKED 2 "GHC 9.4.7 not found (got '${GHC_VERSION:-none}')"
    return
  fi
  local ok=1 compiled=0 warned=0
  for f in src/ConformalWeyl/Linear/*.hs \
           src/ConformalWeyl/Refined/*.hs \
           src/ConformalWeyl/Interchange/*.hs; do
    local out ec w
    out="$("$GHC_BIN" -fno-code -Wall -package containers -package directory -package filepath -package process -outputdir "$GHC_OUTDIR" -isrc "$f" 2>&1)"; ec=$?
    w="$(echo "$out" | grep -ci 'warning' || true)"
    echo "ghc -fno-code -Wall -isrc $f exit=$ec warnings=$w"
    # Print the compiler diagnostics when the module fails or warns:
    # without them a CI failure is undebuggable (the output was
    # previously captured and discarded).
    if [ "$ec" -ne 0 ] || [ "$w" -ne 0 ]; then
      echo "--- ghc diagnostics for $f (exit=$ec, warnings=$w) ---"
      echo "$out" | head -60
      echo "--- end diagnostics for $f ---"
    fi
    compiled=$((compiled + 1))
    warned=$((warned + w))
    [ "$ec" -ne 0 ] && ok=0
  done
  echo "modules compiled: $compiled, total warnings: $warned"
  if [ "$warned" -ne 0 ]; then ok=0; fi
  local cabal_ec=0
  if [ -z "$CABAL_BIN" ]; then
    echo "cabal not found: cabal dry-run BLOCKED"
    gate_result G05 BLOCKED 2 "cabal not found (ghc part: $compiled modules, $warned warnings)"
    return
  fi
  gate_command "cabal build --dry-run all"
  "$CABAL_BIN" build --dry-run all >"$WORK/g05-cabal.log" 2>&1 || cabal_ec=$?
  echo "cabal build --dry-run all exit=$cabal_ec"
  [ "$cabal_ec" -ne 0 ] && ok=0
  if [ "$ok" -eq 1 ]; then
    gate_result G05 PASS 0 "$compiled/12 modules exit 0, 0 warnings; cabal dry-run exit 0"
  else
    gate_result G05 FAIL 1 "$compiled modules, $warned warnings, cabal dry-run exit $cabal_ec"
  fi
}

# ---------------------------------------------------------------------------
# G06 — GHC linearity checks
# ---------------------------------------------------------------------------
G06_MISUSE_EXIT=""
gate_g06() {
  gate_header G06 "GHC linearity checks (%1 -> count + linear-misuse rejection)"
  if [ -z "$GHC_BIN" ] || [ "$GHC_VERSION" != "9.4.7" ]; then
    gate_result G06 BLOCKED 2 "GHC 9.4.7 not found (got '${GHC_VERSION:-none}')"
    return
  fi
  # The count is matching LINES (the brief's method): five signatures
  # carry two '%1 ->' arrows on one line, so raw occurrences are 49/47
  # while matching lines are 44/42.
  local total code
  total="$(grep -rh '%1 ->' src/ConformalWeyl/Linear/ | wc -l)"
  code="$(grep -rh '%1 ->' src/ConformalWeyl/Linear/ \
    | grep -v '^[[:space:]]*--' | wc -l)"
  echo "linear-arrow lines in src/ConformalWeyl/Linear/: total=$total (expected 44), in code=$code (expected 42)"
  local ok=1
  [ "$total" -ne 44 ] && ok=0
  [ "$code" -ne 42 ] && ok=0

  cat > "$WORK/g06-LinearMisuse.hs" <<'EOF_MISUSE'
{-# LANGUAGE LinearTypes #-}
module LinearMisuse where

-- A linear-bound value used twice: GHC must reject this module.
useTwice :: a %1 -> (a, a)
useTwice x = (x, x)
EOF_MISUSE
  gate_command "ghc -fno-code $WORK/g06-LinearMisuse.hs (expect rejection, exit non-zero)"
  local out ec
  out="$("$GHC_BIN" -fno-code "$WORK/g06-LinearMisuse.hs" 2>&1)"; ec=$?
  G06_MISUSE_EXIT="$ec"
  echo "linear-misuse test exit=$ec"
  echo "$out" | grep -m2 -iE 'multiplicit|linear|used|consum' | head -c 300 || true
  echo ""
  if [ "$ec" -eq 0 ]; then
    echo "FAIL: GHC accepted a linear value used twice"
    ok=0
  fi
  if [ "$ok" -eq 1 ]; then
    gate_result G06 PASS 0 "%1 -> lines total=44 code=42; linear misuse rejected exit=$ec"
  else
    gate_result G06 FAIL 1 "%1 -> lines total=$total code=$code; linear misuse exit=$ec"
  fi
}

# ---------------------------------------------------------------------------
# G07 — Liquid Haskell refinement verification
# ---------------------------------------------------------------------------
LH_TOTAL=0
gate_g07() {
  gate_header G07 "Liquid Haskell refinement verification (plugin, --ple)"
  if [ -z "$GHC_BIN" ] || [ "$GHC_VERSION" != "9.4.7" ]; then
    gate_result G07 BLOCKED 2 "GHC 9.4.7 not found (got '${GHC_VERSION:-none}')"
    return
  fi
  # If the store db was not found, do NOT block here: the `cabal install
  # --lib` step also writes a GHC environment file that lists
  # liquidhaskell, so GHC can load the plugin without -package-db.
  # If the plugin cannot be loaded that way either, the run below
  # reports BLOCKED via the 'cannot satisfy -package liquidhaskell'
  # check. This covers the runner, where the store db is not under
  # ~/.cabal/store even though the install step succeeded.
  local -a LH_DB_ARGS=()
  if [ -n "$LH_PKGDB" ]; then
    LH_DB_ARGS=(-package-db "$LH_PKGDB")
  else
    echo "cabal store db not found; relying on the GHC environment file for liquidhaskell"
    echo "cabal store contents ($HOME/.cabal/store):"
    ls "$HOME/.cabal/store" 2>&1 || echo "(no $HOME/.cabal/store directory)"
  fi
  # No ghc-pkg broken-package precheck here on purpose: the store can
  # hold stale broken registrations of liquidhaskell alongside a usable
  # one (the solver rebuilt it under a new hash), and GHC resolves to
  # the usable one. The ground truth is the plugin run below: if the
  # plugin cannot be loaded, the loop reports BLOCKED.
  local ok=1 total=0 detail=""
  for mod in Dimension Tensor Polynomial Filtration Termination; do
    local f="src/ConformalWeyl/Refined/$mod.hs"
    local log="$WORK/g07-lh-$mod.log"
    # Remove the previous run's result artifact first: a stale .err
    # must never produce a false SAFE. Clear every location the plugin
    # could have written to.
    local errfile="src/ConformalWeyl/Refined/.liquid/$mod.hs.err"
    rm -f "$errfile" "$GHC_OUTDIR/.liquid/$mod.hs.err" "./.liquid/$mod.hs.err"
    gate_command "ghc -fno-code -package-db \$HOME/.cabal/store/ghc-9.4.7/package.db -package liquidhaskell -fplugin=LiquidHaskell -fplugin-opt=LiquidHaskell:--ple -isrc $f"
    # The invocation matches the standalone liquid-haskell CI job exactly
    # (no -outputdir): -fno-code produces no object files, so -outputdir
    # serves no purpose here, and the plugin's .liquid result location
    # must agree with the job that passes on the runner.
    "$GHC_BIN" -fno-code "${LH_DB_ARGS[@]}" -package liquidhaskell \
      -fplugin=LiquidHaskell -fplugin-opt=LiquidHaskell:--ple \
      -isrc "$f" >"$log" 2>&1
    local ec=$?
    if [ "$ec" -ne 0 ] && grep -q 'cannot satisfy -package liquidhaskell' "$log"; then
      echo "Liquid Haskell plugin cannot be loaded: $(grep -m1 'cannot satisfy' "$log")"
      gate_result G07 BLOCKED 2 "liquidhaskell package is unusable (see $log); rebuild it with cabal install --lib liquidhaskell-0.9.4.7.0"
      return
    fi
    # The plugin writes its result JSON next to the source, at
    # src/ConformalWeyl/Refined/.liquid/<Mod>.hs.err. If it is not there,
    # look where an -outputdir build would have put it, and in the
    # working-directory .liquid, before concluding the run produced
    # nothing. The gate still requires tag Safe and the exact total.
    local errfile="src/ConformalWeyl/Refined/.liquid/$mod.hs.err"
    for _cand in "$errfile" "$GHC_OUTDIR/.liquid/$mod.hs.err" "./.liquid/$mod.hs.err"; do
      if [ -f "$_cand" ]; then errfile="$_cand"; break; fi
    done
    unset _cand
    local tag="" nchck=""
    if [ -f "$errfile" ]; then
      tag="$(grep -ao '"tag":"[A-Za-z]*"' "$errfile" | head -1 | sed 's/.*:"//;s/"//')"
      nchck="$(grep -ao '"numChck":[0-9]*' "$errfile" | head -1 | sed 's/.*://')"
    fi
    local stdout_safe="no"
    grep -qi 'LIQUID: SAFE' "$log" && stdout_safe="yes"
    echo "$mod: ghc exit=$ec stdout-SAFE=$stdout_safe result-tag=${tag:-<none>} constraints(numChck)=${nchck:-<none>}"
    if [ "$ec" -ne 0 ] || [ "$tag" != "Safe" ] || [ -z "$nchck" ]; then
      ok=0
    else
      total=$((total + nchck))
    fi
    detail="$detail $mod=$nchck"
  done
  LH_TOTAL="$total"
  echo "total constraints (numChck): $total (expected 1088)"
  if [ "$ok" -eq 1 ] && [ "$total" -eq 1088 ]; then
    gate_result G07 PASS 0 "5/5 modules SAFE, total constraints 1088;$detail"
  elif [ "$ok" -eq 1 ]; then
    gate_result G07 FAIL 1 "5/5 modules SAFE but total constraints $total != 1088;$detail"
  else
    gate_result G07 FAIL 1 "Liquid Haskell verification failed;$detail total=$total"
  fi
}

# ---------------------------------------------------------------------------
# G08 — Fedosov termination verification (Lean theorems + linear module)
# ---------------------------------------------------------------------------
gate_g08() {
  gate_header G08 "Fedosov termination verification (Lean theorems + linear module)"
  local ok=1 detail=""
  for thm in budget_decreases recursion_terminates boundedRecursion_reaches_target; do
    if grep -q "$thm" lean/CWF/Filtration.lean; then
      echo "theorem present: $thm (lean/CWF/Filtration.lean)"
      detail="$detail $thm=present"
    else
      echo "theorem MISSING: $thm"
      detail="$detail $thm=MISSING"
      ok=0
    fi
  done
  if [ -z "$LAKE_BIN" ]; then
    gate_result G08 BLOCKED 2 "lake not found"
    return
  fi
  gate_command "cd lean && lake build CWF"
  local log="$WORK/g08-lake.log" ec=0
  (cd lean && "$LAKE_BIN" build CWF >"$log" 2>&1) || ec=$?
  echo "lake build CWF exit=$ec (proves the termination theorems above)"
  detail="$detail lake=$ec"
  [ "$ec" -ne 0 ] && ok=0
  if [ "$ok" -eq 1 ]; then
    gate_result G08 PASS 0 "$detail"
  else
    gate_result G08 FAIL 1 "$detail"
  fi
}

# ---------------------------------------------------------------------------
# G09 — Lean theorem verification (clean build + no sorry/admit)
# ---------------------------------------------------------------------------
G09_SORRY_EXIT=""
gate_g09() {
  gate_header G09 "Lean theorem verification (clean lake build CWF + no sorry/admit)"
  if [ -z "$LAKE_BIN" ]; then
    gate_result G09 BLOCKED 2 "lake not found"
    return
  fi
  gate_command "rm -rf lean/.lake && ELAN_TOOLCHAIN=leanprover/lean4:v4.19.0 lake build CWF"
  local log="$WORK/g09-lake.log" ec=0
  rm -rf lean/.lake
  (cd lean && "$LAKE_BIN" build CWF >"$log" 2>&1) || ec=$?
  local warn err
  warn="$(grep -ci 'warning' "$log" || true)"
  err="$(grep -ci 'error' "$log" || true)"
  echo "clean lake build CWF exit=$ec warnings=$warn errors=$err (last line: $(tail -1 "$log"))"
  local ok=1
  [ "$ec" -ne 0 ] && ok=0
  [ "$warn" -ne 0 ] && ok=0
  [ "$err" -ne 0 ] && ok=0

  gate_command "grep -rn 'sorry|admit' lean/CWF/ (grep exit 1 = no matches = pass)"
  local sorry_out sorry_ec
  sorry_out="$(grep -rnE 'sorry|admit' lean/CWF/ 2>&1 || true)"
  # grep exit code must be captured directly, not through a pipe
  grep -rnE 'sorry|admit' lean/CWF/ >/dev/null 2>&1; sorry_ec=$?
  G09_SORRY_EXIT="$sorry_ec"
  echo "no-sorry grep exit=$sorry_ec (1 = no matches = pass)${sorry_out:+ matches: $sorry_out}"
  [ "$sorry_ec" -ne 1 ] && ok=0

  if [ "$ok" -eq 1 ]; then
    gate_result G09 PASS 0 "clean lake build exit 0, 0 warnings/errors; no sorry/admit (grep exit 1)"
  else
    gate_result G09 FAIL 1 "lake exit $ec warnings=$warn errors=$err; no-sorry grep exit $sorry_ec"
  fi
}

# ---------------------------------------------------------------------------
# G10 — Alloy bounded model checking
# ---------------------------------------------------------------------------
G10_DETECT_SAT=0
G10_NEW_OK=0
gate_g10() {
  gate_header G10 "Alloy bounded model checking (alloy/weyl_resource.als, scope 5 Resource / 4 Transform / 3 Domain)"
  if [ -z "$JAVA_BIN" ]; then
    gate_result G10 BLOCKED 2 "java not found"
    return
  fi
  if [ -z "$ALLOY_JAR" ]; then
    gate_result G10 BLOCKED 2 "Alloy jar not found (looked in \$HOME/workspace/.tools/alloy/, \$HOME/.cache/alloy/, \$HOME/.local/share/alloy/; set ALLOY_JAR to override)"
    return
  fi
  local ok=1 detail="" detect_sat=0 new_ok=0
  run_alloy() {
    # run_alloy COMMAND EXPECTED-RESULT FILE
    local cmd="$1" expected="$2" file="$3"
    local outdir="$WORK/g10-alloy/$cmd" log="$WORK/g10-$cmd.log"
    mkdir -p "$outdir"
    gate_command "java -jar $ALLOY_JAR exec -c $cmd -o $outdir -f -t text $file"
    java -jar "$ALLOY_JAR" exec -c "$cmd" -o "$outdir" -f -t text "$file" >"$log" 2>&1
    local ec=$?
    local verdict
    verdict="$(grep -oE 'SAT|UNSAT' "$log" | tail -1 || true)"
    echo "alloy $cmd: exit=$ec verdict=${verdict:-<none>} (expected $expected)"
    if [ "$ec" -ne 0 ] || [ "$verdict" != "$expected" ]; then
      ok=0
      detail="$detail $cmd:exit-$ec/$verdict!=$expected"
    else
      new_ok=$((new_ok + 1))
      detail="$detail $cmd=$verdict"
    fi
    if [ "$cmd" = "DetectMultipleConsumers" ] || [ "$cmd" = "DetectOrphan" ] || [ "$cmd" = "DetectBadDomain" ]; then
      [ "$verdict" = "SAT" ] && detect_sat=$((detect_sat + 1))
    fi
  }
  for cmd in ValidLifecycleWitness ValidChainWitness FullLifecycleWitness; do
    run_alloy "$cmd" SAT alloy/weyl_resource.als
  done
  for cmd in NoMultipleConsumers NoInvalidTerminal NoOrphans \
             DependencyEdgesSound DomainTransitionsMatch ProducerPrecedesConsumer; do
    run_alloy "$cmd" UNSAT alloy/weyl_resource.als
  done
  for cmd in DetectMultipleConsumers DetectOrphan DetectBadDomain; do
    run_alloy "$cmd" SAT alloy/weyl_resource.als
  done
  G10_DETECT_SAT="$detect_sat"
  G10_NEW_OK="$new_ok"
  echo "new model: $new_ok/12 commands as expected; Detect checks SAT as expected: $detect_sat/3"

  # Pre-existing model: reported honestly, never hidden, never a pass.
  gate_command "java -jar $ALLOY_JAR exec -c ValidLifecycleWitness -o $WORK/g10-alloy/e8 -f -t text alloy/weyl_e8_functor.als"
  local e8_log="$WORK/g10-e8.log" e8_ec=0
  mkdir -p "$WORK/g10-alloy/e8"
  java -jar "$ALLOY_JAR" exec -c ValidLifecycleWitness -o "$WORK/g10-alloy/e8" -f -t text \
    alloy/weyl_e8_functor.als >"$e8_log" 2>&1 || e8_ec=$?
  echo "existing model weyl_e8_functor.als: exit=$e8_ec $(grep -m1 -E 'syntax_error|error' "$e8_log" | head -c 160 || true)"
  if [ "$e8_ec" -eq 0 ]; then
    echo "UNEXPECTED: the pre-existing model parsed; the known defect is gone (re-check)"
  else
    echo "pre-existing defect confirmed: weyl_e8_functor.als does NOT parse under the Alloy 6 jar (exit $e8_ec); reported as BLOCKED/unparseable, not as a pass"
  fi
  detail="$detail e8=BLOCKED(unparseable,exit-$e8_ec)"

  if [ "$ok" -eq 1 ]; then
    gate_result G10 PASS 0 "new model 12/12 as expected (3 run SAT, 6 guarded UNSAT, 3 Detect SAT);$detail"
  else
    gate_result G10 FAIL 1 "new model failures;$detail"
  fi
}

# ---------------------------------------------------------------------------
# G11 — Cross-language differential tests
# ---------------------------------------------------------------------------
G11_DIFF=""
G11_NEG=""
gate_g11() {
  gate_header G11 "Cross-language differential tests"
  if [ -z "$GHC_BIN" ] || [ "$GHC_VERSION" != "9.4.7" ]; then
    gate_result G11 BLOCKED 2 "GHC 9.4.7 not found (got '${GHC_VERSION:-none}')"
    return
  fi
  local ok=1
  gate_command "ghc -isrc <GHC_LINK_OPTS> test/differential/Differential.hs -o $WORK/differential && $WORK/differential"
  "$GHC_BIN" -isrc -package containers -package directory -package filepath -package process -outputdir "$GHC_OUTDIR" "${GHC_LINK_OPTS[@]}" test/differential/Differential.hs \
    -o "$WORK/differential" >"$WORK/g11-diff-build.log" 2>&1
  local ec=$?
  echo "differential build exit=$ec"
  if [ "$ec" -ne 0 ]; then
    echo "--- differential build log ($WORK/g11-diff-build.log) ---"
    cat "$WORK/g11-diff-build.log"
    echo "--- end differential build log ---"
    gate_result G11 FAIL 1 "differential build exit $ec; see $WORK/g11-diff-build.log"
    return
  fi
  local diff_out diff_ec
  diff_out="$("$WORK/differential" 2>&1)"; diff_ec=$?
  local diff_line
  diff_line="$(echo "$diff_out" | grep -E '^differential: ' | tail -1)"
  echo "differential run exit=$diff_ec ${diff_line:-<no summary line>}"
  G11_DIFF="$diff_line"
  [ "$diff_ec" -ne 0 ] && ok=0

  gate_command "ghc -isrc <GHC_LINK_OPTS> test/negative/Negative.hs -o $WORK/negative && $WORK/negative"
  "$GHC_BIN" -isrc -package containers -package directory -package filepath -package process -outputdir "$GHC_OUTDIR" "${GHC_LINK_OPTS[@]}" test/negative/Negative.hs \
    -o "$WORK/negative" >"$WORK/g11-neg-build.log" 2>&1
  ec=$?
  echo "negative build exit=$ec"
  if [ "$ec" -ne 0 ]; then
    echo "--- negative build log ($WORK/g11-neg-build.log) ---"
    cat "$WORK/g11-neg-build.log"
    echo "--- end negative build log ---"
    gate_result G11 FAIL 1 "negative build exit $ec; see $WORK/g11-neg-build.log"
    return
  fi
  local neg_out neg_ec
  neg_out="$("$WORK/negative" 2>&1)"; neg_ec=$?
  local neg_line
  neg_line="$(echo "$neg_out" | grep -E '^negative: passed=' | tail -1)"
  echo "negative run exit=$neg_ec ${neg_line:-<no summary line>}"
  G11_NEG="$neg_line"
  [ "$neg_ec" -ne 0 ] && ok=0

  echo "Scala side of the differential evidence (from G02): ${G02_COUNTS:-<G02 did not run>}"
  if [ "$ok" -eq 1 ]; then
    gate_result G11 PASS 0 "$diff_line; $neg_line; scala: $G02_COUNTS"
  else
    gate_result G11 FAIL 1 "$diff_line; $neg_line"
  fi
}

# ---------------------------------------------------------------------------
# G12 — Numerical regression tests (Scala reimplementation of the R scripts)
# ---------------------------------------------------------------------------
gate_g12() {
  gate_header G12 "Numerical regression tests (Scala: FedosovGridSuite + WeylMatrixSuite)"
  # G12 runs the Scala reimplementation of r/fedosov_full.R and
  # r/weyl_representation.R (scala/src/main/scala/weyl/FedosovGrid.scala
  # and WeylMatrix.scala, exercised by FedosovGridSuite and
  # WeylMatrixSuite). r/ is retained as reference only; there is no R
  # dependency anywhere in this gate and no fallback to R.
  gate_command "cd scala && sbt \"testOnly weyl.FedosovGridSuite weyl.WeylMatrixSuite\""
  if [ -z "$SBT_BIN" ] || [ -z "$JAVA_BIN" ]; then
    gate_result G12 BLOCKED 2 "sbt/java not found; G12 has no R fallback"
    return
  fi
  local log="$WORK/g12-sbt-testonly.log" ec=0
  (cd scala && "$SBT_BIN" "testOnly weyl.FedosovGridSuite weyl.WeylMatrixSuite" >"$log" 2>&1) || ec=$?
  local counts
  counts="$(sbt_test_counts "$log")"
  echo "sbt testOnly weyl.FedosovGridSuite weyl.WeylMatrixSuite exit=$ec counts: ${counts:-<no summary line in log>}"
  if [ "$ec" -eq 0 ] && [ -n "$counts" ]; then
    case "$counts" in
      *"Failed 0, Errors 0"*)
        gate_result G12 PASS 0 "$counts"
        ;;
      *)
        gate_result G12 FAIL 1 "sbt exit 0 but counts show failures/errors: $counts; see $log"
        ;;
    esac
  else
    gate_result G12 FAIL 1 "sbt testOnly exit $ec counts=${counts:-none}; see $log"
  fi
}

# ---------------------------------------------------------------------------
# G13 — Negative verification tests (aggregate)
# ---------------------------------------------------------------------------
gate_g13() {
  gate_header G13 "Negative verification tests (aggregate of G06/G09/G10/G11)"
  local ok=1 detail=""
  echo "negative-test counts (G11): ${G11_NEG:-<G11 did not run>}"
  case "$G11_NEG" in
    *failed=0*) detail="$detail negative-failed=0" ;;
    *) ok=0; detail="$detail negative-FAILED-OR-MISSING" ;;
  esac
  echo "GHC linear-misuse rejection (G06): exit=${G06_MISUSE_EXIT:-<G06 did not run>} (non-zero required)"
  if [ -n "$G06_MISUSE_EXIT" ] && [ "$G06_MISUSE_EXIT" -ne 0 ]; then
    detail="$detail linear-misuse-rejected=$G06_MISUSE_EXIT"
  else
    ok=0; detail="$detail linear-misuse-NOT-rejected"
  fi
  echo "Alloy Detect checks SAT as expected (G10): $G10_DETECT_SAT/3"
  if [ "$G10_DETECT_SAT" -eq 3 ]; then
    detail="$detail alloy-detect=3/3-SAT"
  else
    ok=0; detail="$detail alloy-detect=$G10_DETECT_SAT/3"
  fi
  echo "Lean no-sorry check (G09): grep exit=${G09_SORRY_EXIT:-<G09 did not run>} (1 = no matches = pass)"
  if [ "$G09_SORRY_EXIT" = "1" ]; then
    detail="$detail lean-no-sorry=pass"
  else
    ok=0; detail="$detail lean-no-sorry=FAIL"
  fi
  if [ "$ok" -eq 1 ]; then
    gate_result G13 PASS 0 "$detail"
  else
    gate_result G13 FAIL 1 "$detail"
  fi
}

# ---------------------------------------------------------------------------
# G14 — Reproducibility and source-integrity checks
# ---------------------------------------------------------------------------
gate_g14() {
  gate_header G14 "Reproducibility and source-integrity checks"
  local ok=1 detail=""

  # AGPL headers on every new source/doc file. JSON fixtures are exempt:
  # JSON has no comment syntax, so a header cannot be carried in the file;
  # their README (test/fixtures/README.md) carries the header. Generated
  # artifacts (.liquid/, *.hi, *.o, target/, .lake/, dist-newstyle/) are
  # exempt: they are not source files.
  gate_command "grep -L 'Copyright (C) 2026 AHMAD ALI PARR' <new source/doc files>"
  local missing="" checked=0
  local f
  while IFS= read -r f; do
    checked=$((checked + 1))
    if ! grep -q "Copyright (C) 2026 AHMAD ALI PARR" "$f"; then
      missing="$missing $f"
    fi
  done <<'EOF_NEW_FILES'
scala/src/main/scala/weyl/CanonicalCodec.scala
scala/src/main/scala/weyl/Geometry.scala
scala/src/main/scala/weyl/LinearResource.scala
scala/src/main/scala/weyl/Lowering.scala
scala/src/main/scala/weyl/ResourceChecker.scala
scala/src/main/scala/weyl/Tensor.scala
scala/src/main/scala/weyl/Transform.scala
scala/src/main/scala/weyl/WeylIR.scala
scala/src/main/scala/weyl/FedosovGrid.scala
scala/src/main/scala/weyl/WeylMatrix.scala
scala/src/test/scala/weyl/CanonicalCodecSuite.scala
scala/src/test/scala/weyl/Fixtures.scala
scala/src/test/scala/weyl/GeometrySuite.scala
scala/src/test/scala/weyl/LoweringSuite.scala
scala/src/test/scala/weyl/ResourceCheckerSuite.scala
scala/src/test/scala/weyl/TensorSuite.scala
scala/src/test/scala/weyl/TransformSuite.scala
scala/src/test/scala/weyl/FedosovGridSuite.scala
scala/src/test/scala/weyl/WeylMatrixSuite.scala
scala/src/test/scala/weyl/testing/WeylFramework.scala
scala/src/test/scala/weyl/testing/WeylSuite.scala
src/ConformalWeyl/Linear/Fedosov.hs
src/ConformalWeyl/Linear/Ownership.hs
src/ConformalWeyl/Linear/State.hs
src/ConformalWeyl/Linear/Weyl.hs
src/ConformalWeyl/Refined/Dimension.hs
src/ConformalWeyl/Refined/Filtration.hs
src/ConformalWeyl/Refined/Polynomial.hs
src/ConformalWeyl/Refined/Tensor.hs
src/ConformalWeyl/Refined/Termination.hs
src/ConformalWeyl/Interchange/Codec.hs
src/ConformalWeyl/Interchange/Schema.hs
src/ConformalWeyl/Interchange/Validator.hs
test/differential/Differential.hs
test/negative/Negative.hs
test/fixtures/README.md
lean/CWF/Transform.lean
lean/CWF/Linear.lean
lean/CWF/Filtration.lean
lean/CWF/IR.lean
alloy/weyl_resource.als
docs/LINEAR_SEMANTICS.md
docs/REFINEMENT_INVARIANTS.md
docs/INTEROPERABILITY.md
docs/NUMERICAL_REGRESSION.md
verify.sh
EOF_NEW_FILES
  if [ -n "$missing" ]; then
    echo "AGPL header MISSING in:$missing"
    ok=0
    detail="$detail headers-missing:$missing"
  else
    echo "AGPL header present in all $checked checked new source/doc files"
    detail="$detail headers=$checked/$checked"
  fi

  gate_command "find . -name '*.py' -not -path './.git/*' (must be zero)"
  local py_count
  py_count="$(find . -name '*.py' -not -path './.git/*' 2>/dev/null | wc -l)"
  echo ".py files in repo: $py_count"
  if [ "$py_count" -ne 0 ]; then
    find . -name '*.py' -not -path './.git/*' 2>/dev/null | head
    ok=0
  fi
  detail="$detail py-files=$py_count"

  gate_command "grep -rniE word-boundary TODO|FIXME|XXX|HACK|placeholder in the new modules (must be zero)"
  # verify.sh itself is NOT in the scanned paths: this gate's own labels
  # name the patterns, so scanning the script would self-match.
  local todo_count
  todo_count="$(grep -rniE '\bTODO\b|\bFIXME\b|\bXXX\b|\bHACK\b|\bplaceholder\b' \
    scala/src src/ConformalWeyl/Linear src/ConformalWeyl/Refined \
    src/ConformalWeyl/Interchange test/differential test/negative \
    lean/CWF/Transform.lean lean/CWF/Linear.lean lean/CWF/Filtration.lean \
    lean/CWF/IR.lean alloy/weyl_resource.als test/fixtures/README.md \
    docs/LINEAR_SEMANTICS.md docs/REFINEMENT_INVARIANTS.md \
    docs/INTEROPERABILITY.md docs/NUMERICAL_REGRESSION.md 2>/dev/null | wc -l)"
  echo "TODO/FIXME/placeholder markers in new code: $todo_count"
  if [ "$todo_count" -ne 0 ]; then
    grep -rniE '\bTODO\b|\bFIXME\b|\bXXX\b|\bHACK\b|\bplaceholder\b' \
      scala/src src/ConformalWeyl/Linear src/ConformalWeyl/Refined \
      src/ConformalWeyl/Interchange test/differential test/negative \
      lean/CWF/Transform.lean lean/CWF/Linear.lean lean/CWF/Filtration.lean \
      lean/CWF/IR.lean alloy/weyl_resource.als test/fixtures/README.md \
      docs/LINEAR_SEMANTICS.md docs/REFINEMENT_INVARIANTS.md \
      docs/INTEROPERABILITY.md docs/NUMERICAL_REGRESSION.md 2>/dev/null | head
    ok=0
  fi
  detail="$detail todo-markers=$todo_count"

  gate_command "grep DOI badge + Provenance dataset in README.md"
  local doi_ok=0 prov_ok=0
  grep -q "10.57967/hf/11918" README.md && doi_ok=1
  grep -q "huggingface.co/datasets/Snapkitty/weyl-exceptional-zeta" README.md && prov_ok=1
  echo "README DOI 10.57967/hf/11918 present: $doi_ok; Provenance dataset link present: $prov_ok"
  if [ "$doi_ok" -ne 1 ] || [ "$prov_ok" -ne 1 ]; then ok=0; fi
  detail="$detail doi=$doi_ok provenance=$prov_ok"

  if [ "$ok" -eq 1 ]; then
    gate_result G14 PASS 0 "$detail"
  else
    gate_result G14 FAIL 1 "$detail"
  fi
}

# ---------------------------------------------------------------------------
# Main: run the gates in order and print the summary table.
# ---------------------------------------------------------------------------
main() {
  echo "Geometric Weyl Transformer verification gates G00-G14"
  echo "repo: $REPO_ROOT"
  echo "toolchains: java=${JAVA_BIN:-missing} sbt=${SBT_BIN:-missing} scalac=${SCALAC_BIN:-missing}"
  echo "  ghc=${GHC_BIN:-missing} (version ${GHC_VERSION:-none}) cabal=${CABAL_BIN:-missing}"
  echo "  lake=${LAKE_BIN:-missing} (ELAN_TOOLCHAIN=$ELAN_TOOLCHAIN)"
  echo "  alloy jar=${ALLOY_JAR:-missing} liquidhaskell pkgdb=${LH_PKGDB:-missing}"

  gate_g00
  gate_g01
  gate_g02
  gate_g03
  gate_g04
  gate_g05
  gate_g06
  gate_g07
  gate_g08
  gate_g09
  gate_g10
  gate_g11
  gate_g12
  gate_g13
  gate_g14

  echo ""
  echo "=== SUMMARY ==="
  printf '%-5s %-8s %-6s %s\n' "gate" "status" "exit" "detail"
  while IFS="$(printf '\t')" read -r gate status code detail; do
    printf '%-5s %-8s %-6s %s\n' "$gate" "$status" "$code" "$detail"
  done < "$SUMMARY_FILE"
  echo ""
  echo "logs and generated files: $WORK"
  if [ "$ANY_FAIL" -eq 1 ]; then
    echo "VERDICT: REJECT (at least one gate FAILED)"
    exit 1
  elif [ "$ANY_BLOCKED" -eq 1 ]; then
    echo "VERDICT: BLOCKED (no FAIL, but at least one gate BLOCKED)"
    exit 2
  else
    echo "VERDICT: PASS (all gates passed)"
    exit 0
  fi
}

main "$@"
