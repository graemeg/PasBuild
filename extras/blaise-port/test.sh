#!/bin/bash
# Build and run the ported test suite with Blaise (docs/blaise-port.adoc).
#   extras/blaise-port/test.sh [--fix] [runner args]
# --fix first runs fpc2blaise.py fixcalls, which adds the () the compiler
# asks for.  The compiler is $BLAISE, else the Blaise worktree carrying the
# stdlib additions the port needs.
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
BLAISE=${BLAISE:-$HOME/devel/blaise/.claude/worktrees/stdlib-for-pasbuild/compiler/target/blaise}
# What process-resources writes: the version and build date PasBuild.CLI
# embeds.
mkdir -p target
VERSION=$(sed -n 's:.*<version>\(.*\)</version>.*:\1:p' project.xml | head -1)
printf '%s' "$VERSION" > target/version.inc
date +%Y-%m-%d | tr -d '\n' > target/build-date.inc
if [ "${1:-}" = "--fix" ]; then
  shift
  python3 -I extras/blaise-port/fpc2blaise.py fixcalls "$BLAISE" src/test/pascal/TestRunner.pas \
    src/test/pascal src/main/pascal
fi
mkdir -p target/blaise
# A runner left from an earlier build would hide a compile error
rm -f target/blaise/TestRunner
"$BLAISE" --source src/test/pascal/TestRunner.pas --unit-path src/test/pascal \
  --unit-path src/main/pascal --output target/blaise/TestRunner 2>&1 | grep -v '^note:' || true
[ -x target/blaise/TestRunner ] || exit 1
cp -R src/test/resources/. target/ 2>/dev/null || true
cd target
exec ./blaise/TestRunner "$@"
