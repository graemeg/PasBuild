#!/bin/bash
# Compile one unit (and what it uses) with Blaise, adding the () the
# compiler asks for: extras/blaise-port/check.sh PasBuild.Config
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
BLAISE=${BLAISE:-$HOME/devel/blaise/.claude/worktrees/stdlib-for-pasbuild/compiler/target/blaise}
mkdir -p target/check
printf 'program unitcheck;\nuses %s;\nbegin\nend.\n' "$1" > target/check/unitcheck.pas
python3 -I extras/blaise-port/fpc2blaise.py fixcalls "$BLAISE" target/check/unitcheck.pas \
  src/main/pascal src/test/pascal --max "${MAX:-300}"
