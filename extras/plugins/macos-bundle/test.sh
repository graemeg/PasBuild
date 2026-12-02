#!/bin/sh
#
# Tests for pasbuild-macos-bundle.
#
# The plugin is run directly, as PasBuild runs it, with a stub `pasbuild`
# whose `resolve` prints canned JSON, so no compiler or real project is
# needed.  macOS only (plutil, codesign).
#
# Usage: extras/plugins/macos-bundle/test.sh

set -u

here=$(cd "$(dirname "$0")" && pwd)
plugin="$here/pasbuild-macos-bundle"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

passed=0
failed=0

pass() { passed=$((passed + 1)); echo "  ok   $1"; }
fail() { failed=$((failed + 1)); echo "  FAIL $1"; }

check() { # description, command...
  desc=$1; shift
  if "$@" > /dev/null 2>&1; then pass "$desc"; else fail "$desc"; fi
}

plist_value() { # plist, key
  plutil -extract "$2" raw -o - "$1" 2>/dev/null
}

check_equal() { # description, expected, actual
  if [ "$2" = "$3" ]; then pass "$1"; else fail "$1 (expected '$2', got '$3')"; fi
}

# ---- Fixtures ---------------------------------------------------------------

# A stub pasbuild: `resolve [-p x] [-m module]` prints $STUB_DIR/<module>.json,
# or $STUB_DIR/root.json without -m.
mkdir -p "$work/bin"
cat > "$work/bin/pasbuild" <<'EOF'
#!/bin/sh
[ "$1" = resolve ] || exit 2
shift
module=root
while [ $# -gt 0 ]; do
  case "$1" in
    -m) module=$2; shift 2 ;;
    -p) echo "$2" > "$STUB_DIR/profiles-seen"; shift 2 ;;
    *) shift ;;
  esac
done
[ -f "$STUB_DIR/$module.json" ] || { echo "Module not found: $module" >&2; exit 1; }
cat "$STUB_DIR/$module.json"
EOF
chmod +x "$work/bin/pasbuild"

# An application project at $1: a fake executable that prints its arguments,
# and the resolve JSON for it in $1/stub/<key>.json.
make_app() { # dir, name, executable, version, stub-key
  mkdir -p "$1/target" "$1/src/main/macos"
  printf '#!/bin/sh\necho "args:$*"\n' > "$1/target/$3"
  chmod +x "$1/target/$3"
  cat > "$STUB_DIR/$5.json" <<EOF
{
  "project": {
    "name": "$2",
    "version": "$4",
    "projectType": "application",
    "projectDir": "$1",
    "executableName": "$3"
  },
  "output": { "directory": "target", "executable": "target/$3" }
}
EOF
}

# Runs the plugin as PasBuild would, from project dir $1, with the module
# selected as $2 (empty for none).  Output goes to $work/out.
run_plugin() { # project-dir, module, module-dir
  (
    cd "$1" &&
    PATH="$work/bin:$PATH" \
    PASBUILD_PROJECT_DIR="$1" PASBUILD_PROJECT_FILE=project.xml \
    PASBUILD_PROFILES="${PROFILES:-}" PASBUILD_VERBOSE=0 \
    PASBUILD_MODULE="$2" PASBUILD_MODULE_DIR="$3" \
    PASBUILD_EXECUTABLE="${EXE:-}" \
    MACOS_BUNDLE_SIGN_IDENTITY="${SIGN:--}" MACOS_BUNDLE_DMG="${DMG:-}" \
    "$plugin" "$1"
  ) > "$work/out" 2>&1
}

new_case() {
  echo "$1"
  STUB_DIR="$work/case$((passed + failed))"
  rm -rf "$STUB_DIR"
  mkdir -p "$STUB_DIR"
  export STUB_DIR
}

# ---- Phase ------------------------------------------------------------------

new_case "phase"
check_equal "declares after:compile" "after:compile" "$("$plugin" --pasbuild-phase)"

# ---- A single application project -------------------------------------------

new_case "single application, defaults"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.2.3-SNAPSHOT root
cp /System/Library/CoreServices/CoreTypes.bundle/Contents/Resources/GenericApplicationIcon.icns \
  "$proj/src/main/macos/hello.icns"
mkdir -p "$proj/src/main/macos/Resources/scripts"
echo "data" > "$proj/src/main/macos/Resources/scripts/example.sh"
check "plugin succeeds" run_plugin "$proj" "" ""
app="$proj/target/hello.app"
plist="$app/Contents/Info.plist"
check "bundle is in target/" test -d "$app"
check "Info.plist is valid" plutil -lint "$plist"
check "executable is in Contents/MacOS" test -x "$app/Contents/MacOS/hello"
check_equal "CFBundleExecutable" hello "$(plist_value "$plist" CFBundleExecutable)"
check_equal "CFBundleName defaults to the executable" hello "$(plist_value "$plist" CFBundleName)"
check_equal "CFBundlePackageType" APPL "$(plist_value "$plist" CFBundlePackageType)"
check_equal "version without -SNAPSHOT" 1.2.3 "$(plist_value "$plist" CFBundleShortVersionString)"
check_equal "CFBundleVersion" 1.2.3 "$(plist_value "$plist" CFBundleVersion)"
check_equal "a default identifier" pasbuild.hello "$(plist_value "$plist" CFBundleIdentifier)"
check_equal "the icon is named" hello.icns "$(plist_value "$plist" CFBundleIconFile)"
check "the icon is copied" test -f "$app/Contents/Resources/hello.icns"
check "Resources/ is copied" test -f "$app/Contents/Resources/scripts/example.sh"
check "PkgInfo is written" test -f "$app/Contents/PkgInfo"
check "the bundle is signed" codesign --verify "$app"
check "no wrapper without an arguments file" test ! -e "$app/Contents/MacOS/hello-bin"

new_case "rebuilding replaces the bundle"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.0.0 root
run_plugin "$proj" "" ""
touch "$proj/target/hello.app/Contents/Resources/stale"
check "plugin succeeds again" run_plugin "$proj" "" ""
check "files from the earlier bundle are gone" test ! -e "$proj/target/hello.app/Contents/Resources/stale"

# ---- Info.plist overrides ---------------------------------------------------

new_case "the project's Info.plist wins"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 2.0.0 root
cat > "$proj/src/main/macos/Info.plist" <<'EOF'
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleName</key><string>Hello World</string>
  <key>CFBundleIdentifier</key><string>org.example.hello</string>
  <key>CFBundleExecutable</key><string>wrong</string>
  <key>LSApplicationCategoryType</key><string>public.app-category.games</string>
</dict>
</plist>
EOF
check "plugin succeeds" run_plugin "$proj" "" ""
app="$proj/target/Hello World.app"
plist="$app/Contents/Info.plist"
check "the bundle takes CFBundleName" test -d "$app"
check_equal "the project's identifier" org.example.hello "$(plist_value "$plist" CFBundleIdentifier)"
check_equal "extra keys are kept" public.app-category.games "$(plist_value "$plist" LSApplicationCategoryType)"
check_equal "CFBundleExecutable is always the executable" hello "$(plist_value "$plist" CFBundleExecutable)"
check_equal "defaults fill the rest" 2.0.0 "$(plist_value "$plist" CFBundleShortVersionString)"

# ---- Default arguments ------------------------------------------------------

new_case "an arguments file makes a wrapper"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.0.0 root
printf '# passed to every start\n--allow-writes\n\n--title=it'"'"'s here\n' > "$proj/src/main/macos/arguments"
check "plugin succeeds" run_plugin "$proj" "" ""
app="$proj/target/hello.app"
check "the binary moves aside" test -x "$app/Contents/MacOS/hello-bin"
check_equal "the wrapper passes the arguments, then the caller's" \
  "args:--allow-writes --title=it's here extra" "$("$app/Contents/MacOS/hello" extra)"
check "the bundle is signed" codesign --verify "$app"

# ---- Multi-module projects --------------------------------------------------

new_case "multi-module, no module selected"
root="$STUB_DIR/multi"
mkdir -p "$root/core"
make_app "$root/app" multi-app multi 0.1.0-SNAPSHOT multi-app
make_app "$root/tool" multi-tool tool 0.1.0-SNAPSHOT multi-tool
rmdir "$root/tool/src/main/macos"   # a module without src/main/macos is skipped
cat > "$STUB_DIR/root.json" <<EOF
{
  "project": { "name": "multi", "version": "0.1.0-SNAPSHOT", "projectType": "pom", "projectDir": "$root" },
  "modules": [
    { "name": "multi-core", "projectType": "library", "projectDir": "$root/core" },
    { "name": "multi-app", "projectType": "application", "projectDir": "$root/app" },
    { "name": "multi-tool", "projectType": "application", "projectDir": "$root/tool" }
  ]
}
EOF
check "plugin succeeds" run_plugin "$root" "" ""
check "the module with src/main/macos is bundled" test -d "$root/app/target/multi.app"
check "the module without it is not" test ! -e "$root/tool/target/tool.app"

new_case "multi-module, module selected"
root="$STUB_DIR/multi"
make_app "$root/app" multi-app multi 0.1.0 multi-app
cat > "$STUB_DIR/root.json" <<EOF
{ "project": { "name": "multi", "projectType": "pom", "projectDir": "$root" }, "modules": [] }
EOF
check "plugin succeeds with -m" run_plugin "$root" multi-app "$root/app"
check "the selected module is bundled" test -d "$root/app/target/multi.app"

new_case "profiles reach resolve"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.0.0 root
PROFILES=release run_plugin "$proj" "" ""
check_equal "-p is passed on" release "$(cat "$STUB_DIR/profiles-seen" 2>/dev/null)"

new_case "the PasBuild that ran the plugin answers resolve"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.0.0 root
mkdir -p "$work/other"
mv "$work/bin/pasbuild" "$work/other/pasbuild-dev"     # pasbuild on PATH is now broken
printf '#!/bin/sh\nexit 9\n' > "$work/bin/pasbuild"
chmod +x "$work/bin/pasbuild"
if EXE="$work/other/pasbuild-dev" run_plugin "$proj" "" ""; then
  pass "PASBUILD_EXECUTABLE is used, not pasbuild on PATH"
else
  fail "PASBUILD_EXECUTABLE is used, not pasbuild on PATH"
fi
mv "$work/other/pasbuild-dev" "$work/bin/pasbuild"
unset EXE   # an assignment before a function call outlives it in sh

# ---- Disk image -------------------------------------------------------------

new_case "disk image"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.4.0 root
if DMG=1 run_plugin "$proj" "" ""; then
  check "the .dmg is written" test -f "$proj/target/hello-1.4.0.dmg"
else
  fail "plugin succeeds with MACOS_BUNDLE_DMG=1"; cat "$work/out"
fi

new_case "signing can be skipped"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.0.0 root
SIGN=none run_plugin "$proj" "" ""
check "an unsigned bundle" sh -c "! codesign --verify '$proj/target/hello.app'"

# ---- Errors -----------------------------------------------------------------

new_case "errors"
proj="$STUB_DIR/hello"
make_app "$proj" hello hello 1.0.0 root
rm "$proj/target/hello"
if run_plugin "$proj" "" ""; then fail "fails without the executable"
else pass "fails without the executable"; fi
check "says to compile first" grep -q "pasbuild compile" "$work/out"

proj="$STUB_DIR/plain"
make_app "$proj" plain plain 1.0.0 root
rmdir "$proj/src/main/macos"
if run_plugin "$proj" "" ""; then fail "fails without src/main/macos"
else pass "fails without src/main/macos"; fi
check "names the folder" grep -q "src/main/macos" "$work/out"

proj="$STUB_DIR/icons"
make_app "$proj" icons icons 1.0.0 root
touch "$proj/src/main/macos/a.icns" "$proj/src/main/macos/b.icns"
if run_plugin "$proj" "" ""; then fail "fails with two icons and none named"
else pass "fails with two icons and none named"; fi

# ---- Summary ----------------------------------------------------------------

echo
echo "$passed passed, $failed failed"
[ "$failed" -eq 0 ]
