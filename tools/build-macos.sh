#!/bin/sh
# Build and check the Apple Silicon module without writing to the user's R library.
set -eu
if [ "$#" != 3 ]; then
    echo "Usage: $0 mfrmr_0.4.3.tar.gz lpSolve_5.6.23.tar.gz output.jmo" >&2
    exit 2
fi
root=$(cd "$(dirname "$0")/.." && pwd)
app=/Applications/jamovi.app/Contents
r="$app/Frameworks/R.framework/Resources/bin/R"
version=$(cut -d. -f1-3 "$app/Resources/jamovi/version")
[ "$(uname -m)" = arm64 ] && [ "$version" = 2.7.41 ] || {
    echo "This build targets jamovi 2.7.41 on macOS arm64." >&2
    exit 1
}
check_source() {
    hash=$(shasum -a 256 "$1" | cut -d' ' -f1)
    [ "$hash" = "$2" ] || { echo "Unexpected source archive: $1" >&2; exit 1; }
}
check_source "$1" 2dc3b49d7c0ad117e0a933e6d0e2a27253059378d344bd89011a5bcb71d88e04
check_source "$2" 46c39607d3f256e40174c9c81fb476280291c1bcd894d99f9789a3a3d52ca2d7
: "${JMC:=jmc}"
command -v "$JMC" >/dev/null
cpp11=$(Rscript --vanilla -e 'stopifnot(packageVersion("cpp11") >= "0.5.4"); cat(find.package("cpp11"))')
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
stage="$work/jamoviMfrmr"
lib="$stage/build/R4.5.0-arm64-macos"
mkdir -p "$lib" "$work/headers"
cp -R "$cpp11" "$work/headers/"
cp -R "$root/DESCRIPTION" "$root/LICENSE" "$root/NAMESPACE" "$root/R" "$root/inst" "$root/jamovi" "$root/data" "$stage/"
cp "$root/LICENSE.md" "$stage/inst/"
export R_LIBS_SITE="$app/Resources/modules/base/R" R_LIBS_USER="$work/headers"
unset R_LIBS
# Resolve R symbols in the host. Linking against /Library/Frameworks/R.framework
# can silently load a second R from the developer's machine.
export R_MAKEVARS_USER="$work/Makevars"
echo 'LIBR =' > "$R_MAKEVARS_USER"
"$r" --vanilla CMD INSTALL --no-help --no-docs --no-html -l "$lib" "$2" "$1"
"$JMC" --build "$stage" --assume-app-version "$version" --skip-deps --jmo "$work/module.jmo"
unzip -q "$work/module.jmo" -d "$work/check"
export R_LIBS_USER="$work/check/jamoviMfrmr/R"
otool -L "$R_LIBS_USER/mfrmr/libs/mfrmr.so" "$R_LIBS_USER/lpSolve/libs/lpSolve.so" > "$work/links"
if grep -E '/Library/Frameworks/R.framework|/libR\.dylib' "$work/links"; then
    echo 'Found an external R dependency' >&2
    exit 1
fi
"$r" --vanilla --slave -f "$root/tests/regression.R"
cp "$work/module.jmo" "$3"
shasum -a 256 "$3"
