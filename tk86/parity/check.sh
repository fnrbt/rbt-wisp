#!/bin/sh
# Usage: WISH=/path/to/wish8.6 sh tk86/parity/check.sh [artifact-directory]
# Reference: Ubuntu 26.04, Tk 8.6.17, classic X11, Tk scaling 1.0, DejaVu Sans -12.
# No display or user X resources are inherited. Specify DOTNET to choose the SDK.
set -eu
cd "$(dirname "$0")"
out=${1:-$(mktemp -d)}
mkdir -p "$out"
out=$(cd "$out" && pwd)
printf 'Parity artifacts: %s\n' "$out"
font=$(fc-match -f '%{file}' 'DejaVu Sans:style=Book')
printf '%s  %s\n' b4c632e3cdf9acc7f28758fb5a323c8524d7fc6660d46904d9b6cbe2809c419c "$font" | sha256sum -c -
"${DOTNET:-dotnet}" build Parity.fsproj --nologo -p:NuGetAudit=false
xvfb-run -a -s '-screen 0 1024x768x24 -nolisten tcp' sh -ec '
    python3 -B generate.py "$1/reference" --wish "${WISH:-wish8.6}"
    sums=$PWD/reference.sha256
    (cd "$1/reference" && sha256sum --quiet -c "$sums")
    "${DOTNET:-dotnet}" bin/Debug/net10.0/Parity.dll "$1/reference/manifest.txt" "$1/candidate"
    python3 compare.py "$1/reference" "$1/candidate"
' sh "$out"
