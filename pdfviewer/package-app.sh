#!/usr/bin/env bash
set -euo pipefail

if [[ $# -ne 2 ]]; then
  echo "usage: $0 <version> <output-directory>" >&2
  exit 2
fi
version=$1
mkdir -p "$2"
out=$(cd "$2" && pwd)
repo=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
name="rbt-pdf-viewer-$version-linux-x64"
mkdir -p "$work/$name"
dotnet publish "$repo/pdfviewer/PdfViewer.fsproj" -c Release -r linux-x64 --self-contained false -o "$work/$name"
tar -C "$work" -czf "$out/$name.tar.gz" "$name"
