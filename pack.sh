#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"

sbt dist
dist=target/universal/chakra-core-0.2.0-SNAPSHOT
rm -rf "$dist"
unzip -q "$dist.zip" -d target/universal

launcher="$dist/bin/chakra-core"
archive="$dist/lib/chakra-core.jsa"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
page=(--write-stdout -i src/test/resources/render-diff/XML/page.xml -c components.json -m "$(printf '[]' | base64)")

# JDK 11 prints class-list diagnostics to stdout, so compare HTML in separate runs.
"$launcher" -J-Xshare:off "-J-XX:DumpLoadedClassList=$work/classes" "${page[@]}" > /dev/null
"$launcher" -J-Xshare:dump "-J-XX:SharedClassListFile=$work/classes" "-J-XX:SharedArchiveFile=$archive"

# Check the launcher's default sharing mode without overriding the archive path.
"$launcher" -J-Xshare:off "${page[@]}" > "$work/plain.html"
"$launcher" "-J-Xlog:class+load=info:file=$work/loads" "${page[@]}" > "$work/shared.html"
if ! grep -Fq 'transpiler.Main source: shared objects file' "$work/loads"; then
    echo "AppCDS did not load transpiler.Main from $archive" >&2
    exit 1
fi
cmp "$work/plain.html" "$work/shared.html"
