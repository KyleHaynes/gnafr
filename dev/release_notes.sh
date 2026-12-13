#!/bin/sh
# Print one version's section of NEWS.md, without its heading, with links to
# files in the repository made absolute (to that version's tag), so they work
# on the GitHub releases page.
#   sh dev/release_notes.sh 2026.12.13
# Used by .github/workflows/release.yml; also handy for writing a release by hand.
version="$1"
[ -n "$version" ] || { echo "usage: release_notes.sh VERSION" >&2; exit 2; }
tr -d '\r' < "$(dirname "$0")/../NEWS.md" | awk -v v="$version" '
  /^# / { if (on) exit; on = ($0 == "# gnafr " v); next }
  on { print }
' | sed -e '/./,$!d' | V="$version" perl -pe \
  's{\]\((?!https?:|#|mailto:)([^)\s]+)\)}{](https://github.com/KyleHaynes/gnafr/blob/v$ENV{V}/$1)}g'
