#!/usr/bin/env bash
#
# Publish lt's JS/CSS assets to npm via the lite.js (@xiee/utils) repo.
#
# Usage: publish-npm.sh [-s]
# Sync and commit assets in ../lite.js, then run its release.sh and pin the
# released version in DESCRIPTION. -s skips the release and pin.
# Run from anywhere; paths are resolved relative to this script.

set -euo pipefail

sync_only=
if [ "${1:-}" = "-s" ]; then
  sync_only=1
fi

# Files under inst/www that are not published to lite.js.
EXCLUDE=(lt-binding.js)

LT_DIR=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
LITE_DIR=$(cd "$LT_DIR/.." && pwd)/lite.js
WWW="$LT_DIR/inst/www"

# 1. Ensure lite.js is present, then sync with remote on a clean tree (before
#    copying assets in, so the rebase is never blocked by unstaged changes).
if [ ! -d "$LITE_DIR" ]; then
  echo "Cloning lite.js into $LITE_DIR"
  git clone https://github.com/yihui/lite.js "$LITE_DIR"
fi

cd "$LITE_DIR"
git pull --rebase

# 2. Copy every asset under inst/www (except the excluded ones) to lite.js,
#    routing by extension: *.js -> js/, *.css -> css/.
is_excluded() {
  local name=$1 x
  for x in "${EXCLUDE[@]}"; do [ "$name" = "$x" ] && return 0; done
  return 1
}
assets=()
for path in "$WWW"/*; do
  [ -f "$path" ] || continue
  name=$(basename "$path")
  is_excluded "$name" && continue
  case "$name" in
    *.js)  dest="js/$name" ;;
    *.css) dest="css/$name" ;;
    *) continue ;;
  esac
  assets+=("$dest")
done

if [ "${#assets[@]}" -gt 0 ]; then
  for dest in "${assets[@]}"; do
    cp "$WWW/${dest##*/}" "$dest"
  done
fi
if [ "${#assets[@]}" -gt 0 ]; then
  git add -- "${assets[@]}"
fi
if ! git diff --cached --quiet; then
  git commit -m "Sync lt assets"
else
  echo "No asset changes; lite.js is already up to date."
fi

if [ -n "$sync_only" ]; then
  echo "Sync complete; release skipped."
  exit 0
fi

./release.sh
new=$(node -p "require('./package.json').version")
cd "$LT_DIR"
perl -i -pe "s/^Config\/lt\.js:.*/Config\/lt.js: $new/" DESCRIPTION

echo "Done. Published v$new and pinned DESCRIPTION Config/lt.js to $new."
echo "Review and commit the DESCRIPTION change in lt as appropriate."
