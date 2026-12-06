#!/usr/bin/env bash
# Builds the documentation site into _build/site: odoc's HTML with
# doc/site/index.html (styled by doc/site/landing.css) as the front page.
# Preview: python3 -m http.server -d _build/site
set -euo pipefail
cd "$(dirname "$0")/.."
log=$(mktemp)
dune build @doc 2>&1 | tee "$log"
if grep -q Warning "$log"; then
  echo "odoc reported warnings" >&2
  exit 1
fi
rm -rf _build/site
cp -R _build/default/_doc/_html _build/site
chmod -R u+w _build/site
cp doc/site/index.html doc/site/landing.css _build/site/
