#!/usr/bin/env bash
# Rebuild resources/elmast/elmast.js from resources/elmast/src/Main.elm, and
# record the digest of the source it was built from.
#
# The .js is portable and COMMITTED, so a consumer needs only node. The digest
# file is what lets a test prove the two agree WITHOUT needing elm: an edit to
# Main.elm that is never rebuilt would otherwise leave the tier silently
# running the old helper.
set -euo pipefail
here="$(cd "$(dirname "$0")/.." && pwd)"
cd "$here/resources/elmast"
elm make src/Main.elm --optimize --output=elmast.js
sha256sum src/Main.elm | awk '{print $1}' > elmast.js.sha256
echo "rebuilt elmast.js from src/Main.elm ($(cat elmast.js.sha256))"
