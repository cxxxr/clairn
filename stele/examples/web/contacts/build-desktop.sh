#!/bin/sh
# Build the desktop address book into build/contacts-desktop/ and install Electron there:
#   stele/examples/web/contacts/build-desktop.sh && (cd build/contacts-desktop && npm start)
# Its commands are in the menu bar of the application instead of the page.
# With --dev, the application has a REPL (see build.sh).
set -e
cd "$(dirname "$0")/../../../.."
stele/examples/web/contacts/build.sh "$@" >/dev/null
out=build/contacts-desktop
mkdir -p $out
rm -f $out/repl.mjs
cp build/contacts/*.html build/contacts/*.css build/contacts/*.wasm build/contacts/*.mjs \
   stele/ui/electron/main.js stele/ui/electron/preload.js stele/examples/web/contacts/desktop/package.json $out/
[ -d $out/node_modules/electron ] || (cd $out && npm install --no-audit --no-fund)
echo "built $out — run it with: (cd $out && npm start)"
