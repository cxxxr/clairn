#!/bin/sh
# Build the desktop editor into build/editor-desktop/ and install Electron there:
#   stele/examples/web/editor/build-desktop.sh && (cd build/editor-desktop && npm start)
set -e
cd "$(dirname "$0")/../../../.."
stele/examples/web/editor/build.sh >/dev/null
out=build/editor-desktop
mkdir -p $out
cp build/editor/*.html build/editor/*.wasm build/editor/*.mjs build/editor/*.css \
   stele/ui/electron/main.js stele/ui/electron/preload.js stele/examples/web/editor/desktop/package.json $out/
[ -d $out/node_modules/electron ] || (cd $out && npm install --no-audit --no-fund)
echo "built $out — run it with: (cd $out && npm start)"
