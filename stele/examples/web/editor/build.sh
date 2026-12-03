#!/bin/sh
# Build the editor into build/editor/ (serve that directory over HTTP):
#   stele/examples/web/editor/build.sh && python3 -m http.server -d build/editor
# CLYSM is the clysm command (by default ~/src/clysm/bin/clysm); the files of
# the page (host/) come from its checkout.
set -e
CLYSM=${CLYSM:-$HOME/src/clysm/bin/clysm}
clysm_root=$(cd "$(dirname "$CLYSM")/.." && pwd)
CLYSM=$clysm_root/bin/$(basename "$CLYSM")
cd "$(dirname "$0")/../../../.."
out=build/editor
mkdir -p $out
"$CLYSM" compile stele/ui/ui.lisp stele/ui/command.lisp stele/ui/present.lisp stele/ui/pane.lisp \
  stele/ui/dialog.lisp stele/ui/graphics.lisp stele/ui/stream.lisp stele/ui/dom.lisp stele/ui/desktop.lisp \
  stele/ui/editor/buffer.lisp stele/ui/editor/syntax.lisp stele/ui/editor/commands.lisp stele/ui/editor/view.lisp \
  stele/examples/web/editor/editor.lisp -o $out/editor.wasm
cp stele/examples/web/editor/index.html stele/ui/ui.css stele/ui/editor/editor.css \
   "$clysm_root/host/common.mjs" "$clysm_root/host/jsffi.mjs" $out/
sed "s#'../common.mjs'#'./common.mjs'#" "$clysm_root/host/web/clysm.mjs" > $out/clysm.mjs
echo "built $out — serve it with e.g.: python3 -m http.server -d $out"
