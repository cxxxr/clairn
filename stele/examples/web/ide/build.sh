#!/bin/sh
# Build Clysm IDE for a browser into build/ide/ (serve that directory over HTTP):
#   stele/examples/web/ide/build.sh && python3 -m http.server -d build/ide
# The image contains the compiler (clysm's tools/build-repl.lisp).  The IDE
# evaluates in a world: the same image in a worker (world.lisp), where what
# is evaluated is compiled to WebAssembly.
# CLYSM is the clysm command (by default ~/src/clysm/bin/clysm); the compiler
# and the files of the page (host/) come from its checkout.
set -e
CLYSM=${CLYSM:-$HOME/src/clysm/bin/clysm}
clysm_root=$(cd "$(dirname "$CLYSM")/.." && pwd)
cd "$(dirname "$0")/../../../.."
out=build/ide
mkdir -p $out
sbcl --script "$clysm_root/tools/build-repl.lisp" $out/ide.wasm \
  "$clysm_root/lib/web-main.lisp" \
  stele/ui/ui.lisp stele/ui/command.lisp stele/ui/present.lisp stele/ui/pane.lisp stele/ui/dialog.lisp \
  stele/ui/graphics.lisp stele/ui/stream.lisp stele/ui/dom.lisp stele/ui/desktop.lisp \
  stele/ui/editor/buffer.lisp stele/ui/editor/syntax.lisp stele/ui/editor/commands.lisp stele/ui/editor/view.lisp \
  stele/examples/web/ide/world.lisp stele/examples/web/ide/client.lisp stele/examples/web/ide/ide.lisp
cp stele/examples/web/ide/index.html stele/examples/web/ide/ide.css stele/ui/ui.css stele/ui/editor/editor.css \
   "$clysm_root/host/common.mjs" "$clysm_root/host/jsffi.mjs" $out/
sed "s#'../common.mjs'#'./common.mjs'#" "$clysm_root/host/web/clysm.mjs" > $out/clysm.mjs
# the worker of a world (world.lisp): it boots the page's image
cp "$clysm_root/contrib/world/worker.js" $out/world-worker.js
echo "built $out — serve it with e.g.: python3 -m http.server -d $out"
