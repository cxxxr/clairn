#!/bin/sh
# Build the TODO example into build/todo/ (serve that directory over HTTP):
#   stele/examples/web/todo/build.sh && python3 -m http.server -d build/todo
# With --dev, build the development version: the page has a REPL in which the
# running application can be inspected and redefined.
# CLYSM is the clysm command (by default ~/src/clysm/bin/clysm); the files of
# the page (host/) come from its checkout.
set -e
CLYSM=${CLYSM:-$HOME/src/clysm/bin/clysm}
clysm_root=$(cd "$(dirname "$CLYSM")/.." && pwd)
CLYSM=$clysm_root/bin/$(basename "$CLYSM")
export CLYSM
cd "$(dirname "$0")/../../../.."
out=build/todo
mkdir -p $out
rm -f $out/repl.mjs
if [ "$1" = "--dev" ]; then
  scripts/stele-web-dev-build $out/todo.wasm stele/examples/web/todo/todo.lisp 2>/dev/null
  cp "$clysm_root/host/web/repl.mjs" $out/
else
  "$CLYSM" compile stele/ui/ui.lisp stele/ui/command.lisp stele/ui/dom.lisp stele/ui/desktop.lisp \
    stele/examples/web/todo/todo.lisp -o $out/todo.wasm 2>/dev/null
fi
cp stele/examples/web/todo/index.html stele/examples/web/todo/todo.css \
   "$clysm_root/host/common.mjs" "$clysm_root/host/jsffi.mjs" $out/
sed "s#'../common.mjs'#'./common.mjs'#" "$clysm_root/host/web/clysm.mjs" > $out/clysm.mjs
echo "built $out — serve it with e.g.: python3 -m http.server -d $out"
