#!/bin/sh
# The tests of the editor component's model (stele/ui/editor/), on Clysm and on SBCL.
# CLYSM is the clysm command (by default ~/src/clysm/bin/clysm).
set -e
CLYSM=${CLYSM:-$HOME/src/clysm/bin/clysm}
cd "$(dirname "$0")/../../.."
out=$("$CLYSM" run stele/ui/editor/buffer.lisp stele/ui/editor/syntax.lisp stele/ui/editor/commands.lisp \
                    tests/stele/editor/model.lisp 2>/dev/null)
echo "clysm: $out"
echo "$out" | grep -q " 0 failures" || exit 1
sbcl --script tests/stele/editor/sbcl.lisp 2>/dev/null | tail -1 | sed 's/^/sbcl:  /'
