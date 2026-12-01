#!/bin/sh
# Run the R7RS library tests: each tests/r7rs/*.scm program is compiled with
# laco (library path tests/r7rs/lib for the test shims) and run on the
# Animula VM given by $ANIMULA_VM.  A test passes when its last output line
# is PASS.  $LACO is the compiler command (default: ./pre-inst-env laco in
# the source tree); `make check-r7rs' sets it for the build tree.
set -u
top=$(cd "$(dirname "$0")/../.." && pwd)
vm=${ANIMULA_VM:-animula-vm}
laco=${LACO:-./pre-inst-env laco}
out=${TMPDIR:-/tmp}/laco-r7rs.$$
mkdir -p "$out"
fail=0
for t in "$top"/tests/r7rs/*.scm; do
  n=$(basename "$t" .scm)
  printf '%-20s ' "$n"
  if ! (cd "$top" && $laco -L tests/r7rs/lib -o "$out/$n.lef" "$t") \
       > "$out/$n.compile" 2>&1; then
    echo "COMPILE FAIL (see $out/$n.compile)"; fail=1; continue
  fi
  "$vm" "$out/$n.lef" > "$out/$n.out" 2>&1
  if [ "$(tail -n 1 "$out/$n.out")" = PASS ]; then
    echo "PASS ($(tail -n 2 "$out/$n.out" | head -n 1))"
  else
    echo "FAIL (see $out/$n.out)"; fail=1
  fi
done
exit $fail
