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

# Kernel-tier library classification tests: full-only libraries must be
# rejected at compile time under --tier=kernel, while kernel-safe libraries
# compile and pass the kernel-tier VM verifier.
printf '%-20s ' "kernel-tiers"
kpass=0
kfail=0

k_reject () {
  local label=$1 src=$2
  printf '%s\n' "$src" > "$out/$label.scm"
  if (cd "$top" && $laco --tier=kernel -L "$out" -o "$out/$label.lef" "$out/$label.scm") \
       > "$out/$label.log" 2>&1; then
    echo "  unexpected compile success: $label" >> "$out/kernel-tiers.err"
    kfail=$((kfail + 1))
  elif grep -q "not allowed in kernel tier" "$out/$label.log"; then
    kpass=$((kpass + 1))
  else
    echo "  wrong error for $label: $(cat "$out/$label.log")" >> "$out/kernel-tiers.err"
    kfail=$((kfail + 1))
  fi
}

k_reject k-rej-write '(import (scheme write)) (display 1)'
k_reject k-rej-inexact '(import (scheme inexact)) (sqrt 4)'
k_reject k-rej-srfi1 '(import (srfi 1)) (iota 3)'
k_reject k-rej-caselam '(import (scheme case-lambda)) (case-lambda ((x) x))'
k_reject k-rej-prim-display '(display 1)'
k_reject k-rej-prim-sqrt '(sqrt 4)'
k_reject k-rej-float-lit '(+ 1.5 2.5)'

# Transitive import of a full-only library must also be rejected in kernel tier.
mkdir -p "$out/user"
cat > "$out/user/helper.sld" << 'EOF'
(define-library (user helper)
  (export f)
  (import (scheme base) (scheme inexact))
  (begin (define (f x) (sqrt x))))
EOF
k_reject k-rej-transitive '(import (user helper)) (f 9)'

# Kernel-safe libraries + cond-expand (library ...) check must compile and run
# under --tier=kernel.
cat > "$out/k-ok.scm" << 'EOF'
(import (scheme base) (scheme cxr) (scheme char) (scheme lazy)
        (srfi 2) (srfi 26) (only (srfi 133) vector-fold)
        (laco match) (boom learn))
(define-learn rate (ewma 4))
(define-record-type sample
  (make-sample val)
  sample?
  (val sample-val set-sample-val!)
  (tag sample-tag))
(define avail
  (cond-expand
   ((library (scheme inexact)) 1000)
   ((library (scheme write))   2000)
   ((library (srfi 1))         3000)
   ((library (laco match))     10)
   (else                       9999)))
(define f (cut + 5 <>))
(define g (cut - <> <>))
(learn-ewma-update! rate 100)
(define s (make-sample avail))
(when (and (sample? s) (not (sample-tag s)))
  (set-sample-val! s (let* ((x (sample-val s))
                            (y (case x ((10) 10) (else 0))))
                       (do ((i 0 (+ i 1)) (acc y (+ acc 0)))
                           ((= i 2) acc)))))
(define lazy-bonus
  (delay (+ (digit-value #\2) (vector-fold + 0 #(1 2 3)))))
(and-let* ((a (sample-val s))
           (b (f a))
           (c (g b 3))
           (d (match '(verdict (status attack) (score 22))
                (`(verdict (status attack) (score ,(? integer? n))) n)
                (_ 0))))
  (+ c d (force lazy-bonus)))
EOF
if (cd "$top" && $laco --tier=kernel -o "$out/k-ok.lef" "$out/k-ok.scm") \
     > "$out/k-ok.compile" 2>&1; then
  res=$("$vm" --tier=kernel --print-result "$out/k-ok.lef" 2>"$out/k-ok.err")
  if [ $? = 0 ] && [ "$res" = "42" ]; then
    kpass=$((kpass + 1))
  else
    echo "  k-ok VM failed (res=$res, err=$(cat "$out/k-ok.err"))" >> "$out/kernel-tiers.err"
    kfail=$((kfail + 1))
  fi
else
  echo "  k-ok compile failed: $(cat "$out/k-ok.compile")" >> "$out/kernel-tiers.err"
  kfail=$((kfail + 1))
fi

if [ "$kfail" = 0 ]; then
  echo "PASS ($kpass passed, 0 failed)"
else
  echo "FAIL (see $out/kernel-tiers.err)"
  cat "$out/kernel-tiers.err"
  fail=1
fi
exit $fail
