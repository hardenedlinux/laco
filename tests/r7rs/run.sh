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

# Loopback HTTP/1.1 client/server test over Linux VOS sockets.
printf '%-20s ' "net-http"
port=$((18100 + ($$ % 1000)))
cat > "$out/http-srv.scm" << EOF
(import (scheme base) (animula http))
(define (handler req)
  (let ((m (http-req-method req))
        (p (http-req-path req))
        (b (http-req-body req)))
    (cond
     ((and (equal? m "GET") (equal? p "/hello"))
      (http-response 200 "text/plain" "hi-animula"))
     ((and (equal? m "POST") (equal? p "/echo"))
      (http-response 200 "text/plain" b))
     (else
      (http-response 404 "text/plain" "not-found")))))
(if (http-serve $port handler 2)
    (display "SRV-OK\n")
    (error "http-serve failed"))
EOF
cat > "$out/http-cli.scm" << EOF
(import (scheme base) (animula net) (animula http))
(define lcheck (sock-listen $((port + 50)) 1))
(define bad-recv (sock-recv lcheck 8 10))
(sock-close lcheck)
(define r1 (http-get "127.0.0.1" $port "/hello"))
(define r2 (http-post "127.0.0.1" $port "/echo" "esp-ok"))
(if (and (not bad-recv)
         (= (http-status r1) 200)
         (equal? (http-body r1) "hi-animula")
         (= (http-status r2) 200)
         (equal? (http-body r2) "esp-ok"))
    (display "HTTP-OK\n")
    (error "http client mismatch"))
EOF
if (cd "$top" && $laco -o "$out/http-srv.lef" "$out/http-srv.scm" && \
    $laco -o "$out/http-cli.lef" "$out/http-cli.scm") \
    > "$out/http.compile" 2>&1; then
  "$vm" "$out/http-srv.lef" > "$out/http-srv.out" 2>&1 &
  spid=$!
  sleep 0.2
  "$vm" "$out/http-cli.lef" > "$out/http-cli.out" 2>&1
  crc=$?
  wait "$spid"
  src=$?
  if [ "$crc" = 0 ] && [ "$src" = 0 ] && \
     [ "$(tail -n 1 "$out/http-cli.out")" = "HTTP-OK" ] && \
     [ "$(tail -n 1 "$out/http-srv.out")" = "SRV-OK" ]; then
    echo "PASS (2 passed, 0 failed)"
  else
    echo "FAIL (cli rc=$crc srv rc=$src, see $out/http-*.out)"
    fail=1
  fi
else
  echo "COMPILE FAIL (see $out/http.compile)"
  fail=1
fi

# Loopback MQTT 3.1.1 client/broker test over Linux VOS sockets.
printf '%-20s ' "net-mqtt"
mport=$((18200 + ($$ % 1000)))
cat > "$out/mqtt-brk.scm" << EOF
(import (scheme base) (animula net))
(define (read-exact sd n acc)
  (if (>= (bytevector-length acc) n)
      acc
      (let ((c (sock-recv sd (- n (bytevector-length acc)) 3000)))
        (if (or (not c) (= (bytevector-length c) 0))
            #f
            (read-exact sd n (bytes-append acc c))))))
(define (mk-bv2 a b)
  (let ((v (make-bytevector 2 0)))
    (bytevector-u8-set! v 0 a)
    (bytevector-u8-set! v 1 b)
    v))
(define (mk-connack)
  (let ((v (make-bytevector 4 0)))
    (bytevector-u8-set! v 0 32)
    (bytevector-u8-set! v 1 2)
    (bytevector-u8-set! v 2 0)
    (bytevector-u8-set! v 3 0)
    v))
(define (mk-suback)
  (let ((v (make-bytevector 5 0)))
    (bytevector-u8-set! v 0 144)
    (bytevector-u8-set! v 1 3)
    (bytevector-u8-set! v 2 0)
    (bytevector-u8-set! v 3 1)
    (bytevector-u8-set! v 4 0)
    v))
(define (expect-byte sd b msg)
  (let ((buf (read-exact sd 2 #u8())))
    (if (= (bytevector-u8-ref buf 0) b)
        #t
        (error msg))))
(define (broker)
  (let ((lsd (sock-listen $mport 2)))
    (let ((csd (sock-accept lsd 5000)))
      ;; 1. CONNECT -> CONNACK
      (let ((ch (read-exact csd 2 #u8())))
        (read-exact csd (bytevector-u8-ref ch 1) #u8())
        (sock-send-all csd (mk-connack))
        ;; 2. SUBSCRIBE -> SUBACK
        (let ((sh (read-exact csd 2 #u8())))
          (read-exact csd (bytevector-u8-ref sh 1) #u8())
          (sock-send-all csd (mk-suback))
          ;; 3. PUBLISH -> echo back
          (let ((ph (read-exact csd 2 #u8())))
            (let ((pb (read-exact csd (bytevector-u8-ref ph 1) #u8())))
              (sock-send-all csd (bytes-append ph pb))
              ;; 4. PINGREQ -> PINGRESP
              (expect-byte csd 192 "expected PINGREQ")
              (sock-send-all csd (mk-bv2 208 0))
              ;; 5. DISCONNECT
              (expect-byte csd 224 "expected DISCONNECT")
              (sock-close csd)
              (sock-close lsd)
              (display "BRK-OK\n"))))))))
(broker)
EOF
cat > "$out/mqtt-cli.scm" << EOF
(import (scheme base) (animula mqtt) (srfi 180))
(define (jstr obj)
  (let ((p (open-output-string))) (json-write obj p) (get-output-string p)))
(define (jref s key def)
  (let ((e (assq key (json-read (open-input-string s))))) (if e (cdr e) def)))
(define (check ok msg)
  (if ok #t (error msg)))
(define (client)
  (let ((sd (mqtt-connect "127.0.0.1" $mport "an-test")))
    (check sd "mqtt-connect failed")
    (check (mqtt-subscribe sd "iot/temp") "mqtt-subscribe failed")
    (check (mqtt-publish sd "iot/temp" (jstr (list (cons (quote t) 25))))
           "mqtt-publish failed")
    (let ((msg (mqtt-poll sd 3000)))
      (check (and (pair? msg)
                  (equal? (car msg) "iot/temp")
                  (= (jref (cdr msg) (quote t) -1) 25))
             "mqtt-poll publish mismatch"))
    (check (mqtt-ping sd) "mqtt-ping failed")
    (check (eq? (mqtt-poll sd 3000) (quote pingresp))
           "mqtt-poll pingresp mismatch")
    (mqtt-disconnect sd)
    (display "MQTT-OK\n")))
(client)
EOF
if (cd "$top" && $laco -o "$out/mqtt-brk.lef" "$out/mqtt-brk.scm" && \
    $laco -o "$out/mqtt-cli.lef" "$out/mqtt-cli.scm") \
    > "$out/mqtt.compile" 2>&1; then
  "$vm" "$out/mqtt-brk.lef" > "$out/mqtt-brk.out" 2>&1 &
  bpid=$!
  sleep 0.2
  "$vm" "$out/mqtt-cli.lef" > "$out/mqtt-cli.out" 2>&1
  mcrc=$?
  wait "$bpid"
  mbrc=$?
  if [ "$mcrc" = 0 ] && [ "$mbrc" = 0 ] && \
     [ "$(tail -n 1 "$out/mqtt-cli.out")" = "MQTT-OK" ] && \
     [ "$(tail -n 1 "$out/mqtt-brk.out")" = "BRK-OK" ]; then
    echo "PASS (2 passed, 0 failed)"
  else
    echo "FAIL (cli rc=$mcrc brk rc=$mbrc, see $out/mqtt-*.out)"
    fail=1
  fi
else
  echo "COMPILE FAIL (see $out/mqtt.compile)"
  fail=1
fi

# Loopback (animula pubsub) MQTT backend test.
printf '%-20s ' "net-pubsub"
pport=$((18300 + ($$ % 1000)))
cat > "$out/ps-brk.scm" << EOF
(import (scheme base) (animula net))
(define (read-exact sd n acc)
  (if (>= (bytevector-length acc) n)
      acc
      (let ((c (sock-recv sd (- n (bytevector-length acc)) 3000)))
        (if (or (not c) (= (bytevector-length c) 0))
            #f
            (read-exact sd n (bytes-append acc c))))))
(define (mk-connack)
  (let ((v (make-bytevector 4 0)))
    (bytevector-u8-set! v 0 32)
    (bytevector-u8-set! v 1 2)
    v))
(define (mk-suback pid-lo)
  (let ((v (make-bytevector 5 0)))
    (bytevector-u8-set! v 0 144)
    (bytevector-u8-set! v 1 3)
    (bytevector-u8-set! v 3 pid-lo)
    v))
(define (mk-pub topic payload)
  (let* ((tb (string->bytes topic))
         (pb (string->bytes payload))
         (tl (bytevector-length tb))
         (pl (bytevector-length pb))
         (hdr (make-bytevector 4 0)))
    (bytevector-u8-set! hdr 0 48)
    (bytevector-u8-set! hdr 1 (+ 2 (+ tl pl)))
    (bytevector-u8-set! hdr 2 0)
    (bytevector-u8-set! hdr 3 tl)
    (bytes-append hdr (bytes-append tb pb))))
(define (check ok msg)
  (if ok #t (error msg)))
(define (broker)
  (let ((lsd (sock-listen $pport 2)))
    (let ((csd (sock-accept lsd 5000)))
      (let ((ch (read-exact csd 2 #u8())))
        (read-exact csd (bytevector-u8-ref ch 1) #u8())
        (sock-send-all csd (mk-connack))
        (let ((sh (read-exact csd 2 #u8())))
          (let ((sb1 (read-exact csd (bytevector-u8-ref sh 1) #u8())))
            (check (= (bytevector-u8-ref sb1 1) 1) "expected pid 1")
            (sock-send-all csd (mk-suback 1))
            (let ((ph (read-exact csd 2 #u8())))
              (let ((pb (read-exact csd (bytevector-u8-ref ph 1) #u8())))
                (sock-send-all csd (bytes-append ph pb))
                ;; Second SUBSCRIBE (pid=2): send in-flight PUBLISH BEFORE SUBACK, then EOF.
                (let ((sh2 (read-exact csd 2 #u8())))
                  (let ((sb2 (read-exact csd (bytevector-u8-ref sh2 1) #u8())))
                    (check (= (bytevector-u8-ref sb2 1) 2) "expected pid 2")
                    (sock-send-all csd (mk-pub "lab/status" "{\"inflight\":true}"))
                    (sock-send-all csd (mk-suback 2))
                    (sock-close csd)
                    (sock-close lsd)
                    (display "PS-BRK-OK\n")))))))))))
(broker)
EOF
cat > "$out/ps-cli.scm" << EOF
(import (scheme base) (animula pubsub) (srfi 180))
(define (jstr obj)
  (let ((p (open-output-string))) (json-write obj p) (get-output-string p)))
(define (jref s key def)
  (let ((e (assq key (json-read (open-input-string s))))) (if e (cdr e) def)))
(define (check ok msg)
  (if ok #t (error msg)))
(define (client)
  (let ((got (vector ""))
        (bus (bus-open-mqtt "127.0.0.1" $pport "an-ps")))
    (check bus "bus-open-mqtt failed")
    (check (eq? (bus-state bus) (quote open)) "state not open")
    (check (eq? (bus-transport bus) (quote mqtt)) "transport not mqtt")
    (check (not (bus-tls? bus)) "plain mqtt reported tls")
    (check (bus-subscribe bus "lab/status"
                          (lambda (t p) (vector-set! got 0 p)))
           "bus-subscribe failed")
    (check (bus-publish bus "lab/status" (jstr (list (cons (quote ok) #t))))
           "bus-publish failed")
    (let ((ev (bus-poll bus 3000)))
      (check (and (pair? ev)
                  (equal? (car ev) "lab/status")
                  (jref (vector-ref got 0) (quote ok) #f))
             "bus-poll mismatch"))
    ;; Second subscribe receives in-flight PUBLISH before SUBACK without desync.
    (check (bus-subscribe bus "lab/ctrl" (lambda (t p) #t))
           "second bus-subscribe failed")
    (check (jref (vector-ref got 0) (quote inflight) #f)
           "in-flight publish lost during subscribe")
    ;; Next poll observes peer EOF and transitions bus to 'degraded.
    (check (eq? (bus-poll bus 3000) (quote eof)) "expected eof")
    (check (eq? (bus-state bus) (quote degraded)) "state not degraded")
    (check (not (bus-publish bus "lab/status" "x")) "publish allowed while degraded")
    (bus-close bus)
    (check (eq? (bus-state bus) (quote closed)) "state not closed")
    (display "PS-CLI-OK\n")))
(client)
EOF
if (cd "$top" && $laco -o "$out/ps-brk.lef" "$out/ps-brk.scm" && \
    $laco -o "$out/ps-cli.lef" "$out/ps-cli.scm") \
    > "$out/ps.compile" 2>&1; then
  "$vm" "$out/ps-brk.lef" > "$out/ps-brk.out" 2>&1 &
  bpid=$!
  sleep 0.2
  "$vm" "$out/ps-cli.lef" > "$out/ps-cli.out" 2>&1
  pcrc=$?
  wait "$bpid"
  pbrc=$?
  if [ "$pcrc" = 0 ] && [ "$pbrc" = 0 ] && \
     [ "$(tail -n 1 "$out/ps-cli.out")" = "PS-CLI-OK" ] && \
     [ "$(tail -n 1 "$out/ps-brk.out")" = "PS-BRK-OK" ]; then
    echo "PASS (2 passed, 0 failed)"
  else
    echo "FAIL (cli rc=$pcrc brk rc=$pbrc, see $out/ps-*.out)"
    fail=1
  fi
else
  echo "COMPILE FAIL (see $out/ps.compile)"
  fail=1
fi

# Loopback HTTPS (TLS 1.2+ with CA verification) test.
printf '%-20s ' "net-tls"
if command -v openssl >/dev/null 2>&1 && command -v python3 >/dev/null 2>&1; then
  tport=$((18400 + ($$ % 1000)))
  openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes \
    -keyout "$out/key.pem" -out "$out/cert.pem" \
    -days 1 -subj "/CN=127.0.0.1" \
    -addext "subjectAltName=IP:127.0.0.1,DNS:localhost" \
    >/dev/null 2>&1
  cat > "$out/tls-srv.py" << PYEOF
import http.server, ssl, sys
port = int(sys.argv[1])
cert, key = sys.argv[2], sys.argv[3]
class H(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        body = b'{"tls":true}'
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Connection", "close")
        self.end_headers()
        self.wfile.write(body)
    def log_message(self, *a):
        pass
httpd = http.server.HTTPServer(("127.0.0.1", port), H)
ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx.load_cert_chain(certfile=cert, keyfile=key)
httpd.socket = ctx.wrap_socket(httpd.socket, server_side=True)
httpd.handle_request()
PYEOF
  cat > "$out/tls-cli.scm" << EOF
(import (scheme base) (scheme file) (animula http) (srfi 180))
(define (jref s key def)
  (let ((e (assq key (json-read (open-input-string s))))) (if e (cdr e) def)))
(define (check ok msg)
  (if ok #t (error msg)))
(define (run-cli)
  (let ((ca (call-with-input-file "$out/cert.pem"
              (lambda (p) (read-string 4000 p)))))
    (let ((resp (https-get "127.0.0.1" $tport "/health" ca)))
      (check resp "https-get failed")
      (check (= (http-status resp) 200) "https status")
      (check (jref (http-body resp) (quote tls) #f) "https body")
      (display "TLS-OK\n"))))
(run-cli)
EOF
  if (cd "$top" && $laco -o "$out/tls-cli.lef" "$out/tls-cli.scm") \
      > "$out/tls.compile" 2>&1; then
    python3 "$out/tls-srv.py" "$tport" "$out/cert.pem" "$out/key.pem" \
      > "$out/tls-srv.out" 2>&1 &
    tpid=$!
    sleep 0.3
    "$vm" "$out/tls-cli.lef" > "$out/tls-cli.out" 2>&1
    tcrc=$?
    if [ "$tcrc" = 0 ] && [ "$(tail -n 1 "$out/tls-cli.out")" = "TLS-OK" ]; then
      wait "$tpid"
      echo "PASS (1 passed, 0 failed)"
    else
      kill "$tpid" 2>/dev/null || true
      wait "$tpid" 2>/dev/null || true
      echo "FAIL (cli rc=$tcrc, see $out/tls-cli.out)"
      fail=1
    fi
  else
    echo "COMPILE FAIL (see $out/tls.compile)"
    fail=1
  fi
else
  echo "SKIP (openssl or python3 missing)"
fi

# Certified board module auto-sentinel test (must reject linux-host).
printf '%-20s ' "board-sentinel"
cat > "$out/board-check.scm" << 'EOF'
(import (scheme base)
        (animula board animula_alonzo@1.0.0))
(display led-blue)
(newline)
EOF
if (cd "$top" && $laco -o "$out/board-check.lef" "$out/board-check.scm") \
    > "$out/board-check.compile" 2>&1; then
  "$vm" "$out/board-check.lef" > "$out/board-check.out" 2>&1
  brc=$?
  if [ "$brc" != 0 ] && grep -q "board mismatch: expected animula_alonzo@1.0.0" "$out/board-check.out"; then
    echo "PASS (1 passed, 0 failed)"
  else
    echo "FAIL (rc=$brc, see $out/board-check.out)"
    cat "$out/board-check.out"
    fail=1
  fi
else
  echo "COMPILE FAIL (see $out/board-check.compile)"
  cat "$out/board-check.compile"
  fail=1
fi

# External debug info (-g) test: .lef must be byte-identical with/without -g,
# and runtime backtrace PCs must resolve inside <out>.lef.dbg.
printf '%-20s ' "debug-info"
cat > "$out/dbg-test.scm" << 'EOF'
(import (scheme base))
(define (boom x)
  (if (= x 0)
      (+ x "bad")
      (boom (- x 1))))
(define (mid x)
  (if (< x 0)
      (mid (+ x 1))
      (boom x)))
(mid 3)
EOF
if (cd "$top" && $laco -o "$out/dbg-no.lef" "$out/dbg-test.scm" && \
    $laco -g -o "$out/dbg-yes.lef" "$out/dbg-test.scm") \
    > "$out/dbg.compile" 2>&1; then
  if cmp -s "$out/dbg-no.lef" "$out/dbg-yes.lef" && \
     [ -f "$out/dbg-yes.lef.dbg" ] && \
     grep -q '"boom"' "$out/dbg-yes.lef.dbg" && \
     grep -q '"mid"' "$out/dbg-yes.lef.dbg"; then
    "$vm" "$out/dbg-yes.lef" > "$out/dbg.out" 2>&1
    if grep -q '^backtrace: [0-9]' "$out/dbg.out"; then
      bt_line=$(grep '^backtrace: ' "$out/dbg.out" | head -n 1 | sed 's/^backtrace: //')
      cat > "$out/resolve.scm" << 'GEOF'
(use-modules (ice-9 match) (srfi srfi-1))
(define (resolve fns pc)
  (let loop ((xs fns))
    (if (null? xs)
        #f
        (match (car xs)
          ((s e name _f _l)
           (if (and (<= s pc) (< pc e)) name (loop (cdr xs))))
          (_ (loop (cdr xs)))))))
(define (main args)
  (let* ((dbg (call-with-input-file (cadr args) read))
         (fns (match dbg (('lef-dbg ('version 1) ('files _ ...) ('fns fs ...)) fs)))
         (pcs (map string->number (cddr args)))
         (names (map (lambda (pc) (resolve fns pc)) pcs)))
    (unless (and (pair? names)
                 (equal? (car names) "boom")
                 (equal? (last names) "<main>"))
      (error "unexpected symbolized backtrace" pcs names fns))))
GEOF
      if guile --no-auto-compile -e main -s "$out/resolve.scm" "$out/dbg-yes.lef.dbg" $bt_line; then
        echo "PASS (1 passed, 0 failed)"
      else
        echo "FAIL (PC resolution mismatch, see $out/dbg.out and $out/dbg-yes.lef.dbg)"
        cat "$out/dbg.out"
        cat "$out/dbg-yes.lef.dbg"
        fail=1
      fi
    else
      echo "FAIL (missing backtrace line, see $out/dbg.out)"
      cat "$out/dbg.out"
      fail=1
    fi
  else
    echo "FAIL (.lef mismatch or .dbg incomplete, see $out/dbg-yes.lef.dbg)"
    fail=1
  fi
else
  echo "COMPILE FAIL (see $out/dbg.compile)"
  cat "$out/dbg.compile"
  fail=1
fi
exit $fail
