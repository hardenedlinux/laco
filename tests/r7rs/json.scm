;; (animula json) serialization and parsing tests.
(import (scheme base) (animula json) (chibi test))

(define (run-tests)
  (test-begin "animula json")

  (test "null" (json-stringify (quote null)))
  (test "true" (json-stringify #t))
  (test "false" (json-stringify #f))
  (test "0" (json-stringify 0))
  (test "42" (json-stringify 42))
  (test "-17" (json-stringify -17))
  (test "\"hi\\n\\\"ok\\\"\"" (json-stringify "hi\n\"ok\""))
  (test "[]" (json-stringify (vector)))
  (test "[1,true,\"a\",null]" (json-stringify (vector 1 #t "a" (quote null))))
  (test "{\"t\":25,\"ok\":true}"
        (json-stringify (list (cons "t" 25) (cons "ok" #t))))

  (test (quote null) (json-parse " null "))
  (test #t (json-parse "true"))
  (test #f (json-parse "false"))
  (test 0 (json-parse "0"))
  (test -123 (json-parse " -123 "))
  (test "hi\n\"ok\"\t\\" (json-parse "\"hi\\n\\\"ok\\\"\\t\\\\\""))
  (test (vector 1 2 3) (json-parse "[1, 2, 3]"))

  (let ((obj (json-parse " { \"temp\" : 25 , \"msg\" : \"ok\" , \"arr\" : [ -1 , true , null ] } ")))
    (test 25 (json-ref obj "temp" -1))
    (test "ok" (json-ref obj "msg" ""))
    (test "def" (json-ref obj "missing" "def"))
    (test (vector -1 #t (quote null)) (json-ref obj "arr" #f)))

  (test #f (json-parse "{bad"))
  (test #f (json-parse "123 trailing"))
  ;; Bounded nesting depth (max 16): rejects malicious deep payloads without stack overflow.
  (test #f (json-parse "[[[[[[[[[[[[[[[[[1]]]]]]]]]]]]]]]]]"))

  (test-end))

(run-tests)
