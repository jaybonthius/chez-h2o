;; The binding calls the H2O a program is linked with, and a file's only
;; where there is none.
(import (chezscheme) (h2o ffi) (check))

(define (object-base address)
  (let ([info (make-bytevector 32 0)])
    ((foreign-procedure "dladdr" (uptr u8*) int) address info)
    (bytevector-u64-native-ref info 8)))

(define (in-program? name)
  (= (object-base (foreign-entry name)) (object-base (foreign-entry "(cs)load_shared_object"))))

(test "H2O is the program's own exactly when it is linked with it"
  (check (memq 'gzip built-in-encodings))
  (check-equal? (equal? (getenv "CHEZ_H2O_LINKED") "required") (in-program? "h2o_config_init")))

(test-exit)
