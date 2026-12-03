(import (chezscheme) (check))

(include "build/h2o/layout.ss")

(test "on x86-64 Linux the generated socket numbers and layouts are the ones its headers give"
  (when (eq? (machine-type) 'ta6le)
    (check-equal? '(2 10 1 #o2000000 2 1 1 2 2)
      (list af-inet af-inet6 sock-stream sock-cloexec f-setfd fd-cloexec sol-socket so-reuseaddr shut-rdwr))
    (check-equal? '(2 0 0 0 #f #f 16 2 4 28 2 8)
      (list sa-family-size sockaddr-family sockaddr-in-family sockaddr-in6-family sockaddr-in-length sockaddr-in6-length
            sockaddr-in-size sockaddr-in-port sockaddr-in-addr sockaddr-in6-size sockaddr-in6-port sockaddr-in6-addr))))

(test-exit)
