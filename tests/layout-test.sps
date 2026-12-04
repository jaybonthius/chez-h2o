(import (chezscheme) (check))

(include "build/h2o/layout.ss")

;; From each system's headers: af-inet, af-inet6, sock-stream, sock-cloexec,
;; f-setfd, fd-cloexec, sol-socket, so-reuseaddr and shut-rdwr; then
;; sa-family-size, the family's offset in sockaddr, sockaddr_in and
;; sockaddr_in6, the length byte's in each, and the sizes and port and
;; address offsets of sockaddr_in and sockaddr_in6.
(define layouts
  (let ([linux '((2 10 1 #o2000000 2 1 1 2 2) (2 0 0 0 #f #f 16 2 4 28 2 8))]
        [macos '((2 30 1 0 2 1 #xffff 4 2) (1 1 1 1 0 0 16 2 4 28 2 8))])
    `([ta6le . ,linux] [tarm64le . ,linux] [ta6osx . ,macos] [tarm64osx . ,macos])))

(test "the generated socket numbers and layouts are the ones each machine type's headers give"
  (let ([known (cond [(assq (machine-type) layouts) => cdr] [else #f])])
    (check known)
    (when known
      (check-equal? (car known)
        (list af-inet af-inet6 sock-stream sock-cloexec f-setfd fd-cloexec sol-socket so-reuseaddr shut-rdwr))
      (check-equal? (cadr known)
        (list sa-family-size sockaddr-family sockaddr-in-family sockaddr-in6-family sockaddr-in-length
              sockaddr-in6-length sockaddr-in-size sockaddr-in-port sockaddr-in-addr sockaddr-in6-size
              sockaddr-in6-port sockaddr-in6-addr)))))

(test-exit)
