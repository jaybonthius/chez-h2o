(import (chezscheme) (check))

(include "src/h2o/build/h2o/layout.ss")

;; From each system's headers: af-inet, af-inet6, sock-stream, sock-cloexec,
;; f-setfd, fd-cloexec, sol-socket, so-reuseaddr and shut-rdwr; then
;; sa-family-size, the family's offset in sockaddr, sockaddr_in and
;; sockaddr_in6, the length byte's in each, and the sizes and port and
;; address offsets of sockaddr_in and sockaddr_in6; then for a socket file
;; af-unix, o-nonblock, o-cloexec, lock-ex, lock-nb, ewouldblock and
;; econnrefused, and the size, family, length byte and path of sockaddr_un; then the size of struct stat,
;; the offset and size of its device and mode, and the offset of its inode.
(define layouts
  (let ([linux '((2 10 1 #o2000000 2 1 1 2 2) (2 0 0 0 #f #f 16 2 4 28 2 8)
                 (1 #o4000 #o2000000 2 4 11 111 110 0 #f 2))]
        [macos '((2 30 1 0 2 1 #xffff 4 2) (1 1 1 1 0 0 16 2 4 28 2 8)
                 (1 4 #x1000000 2 4 35 61 106 1 0 2))])
    `([ta6le ,@linux (144 0 8 24 4 8)] [tarm64le ,@linux (128 0 8 16 4 8)]
      [ta6osx ,@macos (144 0 4 4 2 8)] [tarm64osx ,@macos (144 0 4 4 2 8)])))

(test "the generated socket numbers and layouts are the ones each machine type's headers give"
  (let ([known (cond [(assq (machine-type) layouts) => cdr] [else #f])])
    (check known)
    (when known
      (check-equal? (car known)
        (list af-inet af-inet6 sock-stream sock-cloexec f-setfd fd-cloexec sol-socket so-reuseaddr shut-rdwr))
      (check-equal? (cadr known)
        (list sa-family-size sockaddr-family sockaddr-in-family sockaddr-in6-family sockaddr-in-length
              sockaddr-in6-length sockaddr-in-size sockaddr-in-port sockaddr-in-addr sockaddr-in6-size
              sockaddr-in6-port sockaddr-in6-addr))
      (check-equal? (caddr known)
        (list af-unix o-nonblock o-cloexec lock-ex lock-nb ewouldblock econnrefused
              sockaddr-un-size sockaddr-un-family sockaddr-un-length sockaddr-un-path))
      (check-equal? (cadddr known)
        (list stat-size stat-dev stat-dev-size stat-mode stat-mode-size stat-ino)))))

(test-exit)
