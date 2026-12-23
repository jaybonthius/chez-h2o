(import (chezscheme) (check) (support) (h2o))

(define clients (make-log))

(define (hosts)
  (list (make-host '("localhost")
          (list (route "/" (handler (lambda (r)
                                      (log! clients (cons (request-client-address r) (request-client-port r)))
                                      (response 200 '() (request-authority r)))))))))

(define (start path . mode)
  (start-server (list (apply unix-listener path mode)) (hosts) (server-options [workers 1])))

(define (ask path) (curl "--unix-socket" path "http://localhost/"))
(define (answers? path) (equal? "localhost" (reply-body (ask path))))

(define (message thunk)
  (guard (c [(message-condition? c) (apply format (condition-message c) (condition-irritants c))])
    (server-stop! (thunk))
    #f))

(define (socket-left-behind! path)
  (run "python3" "-c" "import socket, sys; socket.socket(socket.AF_UNIX).bind(sys.argv[1])" path))

(define (path name) (string-append scratch "/" name))

(test "a server answers on a socket file and removes it when it stops"
  (let* ([file (path "a.sock")] [server (start file)])
    (check-equal? #o600 (get-mode file #f))
    (check (answers? file))
    (check-equal? '((#f . #f)) (log-items clients))
    (server-stop! server)
    (check (not (file-exists? file #f)))))

(test "the file has the mode asked for, whatever the umask"
  (let* ([file (path "mode.sock")] [server (start file #o666)])
    (check-equal? #o666 (get-mode file #f))
    (server-stop! server)))

(test "a server listens on a port and a file at once"
  (let* ([file (path "both.sock")]
         [server (start-server (list (http-listener "127.0.0.1" 18491) (unix-listener file)) (hosts))])
    (check (answers? file))
    (check-equal? 200 (reply-status (curl "http://127.0.0.1:18491/")))
    (server-stop! server)
    (check (not (file-exists? file #f)))))

(test "a socket file whose server has gone is replaced"
  (let ([file (path "stale.sock")])
    (socket-left-behind! file)
    (check (file-exists? file #f))
    (let ([server (start file)])
      (check (answers? file))
      (server-stop! server))))

(test "a second server is refused, and the first goes on"
  (let* ([file (path "taken.sock")] [server (start file)])
    (check-equal? (format "another server listens on ~a" file) (message (lambda () (start file))))
    (check (answers? file))
    (server-stop! server)))

(test "a file, a folder or a link is left alone"
  (let ([file (path "notes.txt")] [link (path "link.sock")] [target (path "target.sock")])
    (write-file! file (string->utf8 "notes"))
    (check-equal? (format "~a is not a socket, so it is left alone" file) (message (lambda () (start file))))
    (check-equal? "notes" (read-text file))
    (check-equal? (format "~a is not a socket, so it is left alone" scratch) (message (lambda () (start scratch))))
    (socket-left-behind! target)
    (run "ln" "-s" "target.sock" link)
    (check-equal? (format "~a is not a socket, so it is left alone" link) (message (lambda () (start link))))
    (check (file-exists? target #f))))

(test "stopping leaves a file that has taken the socket's place"
  (let* ([file (path "replaced.sock")] [server (start file)])
    (delete-file file)
    (write-file! file (string->utf8 "mine"))
    (server-stop! server)
    (check-equal? "mine" (read-text file))))

(test "a server waits while another looks at a file of its folder"
  (let* ([folder (path "locked")] [held (string-append folder "/held")])
    (make-directories! folder)
    (let ([holder (in-background
                    (lambda ()
                      (run "python3" "-c"
                        (string-append "import fcntl, os, sys, time; fcntl.flock(os.open(sys.argv[1], os.O_RDONLY), fcntl.LOCK_EX); "
                          "open(sys.argv[2], 'w').close(); time.sleep(0.5); os.remove(sys.argv[2])")
                        folder held)))])
      (check (wait-until 5000 (lambda () (file-exists? held))))
      (let ([server (start (string-append folder "/a.sock"))])
        (check (not (file-exists? held)))
        (holder)
        (server-stop! server)))))

(test "a start says so when another program keeps the folder's lock"
  (let* ([folder (path "kept")] [held (string-append folder "/held")])
    (make-directories! folder)
    (let ([holder (in-background
                    (lambda ()
                      (run "python3" "-c"
                        (string-append "import fcntl, os, sys, time; fcntl.flock(os.open(sys.argv[1], os.O_RDONLY), fcntl.LOCK_EX); "
                          "open(sys.argv[2], 'w').close()\nwhile os.path.exists(sys.argv[2]): time.sleep(0.01)")
                        folder held)))])
      (check (wait-until 5000 (lambda () (file-exists? held))))
      (check-equal? (format "another program holds a lock on the folder ~a" folder)
        (message (lambda () (start (string-append folder "/a.sock")))))
      (delete-file held)
      (holder))))

(test "of servers starting at once on one stale file, one listens"
  (do ([round 0 (+ round 1)]) ((= round 5))
    (let ([file (path (format "race-~a.sock" round))])
      (socket-left-behind! file)
      (let* ([results (map (lambda (wait) (wait))
                        (map (lambda (i)
                               (in-background (lambda () (guard (c [#t 'refused]) (start file)))))
                             (iota 6)))]
             [servers (filter server? results)])
        (check-equal? 1 (length servers))
        (check (answers? file))
        (for-each server-stop! servers)))))

(test "a missing folder and a path too long are told apart"
  (check (string-contains? (message (lambda () (start (path "none/a.sock")))) "cannot open the folder"))
  (check (string-contains? (message (lambda () (start (path (make-string 120 #\a))))) "is too long for a socket file")))

(test "a listener's arguments are checked"
  (check-raises assertion-violation? (unix-listener ""))
  (check-raises assertion-violation? (unix-listener 'a))
  (check-raises assertion-violation? (unix-listener "a\x0;b"))
  (check-raises assertion-violation? (unix-listener "a" #o1000)))

(test-exit)
