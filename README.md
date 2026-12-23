# chez-h2o

An HTTP server library for threaded Chez Scheme 10.4.1 or later, built on the H2O HTTP server library. H2O does the protocol work in C (HTTP/1.1, HTTP/2 over TLS, static files, compression) on one event-loop thread; handlers are Scheme procedures that run on worker threads or on the loop thread and return response values, and server-sent event streams can be fed from any thread. The library also reads URL-encoded and multipart forms, cookies and HTTP dates.

```scheme
(import (chezscheme) (h2o))

(define clients-mutex (make-mutex))
(define clients '())

(define (home request)
  (response 200 '(("content-type" . "text/html; charset=utf-8"))
    "<form method=post action=/click><input name=note><button>Send</button></form>"))

(define (click request)
  (let ([event (format "data: ~a\n\n" (cdr (assoc "note" (request-form request))))])
    (for-each (lambda (stream) (stream-send! stream event))
      (with-mutex clients-mutex clients)))
  (response 303 '(("location" . "/")) ""))

(define (events request)
  (letrec ([stream (make-stream
                     (lambda ()
                       (with-mutex clients-mutex (set! clients (remq stream clients)))))])
    (with-mutex clients-mutex (set! clients (cons stream clients)))
    (stream-response 200 '(("content-type" . "text/event-stream")) stream)))

(define server
  (start-server
    (list (http-listener "127.0.0.1" 8080))
    (list (make-host '("127.0.0.1:8080" "localhost:8080")
            (list (route "/" (files "public") (handler home))
                  (route "/click" (handler click))
                  (route "/events" (loop-handler events) (compress)))))
    (server-options [workers 8] [strict-hosts #t])))
```

`files` serves `public/` with its precompressed `.br`, `.zst` and `.gz` variants and passes a missing file on to `home`. Each handler returns a `response` or a `stream-response`; a stream can be sent to from any thread, and belongs to one response. `(server-stop! server)`, from any thread that is not one of the server's, drains the server and joins its threads.

## Building

The build needs threaded Chez Scheme 10.4.1 or later and, from the system: C and C++ compilers, CMake 3.13, pkg-config, and the development files of OpenSSL, zlib, brotli and zstd (`CMAKE_OPTIONS="-DWITH_BROTLI=OFF -DWITH_ZSTD=OFF"` builds without the last two: responses are then compressed with gzip alone); on macOS, Homebrew's `cmake`, `pkg-config`, `openssl@3`, `brotli` and `zstd`. H2O is a git submodule, so clone with `--recursive`.

```sh
git clone --recursive <this repository>
make SCHEME=/path/to/chez-10.4.1/scheme build
make SCHEME=/path/to/chez-10.4.1/scheme test
make SCHEME=/path/to/chez-10.4.1/scheme bench
```

`CAP` prefixes every build, test and benchmark process, for example `CAP="systemd-run --user --scope -q -p MemoryMax=8G"`. The tests need a `curl` that decodes brotli and zstd (on macOS, Homebrew's `curl`: macOS's own decodes neither), `openssl` and `python3`.

Programs import `(h2o)` with `--libdirs /path/to/chez-h2o/src::/path/to/chez-h2o/build/obj/src`. The library loads H2O from `h2o/build/h2o` in the library directory it is found in, beside its source, so a checkout can be moved; a program linked with H2O needs no file.

`make static` builds `build/static/libh2o-evloop.a`, for a program that links H2O, with OpenSSL's libssl and libcrypto and zlib. `CC` and `CFLAGS` choose the compiler, and `STATIC_CMAKE_OPTIONS` the rest: another system and its OpenSSL, or `-DWITH_BROTLI=OFF -DWITH_ZSTD=OFF`. It first builds H2O for the system it runs on, whose numbers the compiled Scheme holds, and fails if one of them differs on the other system. The program must keep H2O's names where `dlsym` finds them: `-rdynamic` and `--whole-archive` on Linux, `-force_load` on macOS, and no `strip` that removes them. `make test-static` links such a Chez, without brotli and zstd, and runs the tests on it.

## API

| Form | What it does |
|---|---|
| `(start-server listeners hosts [options])`, `(server-stop! server)` | start a server; drain it, wait for running handlers up to `shutdown-timeout`, and join its threads |
| `(server-options [name value] ...)` | `workers`, `strict-hosts`, `on-error`, `shutdown-timeout`, `max-request-body-size`, `max-stream-buffer`, and H2O's timeouts and HTTP/2 limits; an unknown name fails to compile |
| `(http-listener address port)`, `(https-listener address port certificate key)` | where to listen |
| `(unix-listener path [mode])` | a listener on a socket file, for programs on the same machine that can open it; `mode` is the file's, `#o600` by default. The folder must exist and the path fit the system's limit, 107 bytes on Linux and 103 on macOS, as given: a relative path can reach what a longer one cannot. A socket file left by a server that has gone is replaced; one a server listens on, or anything that is not a socket, is an error. The file is removed when the server stops. A start waits up to 2 seconds for a lock on the folder, which another server starting there holds for a moment |
| `(make-host names routes)`, `(route path item ...)` | hosts and path prefixes |
| `(handler proc)`, `(streaming-handler proc)`, `(loop-handler proc)` | a procedure on a worker with the whole body, on a worker reading the body from a port, or on the loop thread |
| `(files directory)`, `(compress [encodings [qualities]])`, `(max-age seconds)` | static files with precompressed variants; gzip, br and zstd; `Cache-Control` |
| `(encodings name ...)`, `(qualities [name quality] ...)` | which of `zstd`, `br` and `gzip` to use, in order of preference: a handler's response is compressed with the first one the client accepts, and `(compress)` means `(encodings zstd br gzip)`; a quality per encoding (zstd 1–22, default 3; br 0–11, default 1; gzip 1–9, default 1), for example `(compress (encodings zstd br gzip) (qualities [br 5]))` |
| `request-method`, `request-path`, `request-query`, `request-header`, `request-body`, `request-body-port`, `request-cookies`, `request-form`, `request-uploads`, … | what a handler receives; `request-client-address` and `request-client-port` are `#f` over a socket file |
| `(response status headers body)`, `(stream-response status headers stream)`, `(send-early-hints! request headers)` | what a handler returns, and 103 responses before it |
| `(make-stream [on-close])`, `stream-send!`, `stream-close!`, `stream-open?` | event streams, written from any thread |
| `set-cookie-header`, `time->http-date`, `http-date->time`, `query->alist`, `percent-encode`, … | helpers that need no server |

An `Accept-Encoding` element counts only as a bare name, as H2O reads it: `br;q=0` is not accepted, and neither is `br;q=0.5`; `*` is ignored. Files served by `files` keep H2O's own order, br, then zstd, then gzip, for precompressed variants and for compression as they are sent.

H2O accepts some framing that RFC 9112 forbids (two `Host` or `Content-Length` headers, bare LF line ends); run it behind a front end that normalises them where that matters.
