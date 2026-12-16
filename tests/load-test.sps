(import (chezscheme) (test) (sqlite) (support))

(define system-sqlite-version
  (begin
    (load-shared-object
      (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx))
          "/usr/lib/libsqlite3.dylib"
          "libsqlite3.so.0"))
    (foreign-procedure "sqlite3_libversion" () string)))

(test "the library is SQLite 3.55.0, built with its fixed options"
  (check-equal? "3.55.0" (sqlite-version))
  (let* ([db (sqlite-open ":memory:")]
         [options (map (lambda (row) (vector-ref row 0)) (sqlite-rows db "PRAGMA compile_options"))])
    (for-each
      (lambda (option) (check (member option options)))
      '("THREADSAFE=1" "DEFAULT_MEMSTATUS=0" "ENABLE_API_ARMOR" "ENABLE_FTS4" "ENABLE_FTS5"
        "ENABLE_RTREE" "ENABLE_MATH_FUNCTIONS" "ENABLE_PERCENTILE" "ENABLE_STAT4"
        "ENABLE_DBSTAT_VTAB"))
    (check (not (member "USE_URI" options)))
    (check (not (exists (lambda (o) (and (fx>= (string-length o) 4) (string=? (substring o 0 4) "DQS="))) options)))
    (sqlite-close db)))

(test "another SQLite loaded in the process answers none of the library's calls"
  (check (string? (system-sqlite-version)))
  (let ([db (sqlite-open ":memory:")])
    (check-equal? "3.55.0" (sqlite-value db "SELECT sqlite_version()"))
    (sqlite-close db)))

(define linux? (memq (machine-type) '(ta6le tarm64le a6le arm64le)))

;; On Linux a library's calls to its own functions bind to a copy of them
;; already in the process's global scope, as a preloaded one is, unless the
;; library was linked to bind them to itself.
(test "a different SQLite preloaded into the process answers none of SQLite's own calls"
  (when linux?
    (let ([script (scratch-file "preload.ss")] [output (scratch-file "preload.out")])
      (call-with-output-file script
        (lambda (p)
          (write '(import (chezscheme) (sqlite)) p)
          (write '(let ([db (sqlite-open ":memory:")])
                    (sqlite-execute-script db
                      "CREATE VIRTUAL TABLE f USING fts5(body); INSERT INTO f VALUES ('hello world');")
                    (printf "~a ~a ~a\n" (sqlite-value db "SELECT sqlite_version()")
                      (sqlite-value db "SELECT count(*) FROM f WHERE f MATCH 'hello'")
                      (sqlite-value db "SELECT median(value) FROM json_each('[1,2,3]')"))
                    (sqlite-close db))
            p)))
      (check-equal? 0
        (system (format "LD_PRELOAD=libsqlite3.so.0 ~a --libdirs '~a' --script ~a > ~a 2>&1"
                  (getenv "SCHEME") (getenv "LIBDIRS") script output)))
      (check-equal? "3.55.0 1 2.0" (call-with-input-file output get-line)))))

(test "the features built in are there"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute-script db "CREATE VIRTUAL TABLE f USING fts5(body); INSERT INTO f VALUES ('hello world');")
    (check-equal? 1 (sqlite-value db "SELECT count(*) FROM f WHERE f MATCH 'hello'"))
    (sqlite-execute db "CREATE VIRTUAL TABLE r USING rtree(id, x0, x1)")
    (sqlite-execute db "CREATE VIRTUAL TABLE g USING fts4(body)")
    (check-equal? 1.0 (sqlite-value db "SELECT cos(0)"))
    (check-equal? 2.0 (sqlite-value db "SELECT median(value) FROM json_each('[1,2,3]')"))
    (check-equal? "{\"a\":1}" (sqlite-value db "SELECT json_object('a', 1)"))
    (sqlite-close db)))

(test "double-quoted text that names no column is a string, as SQLite's default"
  (let ([db (sqlite-open ":memory:")])
    (check-equal? "x" (sqlite-value db "SELECT \"x\""))
    (sqlite-close db)))
