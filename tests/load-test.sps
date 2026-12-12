(import (chezscheme) (test) (sqlite))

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
