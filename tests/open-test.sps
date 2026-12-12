(import (chezscheme) (test) (sqlite) (support))

(test "a file is made by default, and opened again with its contents"
  (let ([path (scratch-file "open-default.db")])
    (let ([db (sqlite-open path)])
      (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1)")
      (sqlite-close db))
    (check (file-exists? path))
    (let ([db (sqlite-open path (sqlite-open-options read-write))])
      (check-equal? 1 (sqlite-value db "SELECT a FROM t"))
      (sqlite-close db))))

(test "without create, a missing file cannot be opened"
  (let ([path (scratch-file "open-missing.db")])
    (check-raises (sqlite-error-with-code? 14) (sqlite-open path (sqlite-open-options read-write)))
    (check-raises (sqlite-error-with-code? 14) (sqlite-open path (sqlite-open-options read-only)))
    (check (not (file-exists? path)))))

(test "only read-only, read-write, or read-write with create are allowed"
  (for-each
    (lambda (options)
      (check-raises assertion-violation? (sqlite-open ":memory:" options)))
    (list (sqlite-open-options) (sqlite-open-options create) (sqlite-open-options read-only read-write)
          (sqlite-open-options read-only create) (sqlite-open-options uri)))
  (check-raises assertion-violation? (sqlite-open ":memory:" '(read-write)))
  (check-raises assertion-violation? (sqlite-open 'memory))
  (check-raises assertion-violation? (sqlite-open "a\x0;b")))

(test "a file name is a URI only with the uri option"
  (let ([path (scratch-file "open-uri.db")])
    (let ([db (sqlite-open path)])
      (sqlite-execute db "CREATE TABLE t(a)")
      (sqlite-close db))
    (let ([db (sqlite-open (string-append "file:" path "?mode=ro")
                (sqlite-open-options read-write create uri))])
      (check-raises (sqlite-error-with-code? 8) (sqlite-execute db "INSERT INTO t VALUES (1)"))
      (sqlite-close db))
    (let ([db (sqlite-open "file:open-uri.db?mode=ro")])
      (sqlite-close db))
    (check (file-exists? "file:open-uri.db?mode=ro"))
    (delete-file "file:open-uri.db?mode=ro")))

(test "connections to one named in-memory database share it through a URI"
  (let ([a (sqlite-open "file:shared?mode=memory&cache=shared" (sqlite-open-options read-write create uri))]
        [b (sqlite-open "file:shared?mode=memory&cache=shared" (sqlite-open-options read-write create uri))])
    (sqlite-execute a "CREATE TABLE t(a)")
    (check-equal? 0 (sqlite-value b "SELECT count(*) FROM t"))
    (sqlite-close a)
    (sqlite-close b)))

(test "the memory option keeps a named database in memory"
  (let ([db (sqlite-open "open-memory.db" (sqlite-open-options read-write create memory))])
    (sqlite-execute db "CREATE TABLE t(a)")
    (sqlite-close db)
    (check (not (file-exists? "open-memory.db")))))

(test "the empty name opens a private temporary database, and :memory: one in memory"
  (for-each
    (lambda (name)
      (let ([a (sqlite-open name)] [b (sqlite-open name)])
        (sqlite-execute a "CREATE TABLE t(a)")
        (check-equal? 0 (sqlite-value b "SELECT count(*) FROM sqlite_schema"))
        (sqlite-close a)
        (sqlite-close b)))
    '("" ":memory:")))

(test "no-follow refuses a symbolic link"
  (let ([path (scratch-file "open-target.db")] [link (scratch-file "open-link.db")])
    (sqlite-close (sqlite-open path))
    (system (format "ln -s open-target.db ~a" link))
    (check-raises (sqlite-error-with-code? 1550)
      (sqlite-open link (sqlite-open-options read-write create no-follow)))
    (sqlite-close (sqlite-open link))))

(test "closing twice is allowed, and a closed connection refuses everything else"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-close db)
    (sqlite-close db)
    (for-each
      (lambda (thunk) (check-raises assertion-violation? (thunk)))
      (list (lambda () (sqlite-execute db "SELECT 1"))
            (lambda () (sqlite-execute-script db "SELECT 1"))
            (lambda () (sqlite-prepare db "SELECT 1"))
            (lambda () (sqlite-changes db))
            (lambda () (sqlite-autocommit? db))
            (lambda () (sqlite-set-busy-timeout! db 10))
            (lambda () (sqlite-create-function! db "f" 0 (lambda () 1)))
            (lambda () (sqlite-call-with-transaction db (lambda () 1)))))
    (sqlite-interrupt db)))
