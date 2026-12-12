(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))

(define (error-of thunk)
  (guard (c [(sqlite-error? c) c]) (thunk) #f))

(sqlite-execute-script db "
  PRAGMA foreign_keys = ON;
  CREATE TABLE p(id INTEGER PRIMARY KEY, u UNIQUE, n NOT NULL DEFAULT 0, c CHECK (c > 0));
  CREATE TABLE f(p REFERENCES p(id));
  CREATE TABLE s(i INTEGER) STRICT;
  INSERT INTO p(id, u, c) VALUES (1, 'a', 1);")

(test "constraint failures carry SQLite's extended codes"
  (for-each
    (lambda (sql code)
      (let ([c (error-of (lambda () (sqlite-execute db sql)))])
        (check-equal? code (and c (sqlite-error-code c)))
        (check (sqlite-constraint-error? c))
        (check (not (sqlite-busy-error? c)))))
    '("INSERT INTO p(id, u, c) VALUES (2, 'a', 1)"
      "INSERT INTO p(id, u, c) VALUES (1, 'b', 1)"
      "INSERT INTO p(id, u, n, c) VALUES (3, 'c', NULL, 1)"
      "INSERT INTO p(id, u, c) VALUES (4, 'd', 0)"
      "INSERT INTO f VALUES (99)"
      "INSERT INTO s VALUES ('text')")
    '(2067 1555 1299 275 787 3091)))

(test "an error is an &error with the procedure, SQLite's message and the SQL"
  (let ([c (error-of (lambda () (sqlite-rows db "SELECT * FROM p WHERE")))])
    (check (error? c))
    (check-equal? 'sqlite-rows (condition-who c))
    (check-equal? "incomplete input" (condition-message c))
    (check-equal? '("SELECT * FROM p WHERE") (condition-irritants c))
    (check-equal? 1 (sqlite-error-code c))))

(test "a syntax error gives its offset in characters"
  (let ([c (error-of (lambda () (sqlite-prepare db "SELECT 'ñ', x FROM p WHEER 1")))])
    (check-equal? 1 (sqlite-error-code c))
    (check-equal? "near \"1\": syntax error" (condition-message c))
    (check-equal? 27 (sqlite-error-offset c)))
  (let ([c (error-of (lambda () (sqlite-prepare db "SELECT missing FROM p")))])
    (check-equal? "no such column: missing" (condition-message c))
    (check-equal? 7 (sqlite-error-offset c))))

(test "text and blobs past SQLite's length limit fail as too big"
  (sqlite-set-limit! db (sqlite-limit-name length) 100)
  (check-raises (sqlite-error-with-code? 18) (sqlite-value db "SELECT ? AS long" (make-string 101 #\a)))
  (check-raises (sqlite-error-with-code? 18) (sqlite-value db "SELECT ? AS long" (make-bytevector 101 0)))
  (check-raises (sqlite-error-with-code? 18) (sqlite-value db "SELECT zeroblob(101)"))
  (check-equal? 100 (string-length (sqlite-value db "SELECT ? AS long" (make-string 100 #\a))))
  (sqlite-set-limit! db (sqlite-limit-name length) 1000000000))

(test "a write through a read-only connection fails as read-only"
  (let ([path (scratch-file "errors-read-only.db")])
    (let ([w (sqlite-open path)])
      (sqlite-execute db "SELECT 1")
      (sqlite-execute w "CREATE TABLE t(a)")
      (sqlite-close w))
    (let ([r (sqlite-open path (sqlite-open-options read-only))])
      (check-raises (sqlite-error-with-code? 8) (sqlite-execute r "INSERT INTO t VALUES (1)"))
      (check-equal? 0 (sqlite-value r "SELECT count(*) FROM t"))
      (sqlite-close r))))

(test "a file that is not a database fails when first read"
  (let ([path (scratch-file "errors-not-a-database.db")])
    (call-with-port (open-file-output-port path (file-options no-fail))
      (lambda (p) (put-bytevector p (make-bytevector 4096 7))))
    (let ([d (sqlite-open path)])
      (let ([c (error-of (lambda () (sqlite-value d "SELECT count(*) FROM sqlite_schema")))])
        (check-equal? 26 (sqlite-error-code c))
        (check-equal? "file is not a database" (condition-message c)))
      (check-raises (sqlite-error-with-code? 26) (sqlite-execute-script d "CREATE TABLE t(a)"))
      (sqlite-close d))))

(test "a file that cannot be opened fails at open"
  (let ([c (error-of (lambda () (sqlite-open "build/scratch/no-such-directory/x.db")))])
    (check-equal? 14 (sqlite-error-code c))
    (check-equal? 'sqlite-open (condition-who c))
    (check-equal? '("build/scratch/no-such-directory/x.db") (condition-irritants c))))

(test "an error leaves the connection usable"
  (check-equal? 1 (sqlite-value db "SELECT count(*) FROM p")))

(sqlite-close db)
