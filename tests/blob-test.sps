(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))
(sqlite-execute-script db "CREATE TABLE t(id INTEGER PRIMARY KEY, b BLOB, s TEXT); INSERT INTO t VALUES (1, zeroblob(100), 'text');")

(test "a blob is read and written in place by offset"
  (let ([b (sqlite-open-blob db "t" "b" 1)])
    (check (sqlite-blob? b))
    (check-equal? 100 (sqlite-blob-size b))
    (sqlite-blob-write! b 10 #vu8(1 2 3))
    (check-equal? #vu8(0 1 2 3 0) (sqlite-blob-read b 9 5))
    (check-equal? #vu8() (sqlite-blob-read b 100 0))
    (sqlite-blob-close b)
    (sqlite-blob-close b))
  (check-equal? #vu8(1 2 3) (sqlite-value db "SELECT substr(b, 11, 3) FROM t")))

(test "reads and writes stay inside the blob"
  (let ([b (sqlite-open-blob db "t" "b" 1)])
    (check-raises assertion-violation? (sqlite-blob-read b 99 2))
    (check-raises assertion-violation? (sqlite-blob-write! b 98 #vu8(1 2 3)))
    (check-raises assertion-violation? (sqlite-blob-read b -1 1))
    (check-raises assertion-violation? (sqlite-blob-read b 0 (expt 2 40)))
    (check-raises assertion-violation? (sqlite-blob-write! b 0 "text"))
    (sqlite-blob-close b)
    (check-raises assertion-violation? (sqlite-blob-read b 0 1))
    (check-raises assertion-violation? (sqlite-blob-size b))))

(test "a read-only blob refuses writes"
  (let ([b (sqlite-open-blob db "t" "b" 1 (sqlite-blob-options read-only))])
    (check-raises (sqlite-error-with-code? 8) (sqlite-blob-write! b 0 #vu8(1)))
    (check-equal? #vu8(0) (sqlite-blob-read b 0 1))
    (sqlite-blob-close b)))

(test "a blob whose row changes is aborted"
  (let ([b (sqlite-open-blob db "t" "b" 1)])
    (sqlite-execute db "UPDATE t SET b = zeroblob(100) WHERE id = 1")
    (check-raises (sqlite-error-with-code? 4) (sqlite-blob-read b 0 1))
    (sqlite-blob-close b)))

(test "opening a missing row, column or table fails"
  (check-raises sqlite-error? (sqlite-open-blob db "t" "b" 2))
  (check-raises sqlite-error? (sqlite-open-blob db "t" "missing" 1))
  (check-raises sqlite-error? (sqlite-open-blob db "nowhere" "b" 1))
  (check-raises sqlite-error? (sqlite-open-blob db "t" "b" 1 (sqlite-blob-options) "aux"))
  (check-raises assertion-violation? (sqlite-open-blob db "t" "b" 1.5)))

(test "a blob in an attached database is opened by the database's name, given last"
  (sqlite-execute-script db "ATTACH ':memory:' AS aux; CREATE TABLE aux.t(b); INSERT INTO aux.t VALUES (x'0102');")
  (let ([b (sqlite-open-blob db "t" "b" 1 (sqlite-blob-options read-only) "aux")])
    (check-equal? #vu8(1 2) (sqlite-blob-read b 0 2))
    (sqlite-blob-close b))
  (sqlite-execute db "DETACH aux"))

(test "a blob of 64 MB is written and read whole"
  (let ([big (make-bytevector (* 64 1024 1024) 7)])
    (bytevector-u8-set! big (- (bytevector-length big) 1) 9)
    (sqlite-execute db "INSERT INTO t(id, b) VALUES (2, zeroblob(?))" (bytevector-length big))
    (let ([b (sqlite-open-blob db "t" "b" 2)])
      (sqlite-blob-write! b 0 big)
      (check (bytevector=? big (sqlite-blob-read b 0 (bytevector-length big))))
      (sqlite-blob-close b))
    (check (bytevector=? big (sqlite-value db "SELECT b FROM t WHERE id = 2")))
    (check (bytevector=? big (sqlite-value db "SELECT ?" big)))
    (let ([text (make-string (* 16 1024 1024) #\x3B1)])
      (check (string=? text (sqlite-value db "SELECT ?" text))))))

(test "a blob outlives its connection's close only to be closed"
  (let* ([d (sqlite-open ":memory:")])
    (sqlite-execute-script d "CREATE TABLE t(b); INSERT INTO t VALUES (x'00');")
    (let ([b (sqlite-open-blob d "t" "b" 1)])
      (sqlite-close d)
      (check-raises assertion-violation? (sqlite-blob-read b 0 1))
      (sqlite-blob-close b))))

(sqlite-close db)
