(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))

(test "a script runs each of its statements in order"
  (sqlite-execute-script db "CREATE TABLE t(a); INSERT INTO t VALUES (1); INSERT INTO t VALUES (2); SELECT * FROM t; UPDATE t SET a = a * 10")
  (check-equal? '(#(10) #(20)) (sqlite-rows db "SELECT a FROM t ORDER BY a")))

(test "empty statements, comments and spaces in a script do nothing"
  (sqlite-execute-script db "")
  (sqlite-execute-script db "   ;;  ")
  (sqlite-execute-script db "-- a comment\n/* another */ ; INSERT INTO t VALUES (3); -- the end")
  (check-equal? 3 (sqlite-value db "SELECT count(*) FROM t")))

(test "a failing statement stops the script, with what ran before kept"
  (let ([c (guard (c [(sqlite-error? c) c])
             (sqlite-execute-script db "INSERT INTO t VALUES (4); INSERT INTO nowhere VALUES (5); INSERT INTO t VALUES (6)"))])
    (check (sqlite-error? c))
    (check-equal? 1 (sqlite-error-code c))
    (check-equal? #f (sqlite-error-offset c))
    (check-equal? "no such table: nowhere" (condition-message c)))
  (check-equal? '(#(3) #(4) #(10) #(20)) (sqlite-rows db "SELECT a FROM t ORDER BY a")))

(test "an error's offset counts characters of the whole script"
  (let ([c (guard (c [(sqlite-error? c) c])
             (sqlite-execute-script db "SELECT 'été'; SELECT 'ü' FRM t"))])
    (check-equal? 29 (sqlite-error-offset c))))

(test "a statement is one statement of SQL"
  (check-raises assertion-violation? (sqlite-prepare db "SELECT 1; SELECT 2"))
  (check-raises assertion-violation? (sqlite-rows db "SELECT 1; SELECT 2"))
  (check-raises assertion-violation? (sqlite-prepare db ""))
  (check-raises assertion-violation? (sqlite-prepare db "-- nothing"))
  (check-equal? 1 (sqlite-value db "SELECT 1; -- trailing comment"))
  (check-equal? 1 (sqlite-value db "SELECT 1;;  ;"))
  (check-raises sqlite-error? (sqlite-prepare db "SELECT 1; SELECT FRM")))

(test "a script of 10,000 statements in a mutable string runs in linear time"
  (let ([script (call-with-string-output-port
                  (lambda (p)
                    (put-string p "CREATE TABLE many(a);\n")
                    (do ([i 0 (fx+ i 1)]) ((fx= i 10000))
                      (put-string p (format "INSERT INTO many VALUES (~a);\n" i)))))]
        [start (now)])
    (sqlite-execute-script db script)
    (check (< (milliseconds-since start) 3000))
    (check-equal? 10000 (sqlite-value db "SELECT count(*) FROM many"))))

(test "SQL text cannot hold NUL, which would end it early"
  (check-raises assertion-violation? (sqlite-execute-script db "SELECT 1;\x0;DROP TABLE t"))
  (check-raises assertion-violation? (sqlite-value db "SELECT 1\x0;")))

(sqlite-close db)
