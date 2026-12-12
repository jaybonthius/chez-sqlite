(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))

(test "anonymous parameters bind by position"
  (check-equal? '#(1 "two" 3.0) (sqlite-row db "SELECT ?, ?, ?" 1 "two" 3.0)))

(test "numbered parameters bind by their number, and repeats take one value"
  (check-equal? '#(2 1 2) (sqlite-row db "SELECT ?2, ?1, ?2" 1 2))
  (check-equal? '#(3 #f) (sqlite-row db "SELECT ?3, ?2" 1 #f 3)))

(test "named parameters bind by name with any of SQLite's prefixes"
  (check-equal? '#(1 2 3)
    (sqlite-row db "SELECT :a, @b, $c" '(":a" . 1) '("@b" . 2) '("$c" . 3)))
  (check-equal? '#(2 1)
    (sqlite-row db "SELECT :b, :a" '(":a" . 1) '(":b" . 2)))
  (check-equal? '#(5 5) (sqlite-row db "SELECT :x, :x" '(":x" . 5))))

(test "named parameters are also numbered, in order of first appearance"
  (check-equal? '#(1 2 1) (sqlite-row db "SELECT :a, :b, :a" 1 2)))

(test "the number of values must be the number of parameters"
  (check-raises assertion-violation? (sqlite-row db "SELECT ?, ?" 1))
  (check-raises assertion-violation? (sqlite-row db "SELECT ?" 1 2))
  (check-raises assertion-violation? (sqlite-row db "SELECT 1" 1))
  (check-raises assertion-violation? (sqlite-row db "SELECT ?3" 1 2)))

(test "every named parameter must be given once, and only those the statement has"
  (check-raises assertion-violation? (sqlite-row db "SELECT :a, :b" '(":a" . 1)))
  (check-raises assertion-violation? (sqlite-row db "SELECT :a" '(":a" . 1) '(":b" . 2)))
  (check-raises assertion-violation? (sqlite-row db "SELECT :a" '("a" . 1)))
  (check-raises assertion-violation? (sqlite-row db "SELECT :a" '(":a" . 1) '(":a" . 1)))
  (check-raises assertion-violation? (sqlite-row db "SELECT :a, ?" '(":a" . 1))))

(test "values and named pairs do not mix"
  (check-raises assertion-violation? (sqlite-row db "SELECT :a, :b" '(":a" . 1) 2))
  (check-raises assertion-violation? (sqlite-row db "SELECT :a, :b" 1 '(":b" . 2))))

(test "a parameter left unbound is NULL"
  (let ([s (sqlite-prepare db "SELECT ?, :a")])
    (check (sqlite-step s))
    (check-equal? #f (sqlite-column-ref s 0))
    (check-equal? #f (sqlite-column-ref s 1))
    (sqlite-finalize s)))

(test "binding a statement resets it and replaces every earlier value"
  (let ([s (sqlite-prepare db "SELECT ?, ?")])
    (sqlite-bind! s 1 2)
    (check (sqlite-step s))
    (check-equal? 1 (sqlite-column-integer s 0))
    (sqlite-bind! s 3 4)
    (check (sqlite-step s))
    (check-equal? 3 (sqlite-column-integer s 0))
    (check-equal? 4 (sqlite-column-integer s 1))
    (check-equal? #f (sqlite-step s))
    (check-raises assertion-violation? (sqlite-bind! s 1))
    (sqlite-finalize s)))

(test "a statement holding more parameters than SQLite allows fails to prepare"
  (sqlite-set-limit! db (sqlite-limit-name variable-number) 2)
  (check-raises (sqlite-error-with-code? 1) (sqlite-row db "SELECT ?, ?, ? AS limited" 1 2 3))
  (check-raises (sqlite-error-with-code? 1) (sqlite-row db "SELECT ?3 AS limited" 1 2 3))
  (sqlite-set-limit! db (sqlite-limit-name variable-number) 32766))

(test "a prepared statement runs through the whole-result procedures with fresh values"
  (sqlite-execute db "CREATE TABLE t(a)")
  (let ([insert (sqlite-prepare db "INSERT INTO t VALUES (?)")]
        [select (sqlite-prepare db "SELECT a FROM t WHERE a > ? ORDER BY a")])
    (do ([i 0 (fx+ i 1)]) ((fx= i 5)) (sqlite-execute db insert i))
    (check-equal? '(#(3) #(4)) (sqlite-rows db select 2))
    (check-equal? '(#(1) #(2) #(3) #(4)) (sqlite-rows db select 0))
    (check-equal? 4 (sqlite-fold (lambda (n a) (+ n 1)) 0 db select 0))
    (sqlite-finalize insert)
    (sqlite-finalize select)))

(sqlite-close db)
