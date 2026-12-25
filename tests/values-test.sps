(import (chezscheme) (test) (sqlite) (support))

(define db (sqlite-open ":memory:"))

(define (round-trip v) (sqlite-value db "SELECT ?" v))
(define (sql-type v) (sqlite-value db "SELECT typeof(?)" v))

(test "integers keep their value across the whole 64-bit range"
  (for-each
    (lambda (n)
      (check-equal? n (round-trip n))
      (check-equal? "integer" (sql-type n)))
    (list 0 1 -1 (- (expt 2 60) 1) (expt 2 60) (- (expt 2 60)) (- (- (expt 2 60)) 1)
          (most-positive-fixnum) (most-negative-fixnum) (+ (most-positive-fixnum) 1)
          (- (expt 2 63) 1) (- (expt 2 63)))))

(test "integers past 64 bits cannot be bound"
  (check-raises assertion-violation? (round-trip (expt 2 63)))
  (check-raises assertion-violation? (round-trip (- (- (expt 2 63)) 1))))

(test "SQL arithmetic past 64 bits gives a real, and division by zero NULL"
  (check-equal? 9.223372036854776e18 (sqlite-value db "SELECT 9223372036854775807 + 1"))
  (check-equal? #f (sqlite-value db "SELECT 1 / 0")))

(test "reals keep their value; NaN binds as NULL"
  (for-each
    (lambda (x) (check-equal? x (round-trip x)))
    (list 0.0 1.5 -2.25 1e308 4.9e-324 +inf.0 -inf.0))
  (check-equal? #f (round-trip +nan.0))
  (check-equal? "null" (sql-type +nan.0)))

(test "negative zero keeps its sign in a REAL column and an untyped one"
  (sqlite-execute-script db "CREATE TABLE z(r REAL, u); INSERT INTO z VALUES (-0.0, -0.0)")
  (sqlite-execute db "INSERT INTO z VALUES (?, ?)" -0.0 -0.0)
  (for-each
    (lambda (row)
      (check (eqv? -0.0 (vector-ref row 0)))
      (check (eqv? -0.0 (vector-ref row 1))))
    (sqlite-rows db "SELECT r, u FROM z")))

(test "numbers that are neither 64-bit integers nor flonums cannot be bound"
  (check-raises assertion-violation? (round-trip 1/2))
  (check-raises assertion-violation? (round-trip 1.0+2.0i)))

(test "#f is NULL, and #t and other objects cannot be bound"
  (check-equal? "null" (sql-type #f))
  (check-equal? #f (round-trip #f))
  (check-raises assertion-violation? (round-trip #t))
  (check-raises assertion-violation? (round-trip 'symbol))
  (check-raises assertion-violation? (round-trip '(1))))

(test "text keeps NUL characters and characters outside ASCII"
  (for-each
    (lambda (s)
      (check-equal? s (round-trip s))
      (check-equal? "text" (sql-type s)))
    (list "" "a\x0;b" "\x0;" "héllo" "日本語" "\x1F600;" (make-string 10000 #\x3B1) "\xFEFF;" "\xFEFF;\xFEFF;a"
          "a\xFEFF;"))
  (check-equal? 1 (sqlite-value db "SELECT length(?)" "a\x0;b"))
  (check-equal? 3 (sqlite-value db "SELECT octet_length(?)" "a\x0;b")))

(test "text that holds U+FFFD is read back as itself"
  (check-equal? "a\xFFFD;b" (round-trip "a\xFFFD;b")))

(test "text that is not UTF-8 raises naming its column, and reads as a blob"
  (for-each
    (lambda (bytes)
      (let ([c (guard (c [(sqlite-decoding-error? c) c])
                 (sqlite-value db "SELECT CAST(? AS TEXT) AS broken" bytes))])
        (check (sqlite-decoding-error? c))
        (check (error? c))
        (check (member "broken" (condition-irritants c))))
      (let ([s (sqlite-prepare db "SELECT CAST(? AS TEXT)")])
        (sqlite-bind! s bytes)
        (check (sqlite-step s))
        (check-equal? 'text (sqlite-column-type s 0))
        (check-equal? bytes (sqlite-column-blob s 0))
        (check-raises sqlite-decoding-error? (sqlite-column-text s 0))
        (check-raises sqlite-decoding-error? (sqlite-column-ref s 0))
        (sqlite-finalize s)))
    (list #vu8(#xff) #vu8(97 #xc0 #x80) #vu8(#xed #xa0 #x80) #vu8(#xf4 #x90 #x80 #x80) #vu8(#xe2 #x82))))

(test "text that is not UTF-8 is taken as bytes, and its row and the rows after it are read"
  (sqlite-execute-script db
    "CREATE TABLE page(id INTEGER PRIMARY KEY, t TEXT, n);
     INSERT INTO page VALUES (1, 'a', 10), (2, CAST(x'62ff00' AS TEXT), 20), (3, 'c', 30)")
  (let ([s (sqlite-prepare db "SELECT id, t, n FROM page ORDER BY id")])
    (define (value i)
      (guard (c [(sqlite-decoding-error? c) (cons 'bytes (sqlite-column-blob s i))])
        (sqlite-column-ref s i)))
    (define (row)
      (let* ([id (value 0)] [t (value 1)] [n (value 2)])
        (list id t n)))
    (let loop ([rows '()])
      (if (sqlite-step s)
          (loop (cons (row) rows))
          (check-equal? '((1 "a" 10) (2 (bytes . #vu8(#x62 #xff 0)) 20) (3 "c" 30)) (reverse rows))))
    (sqlite-finalize s)))

(test "the empty string, NULL and the empty blob stay apart"
  (check-equal? "" (round-trip ""))
  (check-equal? "text" (sql-type ""))
  (check-equal? #vu8() (round-trip #vu8()))
  (check-equal? "blob" (sql-type #vu8()))
  (check-equal? #f (round-trip #f)))

(test "blobs keep every byte"
  (let ([bytes (make-bytevector 256)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 256)) (bytevector-u8-set! bytes i i))
    (check-equal? bytes (round-trip bytes))
    (check-equal? "blob" (sql-type bytes))))

(test "typed readers convert as SQLite does, and give #f for NULL"
  (let ([s (sqlite-prepare db "SELECT 12, '34', 5.75, x'3637', NULL, 0, 0.0, '', x''")])
    (check (sqlite-step s))
    (check-equal? '(integer text real blob null integer real text blob)
      (map (lambda (i) (sqlite-column-type s i)) (iota 9)))
    (check-equal? '(12 34 5 67 #f 0 0 0 0) (map (lambda (i) (sqlite-column-integer s i)) (iota 9)))
    (check-equal? '(12.0 34.0 5.75 67.0 #f 0.0 0.0 0.0 0.0)
      (map (lambda (i) (sqlite-column-real s i)) (iota 9)))
    (check-equal? '("12" "34" "5.75" "67" #f "0" "0.0" "" "")
      (map (lambda (i) (sqlite-column-text s i)) (iota 9)))
    (check-equal? (list (string->utf8 "12") (string->utf8 "34") (string->utf8 "5.75") #vu8(54 55) #f
                        (string->utf8 "0") (string->utf8 "0.0") #vu8() #vu8())
      (map (lambda (i) (sqlite-column-blob s i)) (iota 9)))
    (check-equal? 9 (sqlite-column-count s))
    (check-equal? "'34'" (sqlite-column-name s 1))
    (sqlite-finalize s)))

(test "the general reader gives each value as the type it has"
  (let ([s (sqlite-prepare db "SELECT 12, '34', 5.75, x'3637', NULL, 0, 0.0, '', x''")])
    (check (sqlite-step s))
    (check-equal? (list 12 "34" 5.75 #vu8(54 55) #f 0 0.0 "" #vu8())
      (map (lambda (i) (sqlite-column-ref s i)) (iota 9)))
    (sqlite-finalize s)))

(test "a column reader needs a row and a column of it"
  (let ([s (sqlite-prepare db "SELECT 1 AS one")])
    (check-raises assertion-violation? (sqlite-column-integer s 0))
    (check (sqlite-step s))
    (check-raises assertion-violation? (sqlite-column-integer s 1))
    (check-raises assertion-violation? (sqlite-column-integer s -1))
    (check-raises assertion-violation? (sqlite-column-integer s 'zero))
    (check-raises assertion-violation? (sqlite-column-name s 1))
    (check-equal? "one" (sqlite-column-name s 0))
    (check (not (sqlite-step s)))
    (check-raises assertion-violation? (sqlite-column-integer s 0))
    (check (sqlite-step s))
    (check-equal? 1 (sqlite-column-integer s 0))
    (sqlite-finalize s)))

(test "whole results come as rows of values"
  (sqlite-execute-script db "CREATE TABLE t(a, b); INSERT INTO t VALUES (1, 'x'), (2, NULL), (3, x'00');")
  (check-equal? '(#(1 "x") #(2 #f) #(3 #vu8(0))) (sqlite-rows db "SELECT a, b FROM t ORDER BY a"))
  (check-equal? '() (sqlite-rows db "SELECT a FROM t WHERE a > 5"))
  (check-equal? '#(1 "x") (sqlite-row db "SELECT a, b FROM t ORDER BY a"))
  (check-equal? #f (sqlite-row db "SELECT a FROM t WHERE a > 5"))
  (check-equal? 6 (sqlite-fold (lambda (sum a b) (+ sum a)) 0 db "SELECT a, b FROM t"))
  (check-equal? '(3 2 1) (sqlite-fold (lambda (acc a) (cons a acc)) '() db "SELECT a FROM t ORDER BY a"))
  (let ([seen '()])
    (sqlite-for-each (lambda (a b) (set! seen (cons b seen))) db "SELECT a, b FROM t ORDER BY a")
    (check-equal? (list #vu8(0) #f "x") seen))
  (check-equal? 2 (sqlite-value db "SELECT a FROM t WHERE b IS NULL"))
  (check-equal? #f (sqlite-value db "SELECT b FROM t WHERE a = 2")))

(test "one value from a query with no row raises; with a NULL it is #f"
  (let ([c (guard (c [#t c]) (sqlite-value db "SELECT a FROM t WHERE a > 5"))])
    (check (sqlite-no-row-error? c))
    (check (error? c))
    (check-equal? 'sqlite-value (condition-who c))
    (check-equal? '("SELECT a FROM t WHERE a > 5") (condition-irritants c)))
  (check-raises sqlite-no-row-error? (sqlite-value db "INSERT INTO t VALUES (9, 'z')"))
  (check-equal? #f (sqlite-value db "SELECT NULL")))

(test "a row is the first of the query's rows"
  (check-equal? '#(1) (sqlite-row db "SELECT a FROM t ORDER BY a")))

(sqlite-close db)
