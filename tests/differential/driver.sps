(import (chezscheme) (sqlite))

;; Each case is a line of tab-separated fields: id, kind (query or exec), the
;; SQL as hex of its UTF-8, then one field per parameter, name/tag/hex. A
;; result is a line: id, ok and one field per row, its cells type:hex
;; joined by commas; or id, error, code, kind and the message as hex.
(define cases-file (car (command-line-arguments)))
(define out-file (cadr (command-line-arguments)))

(define (split s c)
  (let loop ([i 0] [start 0] [fields '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) fields))]
      [(char=? (string-ref s i) c) (loop (+ i 1) (+ i 1) (cons (substring s start i) fields))]
      [else (loop (+ i 1) start fields)])))

(define (hex->bytevector h)
  (let ([bytes (make-bytevector (quotient (string-length h) 2))])
    (do ([i 0 (+ i 1)]) ((= i (bytevector-length bytes)) bytes)
      (bytevector-u8-set! bytes i (string->number (substring h (* 2 i) (+ (* 2 i) 2)) 16)))))

(define (bytevector->hex bytes)
  (apply string-append
    (map (lambda (b) (string-append (if (< b 16) "0" "") (string-upcase (number->string b 16))))
         (bytevector->u8-list bytes))))

(define (decode tag payload)
  (let ([bytes (hex->bytevector payload)])
    (cond
      [(string=? tag "i") (string->number (utf8->string bytes))]
      [(string=? tag "r") (bytevector-ieee-double-ref bytes 0 (endianness big))]
      [(string=? tag "t") (text bytes)]
      [(string=? tag "b") bytes]
      [else #f])))

;; utf8->string drops a leading U+FEFF as a byte order mark.
(define (text bytes)
  (if (and (>= (bytevector-length bytes) 3) (equal? (list 239 187 191) (bytevector->u8-list (bytevector-copy-prefix bytes))))
      (string-append (string #\xFEFF) (utf8->string bytes))
      (utf8->string bytes)))

(define (bytevector-copy-prefix bytes)
  (let ([prefix (make-bytevector 3)])
    (bytevector-copy! bytes 0 prefix 0 3)
    prefix))

(define (parameter field)
  (let ([parts (split field #\/)])
    (let ([name (car parts)] [value (decode (cadr parts) (caddr parts))])
      (if (char=? (string-ref name 0) #\?) value (cons name value)))))

(define (cell v)
  (cond
    [(not v) "null:"]
    [(and (integer? v) (exact? v)) (string-append "integer:" (bytevector->hex (string->utf8 (number->string v))))]
    [(flonum? v)
     (let ([bytes (make-bytevector 8)])
       (bytevector-ieee-double-set! bytes 0 v (endianness big))
       (string-append "real:" (bytevector->hex bytes)))]
    [(string? v) (string-append "text:" (bytevector->hex (string->utf8 v)))]
    [else (string-append "blob:" (bytevector->hex v))]))

(define (row->field row)
  (let ([cells (map cell (vector->list row))])
    (if (null? cells)
        ""
        (fold-left (lambda (acc c) (string-append acc "," c)) (car cells) (cdr cells)))))

(define (message c)
  (bytevector->hex (string->utf8 (if (message-condition? c) (condition-message c) ""))))

(define db (sqlite-open ":memory:"))

(define (run fields)
  (let* ([id (car fields)]
         [sql (text (hex->bytevector (caddr fields)))]
         [arguments (map parameter (cdddr fields))])
    (guard (c [(sqlite-error? c)
               (format "~a\terror\t~a\tsqlite\t~a" id (sqlite-error-code c) (message c))]
              [(sqlite-decoding-error? c) (format "~a\terror\t-\tdecoding\t~a" id (message c))]
              [(or (error? c) (violation? c)) (format "~a\terror\t-\tother\t~a" id (message c))])
      (let ([rows (apply sqlite-rows db sql arguments)])
        (fold-left (lambda (line row) (string-append line "\t" (row->field row)))
          (format "~a\tok" id) rows)))))

(call-with-output-file out-file
  (lambda (out)
    (call-with-input-file cases-file
      (lambda (in)
        (let loop ()
          (let ([line (get-line in)])
            (unless (eof-object? line)
              (put-string out (run (split line #\tab)))
              (newline out)
              (loop))))))))

(sqlite-close db)
