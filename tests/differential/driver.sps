(import (chezscheme) (sqlite))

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
  (if (and (>= (bytevector-length bytes) 3)
           (= (bytevector-u8-ref bytes 0) #xEF)
           (= (bytevector-u8-ref bytes 1) #xBB)
           (= (bytevector-u8-ref bytes 2) #xBF))
      (string-append (string #\xFEFF) (utf8->string bytes))
      (utf8->string bytes)))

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

(define actions '())

(define (action-field v)
  (cond
    [(not v) "-"]
    ;; VACUUM names its temporary database at random.
    [(and (> (string-length v) 7) (string=? (substring v 0 7) "vacuum_")) (action-field "vacuum")]
    [else (string-append "=" (bytevector->hex (string->utf8 v)))]))

;; A rule is deny or ignore, an action and as many of its arguments as the
;; rule names.
(define (rule-matches? rule action arguments)
  (and (string=? (cadr rule) (symbol->string action))
       (let loop ([wanted (cddr rule)] [arguments arguments])
         (or (null? wanted)
             (and (equal? (car wanted) (car arguments))
                  (loop (cdr wanted) (cdr arguments)))))))

(define (authorizer rules)
  (lambda (action . arguments)
    (set! actions
      (cons (fold-left (lambda (line v) (string-append line ":" (action-field v)))
              (string-append "!" (symbol->string action)) arguments)
        actions))
    (let ([rule (find (lambda (rule) (rule-matches? rule action arguments)) rules)])
      (cond
        [(not rule) #t]
        [(string=? (car rule) "deny") #f]
        [else 'ignore]))))

(define (run fields)
  (let* ([id (car fields)]
         [sql (text (hex->bytevector (caddr fields)))]
         [kind (split (cadr fields) #\|)]
         [arguments (map parameter (cdddr fields))])
    (set! actions '())
    (when (string=? (car kind) "authorize")
      (sqlite-set-authorizer! db (authorizer (map (lambda (rule) (split rule #\:)) (cdr kind)))))
    (guard (c [(sqlite-error? c)
               (format "~a\terror\t~a\tsqlite\t~a" id (sqlite-error-code c) (message c))]
              [(sqlite-decoding-error? c) (format "~a\terror\t-\tdecoding\t~a" id (message c))]
              [(or (error? c) (violation? c)) (format "~a\terror\t-\tother\t~a" id (message c))])
      (let ([rows (apply sqlite-rows db sql arguments)])
        (fold-left (lambda (line row) (string-append line "\t" (row->field row)))
          (format "~a\tok" id) rows)))))

(define (with-actions line)
  (fold-left (lambda (line action) (string-append line "\t" action)) line (reverse actions)))

(call-with-output-file out-file
  (lambda (out)
    (call-with-input-file cases-file
      (lambda (in)
        (let loop ()
          (let ([line (get-line in)])
            (unless (eof-object? line)
              (put-string out (with-actions (run (split line #\tab))))
              (newline out)
              (loop))))))))

(sqlite-close db)
