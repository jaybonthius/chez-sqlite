(library (sqlite)
  (export
    sqlite-version

    sqlite-open sqlite-open-option sqlite-open-options sqlite-close sqlite-connection?
    sqlite-interrupt sqlite-set-busy-timeout!
    sqlite-changes sqlite-total-changes sqlite-last-insert-rowid sqlite-autocommit?

    sqlite-execute sqlite-execute-script sqlite-fold sqlite-for-each sqlite-rows sqlite-row
    sqlite-value

    sqlite-prepare sqlite-finalize sqlite-statement? sqlite-bind! sqlite-reset! sqlite-step
    sqlite-column-count sqlite-column-name sqlite-column-type sqlite-column-integer
    sqlite-column-real sqlite-column-text sqlite-column-blob sqlite-column-ref

    sqlite-call-with-transaction sqlite-transaction-mode sqlite-begin sqlite-commit
    sqlite-rollback

    sqlite-create-function! sqlite-create-aggregate! sqlite-function-option
    sqlite-function-options sqlite-remove-function! sqlite-create-collation!
    sqlite-remove-collation!

    sqlite-set-commit-hook! sqlite-set-rollback-hook! sqlite-set-update-hook!
    sqlite-set-authorizer!

    make-sqlite-backup sqlite-backup? sqlite-backup-step sqlite-backup-remaining
    sqlite-backup-page-count sqlite-backup-finish

    sqlite-open-blob sqlite-blob-option sqlite-blob-options sqlite-blob? sqlite-blob-size
    sqlite-blob-read sqlite-blob-write! sqlite-blob-close

    sqlite-checkpoint sqlite-checkpoint-mode
    sqlite-enable-load-extension! sqlite-load-extension
    sqlite-limit sqlite-set-limit! sqlite-limit-name
    sqlite-status sqlite-reset-status! sqlite-status-name

    &sqlite-error sqlite-error? sqlite-error-code sqlite-error-offset sqlite-busy-error?
    sqlite-constraint-error? sqlite-interrupt-error?
    &sqlite-decoding-error sqlite-decoding-error? &sqlite-no-row-error sqlite-no-row-error?)
  (import (chezscheme) (sqlite ffi))

  (define SQLITE_OK 0)
  (define SQLITE_ERROR 1)
  (define SQLITE_DENY 1)
  (define SQLITE_IGNORE 2)
  (define SQLITE_BUSY 5)
  (define SQLITE_NOMEM 7)
  (define SQLITE_INTERRUPT 9)
  (define SQLITE_CONSTRAINT 19)
  (define SQLITE_MISUSE 21)
  (define SQLITE_ROW 100)
  (define SQLITE_DONE 101)
  (define SQLITE_INTEGER 1)
  (define SQLITE_FLOAT 2)
  (define SQLITE_TEXT 3)
  (define SQLITE_BLOB 4)
  (define SQLITE_NULL 5)
  (define SQLITE_UTF8 1)
  (define SQLITE_TRANSIENT -1)
  (define SQLITE_PREPARE_PERSISTENT 1)
  (define SQLITE_DBCONFIG_ENABLE_LOAD_EXTENSION 1005)
  (define SQLITE_OPEN_READONLY #x1)
  (define SQLITE_OPEN_READWRITE #x2)
  (define SQLITE_OPEN_CREATE #x4)
  (define SQLITE_OPEN_URI #x40)
  (define SQLITE_OPEN_MEMORY #x80)
  (define SQLITE_OPEN_FULLMUTEX #x10000)
  (define SQLITE_OPEN_NOFOLLOW #x1000000)
  (define SQLITE_OPEN_EXRESCODE #x2000000)
  (define SQLITE_DETERMINISTIC #x800)
  (define SQLITE_DIRECTONLY #x80000)
  (define SQLITE_INNOCUOUS #x200000)
  (define SQLITE_DELETE 9)
  (define SQLITE_INSERT 18)
  (define SQLITE_UPDATE 23)

  (define authorizer-actions
    '#(#f create-index create-table create-temp-index create-temp-table create-temp-trigger
       create-temp-view create-trigger create-view delete drop-index drop-table drop-temp-index
       drop-temp-table drop-temp-trigger drop-temp-view drop-trigger drop-view insert pragma read
       select transaction update attach detach alter-table reindex analyze create-vtable
       drop-vtable function savepoint recursive))

  (define (sqlite-version) (sqlite3-libversion))

  (define-condition-type &sqlite-error &error make-sqlite-error sqlite-error?
    (code sqlite-error-code)
    (offset sqlite-error-offset))

  (define-condition-type &sqlite-decoding-error &error
    make-sqlite-decoding-error sqlite-decoding-error?)

  (define-condition-type &sqlite-no-row-error &error
    make-sqlite-no-row-error sqlite-no-row-error?)

  (define (primary-code? x code)
    (and (sqlite-error? x) (fx= (fxand (sqlite-error-code x) #xff) code)))
  (define (sqlite-busy-error? x) (primary-code? x SQLITE_BUSY))
  (define (sqlite-constraint-error? x) (primary-code? x SQLITE_CONSTRAINT))
  (define (sqlite-interrupt-error? x) (primary-code? x SQLITE_INTERRUPT))

  ;; Code run with a connection's lock held must not raise, or the lock
  ;; would stay held; it returns a failure instead, which deliver raises
  ;; once the lock is released.
  (define-record-type failure (nongenerative) (sealed #t) (fields object))

  (define (deliver result)
    (if (failure? result) (raise (failure-object result)) result))

  (define (violation who message . irritants)
    (make-failure
      (condition (make-assertion-violation) (make-who-condition who)
        (make-message-condition message) (make-irritants-condition irritants))))

  (define (decoding-condition who message irritants)
    (condition (make-sqlite-decoding-error) (make-who-condition who)
      (make-message-condition message) (make-irritants-condition irritants)))

  (define (code-condition who code message irritants)
    (condition (make-sqlite-error code #f) (make-who-condition who)
      (make-message-condition message) (make-irritants-condition irritants)))

  (define (code-failure who code message irritants)
    (make-failure (code-condition who code message irritants)))

  (define (out-of-memory who)
    (code-failure who SQLITE_NOMEM (sqlite3-errstr SQLITE_NOMEM) '()))

  (define-enumeration sqlite-open-option (read-only read-write create uri memory no-follow)
    sqlite-open-options)
  (define-enumeration sqlite-function-option (deterministic direct-only innocuous)
    sqlite-function-options)
  (define-enumeration sqlite-blob-option (read-only) sqlite-blob-options)
  (define-enumeration sqlite-transaction-mode (deferred immediate exclusive)
    sqlite-transaction-modes)
  (define-enumeration sqlite-checkpoint-mode (passive full restart truncate)
    sqlite-checkpoint-modes)
  (define-enumeration sqlite-limit-name
    (length sql-length column expr-depth compound-select vdbe-op function-arg attached
     like-pattern-length variable-number trigger-depth worker-threads parser-depth schema
     trigger-steps ctes)
    sqlite-limit-names)
  (define-enumeration sqlite-status-name
    (lookaside-used cache-used schema-used statement-used lookaside-hit lookaside-miss-size
     lookaside-miss-full cache-hit cache-miss cache-write deferred-foreign-keys
     cache-used-shared cache-spill temporary-spill)
    sqlite-status-names)

  (define (enum-index set name)
    (let loop ([names (enum-set->list (enum-set-universe set))] [i 0])
      (cond
        [(null? names) #f]
        [(eq? (car names) name) i]
        [else (loop (cdr names) (fx+ i 1))])))

  (define (check-choice who set name)
    (or (and (symbol? name) (enum-index set name))
        (assertion-violationf who "~s is not one of ~s" name (enum-set->list (enum-set-universe set)))))

  (define (check-options who options universe)
    (unless (and (enum-set? options) (enum-set-subset? options universe))
      (assertion-violationf who "~s is not a set of ~s" options (enum-set->list universe))))

  (define (check-name who what x)
    (unless (and (string? x) (not (string-has-nul? x)))
      (assertion-violationf who "~s is not a ~a" x what)))

  (define (string-has-nul? s)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (and (fx< i n) (or (char=? (string-ref s i) #\nul) (loop (fx+ i 1)))))))

  ;; SQLite takes and gives text as UTF-8 with an explicit length, so text
  ;; may hold NUL. utf8->string replaces a byte that is not UTF-8 with
  ;; U+FFFD, which valid text may also hold, so only text holding it is
  ;; checked byte by byte; and it drops a leading U+FEFF as a byte order
  ;; mark, which in SQLite's text is a character like any other.
  (define (utf8->text bytes)
    (let ([s (utf8->string-keeping-bom bytes)])
      (and (or (ascii? bytes) (not (string-has-replacement? s)) (utf-8? bytes)) s)))

  ;; Four bytes at a time: a fixnum, unlike eight.
  (define (ascii? bytes)
    (let* ([n (bytevector-length bytes)] [whole (fxand n -4)])
      (let loop ([i 0])
        (if (fx< i whole)
            (and (fx= 0 (fxand (bytevector-u32-native-ref bytes i) #x80808080)) (loop (fx+ i 4)))
            (let tail ([i i])
              (or (fx= i n) (and (fx< (bytevector-u8-ref bytes i) #x80) (tail (fx+ i 1)))))))))

  (define (utf8->string-keeping-bom bytes)
    (if (and (fx>= (bytevector-length bytes) 3)
             (fx= (bytevector-u8-ref bytes 0) #xEF)
             (fx= (bytevector-u8-ref bytes 1) #xBB)
             (fx= (bytevector-u8-ref bytes 2) #xBF))
        (string-append (string #\xFEFF) (utf8->string bytes))
        (utf8->string bytes)))

  (define (string-has-replacement? s)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (and (fx< i n) (or (char=? (string-ref s i) #\xFFFD) (loop (fx+ i 1)))))))

  (define (utf-8? bytes)
    (let ([n (bytevector-length bytes)])
      (define (continuation? i)
        (and (fx< i n) (fx= (fxand (bytevector-u8-ref bytes i) #xC0) #x80)))
      (define (byte i) (bytevector-u8-ref bytes i))
      (let loop ([i 0])
        (or (fx= i n)
            (let ([b (byte i)])
              (cond
                [(fx< b #x80) (loop (fx+ i 1))]
                [(fx< b #xC2) #f]
                [(fx< b #xE0) (and (continuation? (fx+ i 1)) (loop (fx+ i 2)))]
                [(fx< b #xF0)
                 (and (continuation? (fx+ i 1)) (continuation? (fx+ i 2))
                      (let ([b1 (byte (fx+ i 1))])
                        (cond
                          [(fx= b #xE0) (fx>= b1 #xA0)]
                          [(fx= b #xED) (fx< b1 #xA0)]
                          [else #t]))
                      (loop (fx+ i 3)))]
                [(fx< b #xF5)
                 (and (continuation? (fx+ i 1)) (continuation? (fx+ i 2)) (continuation? (fx+ i 3))
                      (let ([b1 (byte (fx+ i 1))])
                        (cond
                          [(fx= b #xF0) (fx>= b1 #x90)]
                          [(fx= b #xF4) (fx< b1 #x90)]
                          [else #t]))
                      (loop (fx+ i 4)))]
                [else #f]))))))

  ;; SQLite counts offsets in bytes of the text's UTF-8.
  (define (byte-offset->index bytes offset)
    (let loop ([i 0] [index 0])
      (if (fx>= i offset)
          index
          (loop (fx+ i 1)
                (if (fx= (fxand (bytevector-u8-ref bytes i) #xC0) #x80) index (fx+ index 1))))))

  (define (c-string->bytevector address)
    (let loop ([n 0])
      (if (fx= 0 (foreign-ref 'unsigned-8 address n))
          (let ([bytes (make-bytevector n)])
            (memcpy-from-c bytes address n)
            bytes)
          (loop (fx+ n 1)))))

  (define (c-string->string address)
    (utf8->string-keeping-bom (c-string->bytevector address)))

  ;; A collect-safe call lets other threads collect, and so move an ordinary
  ;; bytevector, while it runs.
  (define (c-text s)
    (let* ([bytes (string->utf8 s)]
           [n (bytevector-length bytes)]
           [text (make-immobile-bytevector (fx+ n 1) 0)])
      (bytevector-copy! bytes 0 text 0 n)
      text))

  (define (milliseconds-since start)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (+ (* (time-second d) 1000) (quotient (time-nanosecond d) 1000000))))

  (define serial-mutex (make-mutex))
  (define serial 0)
  (define (next-serial!)
    (with-mutex serial-mutex
      (set! serial (+ serial 1))
      serial))

  ;; Fields other than lock, interrupt-lock, wake-lock, wake and interrupts
  ;; are read and written only with the lock held, and interrupts only with
  ;; interrupt-lock held. calls counts this connection's calls into SQLite
  ;; under way that can call back into Scheme; hook-depth counts hooks,
  ;; collations and authorizers running, during which SQLite forbids using
  ;; the connection.
  (define-record-type (sqlite-connection new-connection sqlite-connection?)
    (nongenerative) (sealed #t)
    (fields serial lock interrupt-lock wake-lock wake
            (mutable address) (mutable busy-timeout) (mutable busy-start) (mutable busy-entry)
            (mutable interrupts) (mutable interrupts-seen)
            cache cache-by-identity cache-order (mutable calls) (mutable hook-depth)
            (mutable failure)
            callables (mutable backup))
    (protocol
      (lambda (new)
        (lambda ()
          (new (next-serial!) (make-mutex) (make-mutex) (make-mutex) (make-condition)
               0 5000 #f #f 0 0
               (make-hashtable string-hash string=?) (make-ephemeron-eq-hashtable) (make-cache-order)
               0 0 #f
               (make-hashtable equal-hash equal?) #f)))))

  (define-record-type (sqlite-statement new-statement sqlite-statement?)
    (nongenerative) (sealed #t)
    (fields connection sql kind (mutable address) (mutable state) (mutable columns) (mutable slot))
    (protocol
      (lambda (new)
        (lambda (connection sql kind address)
          (new connection sql kind address 'ready 0 #f)))))

  ;; A slot holds its cached statement only while no call is using it, so
  ;; that a statement a continuation left in the middle of its rows becomes
  ;; unreachable and is released as any lost statement is. Slots are linked
  ;; from the most to the least recently used, so that a miss in a full
  ;; cache finds the statement to evict without a search.
  (define-record-type cache-slot
    (nongenerative) (sealed #t)
    (fields sql (mutable statement) (mutable removed?) (mutable previous) (mutable next))
    (protocol
      (lambda (new)
        (lambda (sql)
          (new sql #f #f #f #f)))))

  (define (make-cache-order)
    (let ([order (make-cache-slot #f)])
      (cache-slot-previous-set! order order)
      (cache-slot-next-set! order order)
      order))

  (define-record-type (sqlite-backup new-backup sqlite-backup?)
    (nongenerative) (sealed #t)
    (fields source destination (mutable address)))

  (define-record-type (sqlite-blob new-blob sqlite-blob?)
    (nongenerative) (sealed #t)
    (fields connection (mutable address)))

  ;; Every call into SQLite for a connection is made with its lock held and
  ;; interrupts disabled: SQLite serializes calls on a connection with a
  ;; mutex that a plain foreign call would wait for without letting other
  ;; threads collect, and an interrupt could otherwise leave a handle
  ;; between SQLite and its record. A thread that has to wait for a lock
  ;; waits with interrupts enabled, so that others may collect meanwhile;
  ;; locks of two connections are taken in the order they were opened.
  (define (try-locks locks)
    (let loop ([locks locks] [taken '()])
      (cond
        [(null? locks) #t]
        [(mutex-acquire (car locks) #f) (loop (cdr locks) (cons (car locks) taken))]
        [else (for-each mutex-release taken) #f])))

  (define (call-with-connections connections thunk)
    (let ([locks (map sqlite-connection-lock connections)])
      (disable-interrupts)
      (if (try-locks locks)
          (let ([result (thunk)])
            (for-each mutex-release locks)
            (enable-interrupts)
            result)
          (begin
            (enable-interrupts)
            (let take ([locks locks])
              (if (null? locks)
                  (with-interrupts-disabled (thunk))
                  (with-mutex (car locks) (take (cdr locks)))))))))

  (define-syntax with-connection
    (syntax-rules ()
      [(_ connection e1 e2 ...)
       (let ([lock (sqlite-connection-lock connection)] [body (lambda () e1 e2 ...)])
         (disable-interrupts)
         (if (mutex-acquire lock #f)
             (let ([result (body)])
               (mutex-release lock)
               (enable-interrupts)
               result)
             (begin
               (enable-interrupts)
               (with-mutex lock (with-interrupts-disabled (body))))))]))

  (define (in-opening-order a b)
    (if (< (sqlite-connection-serial a) (sqlite-connection-serial b)) (list a b) (list b a)))

  ;; The destination refers to its backup weakly, so that a backup lost
  ;; before it finished is released.
  (define (connection-backup connection)
    (let ([p (sqlite-connection-backup connection)])
      (and p (let ([backup (car p)]) (and (not (bwp-object? backup)) backup)))))

  (define (set-connection-backup! connection backup)
    (sqlite-connection-backup-set! connection (and backup (weak-cons backup '()))))

  ;; SQLite clears its interrupt flag only when a statement starts, so the
  ;; busy handler honours only interrupts made since the outermost call
  ;; into SQLite began, counted by sqlite-interrupt.
  (define-syntax calling
    (syntax-rules ()
      [(_ connection e)
       (begin
         (when (fx= 0 (sqlite-connection-calls connection))
           (sqlite-connection-interrupts-seen-set! connection (sqlite-connection-interrupts connection)))
         (sqlite-connection-calls-set! connection (fx+ (sqlite-connection-calls connection) 1))
         (let ([result e])
           (sqlite-connection-calls-set! connection (fx- (sqlite-connection-calls connection) 1))
           result))]))

  (define (open? connection) (not (eqv? 0 (sqlite-connection-address connection))))

  (define (in-hook? connection) (fx> (sqlite-connection-hook-depth connection) 0))

  (define (hook-problem who connection)
    (and (in-hook? connection)
         (violation who "a connection cannot be used by its own hooks, collations and authorizer"
           connection)))

  (define (connection-problem who connection)
    (cond
      [(not (open? connection)) (violation who "connection is closed" connection)]
      [(hook-problem who connection)]
      [(connection-backup connection)
       (violation who "connection is the destination of an unfinished backup" connection)]
      [else #f]))

  (define (statement-problem who s)
    (cond
      [(connection-problem who (sqlite-statement-connection s))]
      [(eqv? 0 (sqlite-statement-address s)) (violation who "statement is finalized" s)]
      [(eq? (sqlite-statement-state s) 'running)
       (violation who "statement is running and cannot be used from a procedure it called" s)]
      [else #f]))

  (define (take-failure! connection)
    (let ([f (sqlite-connection-failure connection)])
      (when f (sqlite-connection-failure-set! connection #f))
      f))

  (define (record-failure! connection object)
    (unless (sqlite-connection-failure connection)
      (sqlite-connection-failure-set! connection (make-failure object))))

  (define (interrupted-during-call? connection)
    (not (eqv? (sqlite-connection-interrupts connection) (sqlite-connection-interrupts-seen connection))))

  (define (sqlite-failure who connection code irritants offset)
    (let ([address (sqlite-connection-address connection)])
      ;; SQLite reports a wait for a lock that the busy handler ended on an
      ;; interrupt as SQLITE_BUSY.
      (let-values ([(code message)
                    (if (and (fx= (fxand code #xff) SQLITE_BUSY)
                             (interrupted-during-call? connection))
                        (values SQLITE_INTERRUPT (sqlite3-errstr SQLITE_INTERRUPT))
                        (values code (sqlite3-errmsg address)))])
        (make-failure
          (condition (make-sqlite-error code offset) (make-who-condition who)
            (make-message-condition message) (make-irritants-condition irritants))))))

  ;; SQLite calls back into Scheme from inside a call this library made with
  ;; interrupts disabled. The procedure called runs with interrupts enabled,
  ;; so that it can collect and wait, but with the timer stopped, so that an
  ;; engine's time runs out only after it returns. A condition it raises is
  ;; kept, to be raised once SQLite has returned, and a continuation that
  ;; would leave it is refused: either would cross SQLite's frames. Chez runs
  ;; a winder's out thunk with that winder already removed, so a jump from
  ;; there ends the escape and returns to SQLite normally. On failure the
  ;; value of on-failure is returned to SQLite.
  (define (call-from-sqlite connection on-failure thunk)
    (call/cc
      (lambda (return)
        (let ([disabled (fx- (disable-interrupts) 1)] [ticks 0] [done? #f])
          (enable-interrupts)
          (dynamic-wind #t
            (lambda ()
              (set! ticks (set-timer 0))
              (do ([i 0 (fx+ i 1)]) ((fx= i disabled)) (enable-interrupts)))
            (lambda ()
              (with-exception-handler
                (lambda (c)
                  (set! done? #t)
                  (record-failure! connection c)
                  (return (on-failure)))
                (lambda ()
                  (let ([result (thunk)])
                    (set! done? #t)
                    result))))
            (lambda ()
              (do ([i 0 (fx+ i 1)]) ((fx= i disabled)) (disable-interrupts))
              (set-timer ticks)
              (unless done?
                (set! done? #t)
                (record-failure! connection
                  (condition (make-violation) (make-who-condition 'sqlite)
                    (make-message-condition
                      "a procedure called from SQLite cannot be left through a continuation")))
                (return (on-failure)))))))))

  ;; SQLite forbids hooks, collations and the authorizer to use their
  ;; connection.
  (define (call-hook-from-sqlite connection on-failure thunk)
    (sqlite-connection-hook-depth-set! connection (fx+ (sqlite-connection-hook-depth connection) 1))
    (let ([result (call-from-sqlite connection on-failure thunk)])
      (sqlite-connection-hook-depth-set! connection (fx- (sqlite-connection-hook-depth connection) 1))
      result))

  ;; A lost handle is released by whichever thread next drains the
  ;; guardian, under its connection's lock; one held elsewhere waits for the
  ;; next drain. Interrupts are disabled throughout, so only a free lock is
  ;; taken.
  (define lost (make-guardian))
  (define lost-mutex (make-mutex))

  (define (release-lost!)
    (with-interrupts-disabled
      (when (mutex-acquire lost-mutex #f)
        (let loop ([held '()])
          (let ([x (lost)])
            (cond
              [x (loop (if (release-lost-object! x) held (cons x held)))]
              [else (for-each lost held)])))
        (mutex-release lost-mutex))))

  ;; A lock this thread holds is taken again, so the lock alone would let a
  ;; handle be released from inside its own connection's hook or
  ;; authorizer, where ending a statement can free what SQLite is reading.
  (define (try-locking connections thunk)
    (let ([locks (map sqlite-connection-lock connections)])
      (and (try-locks locks)
           (let ([idle? (not (exists in-hook? connections))])
             (when idle? (thunk))
             (for-each mutex-release locks)
             idle?))))

  (define (release-lost-object! x)
    (cond
      [(sqlite-statement? x)
       (try-locking (list (sqlite-statement-connection x))
         (lambda ()
           (remove-cached! (sqlite-statement-connection x) x)
           (finalize! x)
           (take-failure! (sqlite-statement-connection x))))]
      [(sqlite-blob? x)
       (try-locking (list (sqlite-blob-connection x)) (lambda () (close-blob! x)))]
      [(sqlite-backup? x)
       (try-locking (backup-connections x) (lambda () (finish-backup! x)))]
      [else (try-locking (connections-to-close x) (lambda () (close! x)))]))

  (define (backup-connections backup)
    (in-opening-order (sqlite-backup-source backup) (sqlite-backup-destination backup)))

  ;; Closing a backup's destination finishes the backup, which takes its
  ;; source's lock too.
  (define (connections-to-close connection)
    (let ([backup (connection-backup connection)])
      (if backup (backup-connections backup) (list connection))))

  ;; Finalizing the last statement of a closed connection closes it, which
  ;; can checkpoint or roll back.
  (define (finalize! s)
    (let ([address (sqlite-statement-address s)] [connection (sqlite-statement-connection s)])
      (unless (eqv? address 0)
        (sqlite-statement-address-set! s 0)
        (if (and (halted? s) (open? connection))
            (sqlite3-finalize-halted address)
            (calling connection (sqlite3-finalize address)))
        #f)))

  (define (close-blob! b)
    (let ([address (sqlite-blob-address b)])
      (unless (eqv? address 0)
        (sqlite-blob-address-set! b 0)
        (calling (sqlite-blob-connection b) (sqlite3-blob-close address)))))

  (define (finish-backup! b)
    (let ([address (sqlite-backup-address b)])
      (unless (eqv? address 0)
        (sqlite-backup-address-set! b 0)
        (set-connection-backup! (sqlite-backup-destination b) #f)
        (sqlite3-backup-finish address))))

  ;; A connection's statements, blobs and backups that are still open keep
  ;; it as a zombie until each is released (sqlite3_close_v2). Its hooks
  ;; and authorizer are removed first, as the close that releases the last
  ;; of them runs where no caller can receive their conditions. The
  ;; interrupt lock is held only with interrupts disabled and for no more
  ;; than a few plain instructions, so waiting for it here cannot keep a
  ;; collection waiting.
  (define (close! connection)
    (when (open? connection)
      (let ([backup (connection-backup connection)])
        (when backup (finish-backup! backup)))
      (let ([slots (hashtable-values (sqlite-connection-cache connection))])
        (hashtable-clear! (sqlite-connection-cache connection))
        (hashtable-clear! (sqlite-connection-cache-by-identity connection))
        (vector-for-each
          (lambda (slot)
            (cache-slot-removed?-set! slot #t)
            (let ([s (cache-slot-statement slot)])
              (when s (finalize! s))))
          slots)
        (let ([order (sqlite-connection-cache-order connection)])
          (cache-slot-previous-set! order order)
          (cache-slot-next-set! order order)))
      (let ([address (sqlite-connection-address connection)] [lock (sqlite-connection-interrupt-lock connection)])
        (sqlite3-commit-hook address 0 0)
        (sqlite3-rollback-hook address 0 0)
        (sqlite3-update-hook address 0 0)
        (sqlite3-set-authorizer address 0 0)
        (mutex-acquire lock)
        (sqlite-connection-address-set! connection 0)
        (mutex-release lock)
        (sqlite3-close-v2 address))))

  (define (open-flags who options)
    (check-options who options (enum-set-universe (sqlite-open-options)))
    (let ([read-only? (enum-set-member? 'read-only options)]
          [read-write? (enum-set-member? 'read-write options)]
          [create? (enum-set-member? 'create options)])
      (unless (if read-only? (not (or read-write? create?)) read-write?)
        (assertion-violationf who
          "~s must hold read-only, read-write, or read-write and create" options))
      (fxior SQLITE_OPEN_FULLMUTEX SQLITE_OPEN_EXRESCODE
        (if read-only? SQLITE_OPEN_READONLY SQLITE_OPEN_READWRITE)
        (if create? SQLITE_OPEN_CREATE 0)
        (if (enum-set-member? 'uri options) SQLITE_OPEN_URI 0)
        (if (enum-set-member? 'memory options) SQLITE_OPEN_MEMORY 0)
        (if (enum-set-member? 'no-follow options) SQLITE_OPEN_NOFOLLOW 0))))

  (define sqlite-open
    (case-lambda
      [(path) (sqlite-open path (sqlite-open-options read-write create))]
      [(path options)
       (define who 'sqlite-open)
       (check-name who "file name" path)
       (let ([flags (open-flags who options)] [name (c-text path)])
         (release-lost!)
         (let ([connection (new-connection)] [handle (make-immobile-bytevector 8 0)])
           (deliver
             (with-connection connection
               (let* ([code (sqlite3-open-v2 name handle flags 0)]
                     [address (bytevector-u64-native-ref handle 0)])
                 (cond
                   [(eqv? address 0) (code-failure who code (sqlite3-errstr code) (list path))]
                   [else
                    (sqlite-connection-address-set! connection address)
                    (lost connection)
                    (if (fx= code SQLITE_OK)
                        (begin (install-busy-handler! connection) connection)
                        (let ([f (sqlite-failure who connection code (list path) #f)])
                          (close! connection)
                          f))]))))))]))

  (define (check-connection who x)
    (unless (sqlite-connection? x)
      (assertion-violationf who "~s is not an SQLite connection" x)))

  ;; Closing from inside a procedure that one of the connection's calls
  ;; called would free what SQLite is running.
  (define (sqlite-close connection)
    (define who 'sqlite-close)
    (check-connection who connection)
    (release-lost!)
    (deliver
      (let retry ()
        (let* ([connections (connections-to-close connection)]
               [result (call-with-connections connections
                         (lambda ()
                           (cond
                             [(not (equal? connections (connections-to-close connection))) #f]
                             [(not (open? connection)) (void)]
                             [(or (fx> (sqlite-connection-calls connection) 0)
                                  (exists in-hook? connections))
                              (violation who "a connection cannot be closed by a procedure it called"
                                connection)]
                             [else (close! connection) (void)])))])
          (or result (retry))))))

  ;; The interrupt lock keeps a close from freeing the connection during
  ;; sqlite3_interrupt; see close!. The waker takes wake-lock with
  ;; interrupts enabled, as the busy handler holds it while it waits.
  (define (sqlite-interrupt connection)
    (check-connection 'sqlite-interrupt connection)
    (let ([lock (sqlite-connection-interrupt-lock connection)])
      (with-interrupts-disabled
        (mutex-acquire lock)
        (let ([address (sqlite-connection-address connection)])
          (unless (eqv? address 0)
            (sqlite-connection-interrupts-set! connection (fx+ (sqlite-connection-interrupts connection) 1))
            (sqlite3-interrupt address)))
        (mutex-release lock)))
    (with-mutex (sqlite-connection-wake-lock connection)
      (condition-broadcast (sqlite-connection-wake connection))))

  ;; SQLite's own handler sleeps through an interrupt; this one waits on a
  ;; condition that sqlite-interrupt signals. Its delays are those of
  ;; SQLite's default handler.
  (define busy-delays '#(1 2 5 10 15 20 25 25 25 50 50 100))

  (define (busy-wait! connection count)
    (when (fx= count 0)
      (sqlite-connection-busy-start-set! connection (current-time 'time-monotonic)))
    (let ([elapsed (milliseconds-since (sqlite-connection-busy-start connection))]
          [timeout (sqlite-connection-busy-timeout connection)]
          [lock (sqlite-connection-wake-lock connection)])
      (with-mutex lock
        (and (not (interrupted-during-call? connection))
             (< elapsed timeout)
             (let ([delay (min (- timeout elapsed)
                               (if (fx< count (vector-length busy-delays))
                                   (vector-ref busy-delays count)
                                   100))])
               (condition-wait (sqlite-connection-wake connection) lock
                 (make-time 'time-duration (* (modulo delay 1000) 1000000) (quotient delay 1000)))
               #t)))))

  (define (install-busy-handler! connection)
    (let ([entry (foreign-callable __collect_safe
                   (lambda (argument count)
                     (call-from-sqlite connection 0
                       (lambda () (if (busy-wait! connection count) 1 0))))
                   (uptr int) int)])
      (sqlite-connection-busy-entry-set! connection entry)
      (sqlite3-busy-handler (sqlite-connection-address connection)
        (foreign-callable-entry-point entry) 0)))

  (define (sqlite-set-busy-timeout! connection milliseconds)
    (define who 'sqlite-set-busy-timeout!)
    (check-connection who connection)
    (unless (and (fixnum? milliseconds) (fx>= milliseconds 0))
      (assertion-violationf who "~s is not a number of milliseconds" milliseconds))
    (deliver
      (with-connection connection
        (or (connection-problem who connection)
            (sqlite-connection-busy-timeout-set! connection milliseconds)))))

  (define-syntax define-connection-reader
    (syntax-rules ()
      [(_ (name connection) e)
       (define (name connection)
         (check-connection 'name connection)
         (deliver (with-connection connection (or (connection-problem 'name connection) e))))]))

  (define-connection-reader (sqlite-changes connection)
    (sqlite3-changes64 (sqlite-connection-address connection)))
  (define-connection-reader (sqlite-total-changes connection)
    (sqlite3-total-changes64 (sqlite-connection-address connection)))
  (define-connection-reader (sqlite-last-insert-rowid connection)
    (sqlite3-last-insert-rowid (sqlite-connection-address connection)))

  (define (sqlite-autocommit? connection)
    (check-connection 'sqlite-autocommit? connection)
    (autocommit? 'sqlite-autocommit? connection))

  (define (autocommit? who connection)
    (let ([r (deliver
               (with-connection connection
                 (or (connection-problem who connection)
                     (sqlite3-get-autocommit (sqlite-connection-address connection)))))])
      (not (fx= r 0))))

  (define (check-sql who sql)
    (unless (string? sql) (assertion-violationf who "~s is not SQL text" sql))
    (when (string-has-nul? sql)
      (assertion-violationf who "SQL text holds a NUL character: ~s" sql)))

  (define (prepare! who connection sql text start)
    (let ([out (make-immobile-bytevector 8 0)] [tail (make-immobile-bytevector 8 0)]
          [address (sqlite-connection-address connection)]
          [base (object->reference-address text)])
      (let ([code (calling connection
                    (sqlite3-prepare-v3 address (+ base start) (fx- (bytevector-length text) start)
                      SQLITE_PREPARE_PERSISTENT out tail))])
        (keep-live text)
        (let ([failure (take-failure! connection)])
          (cond
            [failure (values failure 0)]
            [(fx= code SQLITE_OK)
             (values (bytevector-u64-native-ref out 0)
                     (fx- (bytevector-u64-native-ref tail 0) base))]
            [else
             ;; An error in SQL that SQLite writes itself, as ALTER TABLE
             ;; does, gives an offset into that text, which can be past the
             ;; end of this one.
             (let ([offset (sqlite3-error-offset address)])
               (values
                 (sqlite-failure who connection code (list sql)
                   (and (fx< -1 offset (fx- (bytevector-length text) start))
                        (byte-offset->index text (fx+ start offset))))
                 0))])))))

  ;; The statement keeps its own copy of the SQL text, which the caller may
  ;; change.
  (define (make-statement! connection sql kind address)
    (let ([s (new-statement connection (string->immutable-string sql) kind address)])
      (lost s)
      s))

  ;; A statement needs exactly one statement of SQL; prepare's tail is
  ;; prepared to find out whether another follows.
  (define (prepare-one! who connection sql kind)
    (let ([text (c-text sql)])
      (let-values ([(address tail) (prepare! who connection sql text 0)])
        (cond
          [(failure? address) address]
          [(eqv? address 0) (violation who "SQL text holds no statement" sql)]
          [else
           (let ([s (make-statement! connection sql kind address)])
             (let more ([tail tail])
               (if (fx>= tail (fx- (bytevector-length text) 1))
                   s
                   (let-values ([(next tail) (prepare! who connection sql text tail)])
                     (cond
                       [(failure? next) (finalize! s) next]
                       [(eqv? next 0) (more (fx- (bytevector-length text) 1))]
                       [else
                        (sqlite3-finalize-halted next)
                        (finalize! s)
                        (violation who "SQL text holds more than one statement" sql)])))))]))))

  (define (sqlite-prepare connection sql)
    (define who 'sqlite-prepare)
    (check-connection who connection)
    (check-sql who sql)
    (release-lost!)
    (deliver
      (with-connection connection
        (or (connection-problem who connection)
            (prepare-one! who connection sql 'own)))))

  (define (check-statement who x)
    (unless (sqlite-statement? x)
      (assertion-violationf who "~s is not an SQLite statement" x)))

  (define (sqlite-finalize s)
    (define who 'sqlite-finalize)
    (check-statement who s)
    (deliver
      (with-connection (sqlite-statement-connection s)
        (let ([connection (sqlite-statement-connection s)])
          (cond
            [(hook-problem who connection)]
            [(eq? (sqlite-statement-state s) 'running)
             (violation who "statement is running and cannot be finalized from a procedure it called" s)]
            [else
             (finalize! s)
             (take-failure! connection)])))))

  (define statement-cache-size 100)

  ;; A cached statement in use is the caller's alone until given back, so
  ;; a query run from inside another's procedure on the same SQL gets a
  ;; temporary statement of its own.
  (define (cached-statement! who connection sql)
    (let* ([slot (cache-ref connection sql)] [s (and slot (cache-slot-statement slot))])
      (cond
        [s (cache-slot-statement-set! slot #f)
           (touch! connection slot)
           s]
        [else
         (release-lost!)
         (if (and (not slot) (make-room! connection))
             (prepare-cached! who connection sql)
             (prepare-one! who connection sql 'temporary))])))

  (define (prepare-cached! who connection sql)
    (let ([s (prepare-one! who connection sql 'cached)])
      (when (sqlite-statement? s)
        (let ([slot (make-cache-slot (sqlite-statement-sql s))])
          (sqlite-statement-slot-set! s slot)
          (hashtable-set! (sqlite-connection-cache connection) (cache-slot-sql slot) slot)
          (hashtable-set! (sqlite-connection-cache-by-identity connection) sql slot)
          (link-first! (sqlite-connection-cache-order connection) slot)))
      s))

  ;; Hashing SQL text costs more than the rest of a short query's work in
  ;; Scheme, so the string object a caller passes is remembered too: most
  ;; SQL is a literal passed again and again. A string changed since is
  ;; told by its text.
  (define (cache-ref connection sql)
    (let ([slot (hashtable-ref (sqlite-connection-cache-by-identity connection) sql #f)])
      (if (and slot (not (cache-slot-removed? slot)) (string=? sql (cache-slot-sql slot)))
          slot
          (let ([slot (hashtable-ref (sqlite-connection-cache connection) sql #f)])
            (when slot (hashtable-set! (sqlite-connection-cache-by-identity connection) sql slot))
            slot))))

  (define (link-first! order slot)
    (let ([first (cache-slot-next order)])
      (cache-slot-previous-set! slot order)
      (cache-slot-next-set! slot first)
      (cache-slot-previous-set! first slot)
      (cache-slot-next-set! order slot)))

  (define (unlink! slot)
    (let ([previous (cache-slot-previous slot)] [next (cache-slot-next slot)])
      (cache-slot-next-set! previous next)
      (cache-slot-previous-set! next previous)))

  (define (touch! connection slot)
    (let ([order (sqlite-connection-cache-order connection)])
      (unless (eq? slot (cache-slot-next order))
        (unlink! slot)
        (link-first! order slot))))

  (define (remove-cached! connection s)
    (let ([slot (sqlite-statement-slot s)])
      (when (and slot (not (cache-slot-removed? slot)))
        (cache-slot-removed?-set! slot #t)
        (unlink! slot)
        (hashtable-delete! (sqlite-connection-cache connection) (cache-slot-sql slot)))))

  ;; Statements in use stay in the order, so the search passes over those.
  (define (make-room! connection)
    (or (fx< (hashtable-size (sqlite-connection-cache connection)) statement-cache-size)
        (let ([order (sqlite-connection-cache-order connection)])
          (let loop ([slot (cache-slot-previous order)])
            (cond
              [(eq? slot order) #f]
              [(cache-slot-statement slot)
               => (lambda (s)
                    (remove-cached! connection s)
                    (finalize! s)
                    #t)]
              [else (loop (cache-slot-previous slot))])))))

  (define (halted? s) (memq (sqlite-statement-state s) '(ready done)))

  (define (reset! s)
    (let ([connection (sqlite-statement-connection s)] [address (sqlite-statement-address s)])
      (if (halted? s)
          (sqlite3-reset-halted address)
          (begin
            (sqlite-statement-state-set! s 'running)
            (calling connection (sqlite3-reset address))))
      (sqlite-statement-state-set! s 'ready)
      (take-failure! connection)))

  (define (give-back! s)
    (let ([connection (sqlite-statement-connection s)])
      (cond
        [(eqv? 0 (sqlite-statement-address s)) #f]
        [(eq? (sqlite-statement-kind s) 'temporary) (finalize! s)]
        [(not (open? connection)) (and (eq? (sqlite-statement-kind s) 'cached) (finalize! s))]
        [else
         (let ([failure (reset! s)])
           (when (eq? (sqlite-statement-kind s) 'cached)
             (sqlite3-clear-bindings (sqlite-statement-address s))
             (cache-slot-statement-set! (sqlite-statement-slot s) s))
           failure)])))

  (define (bindable? v)
    (or (fixnum? v) (flonum? v) (string? v) (bytevector? v) (not v)
        (and (bignum? v) (<= #x-8000000000000000 v #x7FFFFFFFFFFFFFFF))))

  (define (named-argument? v) (and (pair? v) (string? (car v))))

  (define (check-bindable who v)
    (unless (bindable? v)
      (assertion-violationf who
        "~s is not an SQL value: an integer of 64 bits, a flonum, a string, a bytevector or #f" v)))

  (define (check-arguments who arguments)
    (cond
      [(null? arguments) (void)]
      [(named-argument? (car arguments))
       (for-each
         (lambda (a)
           (unless (and (named-argument? a) (not (string-has-nul? (car a))))
             (assertion-violationf who "~s is not a (name . value) pair like the first argument" a))
           (check-bindable who (cdr a)))
         arguments)]
      [else (for-each (lambda (a) (check-bindable who a)) arguments)]))

  (define (bind-value! address i v)
    (cond
      [(fixnum? v) (sqlite3-bind-int64 address i v)]
      [(flonum? v) (sqlite3-bind-double address i v)]
      [(string? v)
       (let ([bytes (string->utf8 v)])
         (sqlite3-bind-text64 address i bytes (bytevector-length bytes) SQLITE_TRANSIENT SQLITE_UTF8))]
      [(bytevector? v)
       (sqlite3-bind-blob64 address i v (bytevector-length v) SQLITE_TRANSIENT)]
      [(not v) (sqlite3-bind-null address i)]
      [else (sqlite3-bind-int64 address i v)]))

  ;; The arguments were checked by check-arguments.
  (define (bind! who s arguments)
    (let* ([connection (sqlite-statement-connection s)]
           [failure (and (not (eq? (sqlite-statement-state s) 'ready)) (reset! s))]
           [address (sqlite-statement-address s)]
           [count (sqlite3-bind-parameter-count address)])
      (define (bound code)
        (if (fx= code SQLITE_OK) #f (sqlite-failure who connection code (list (sqlite-statement-sql s)) #f)))
      (cond
        [failure failure]
        [(and (pair? arguments) (named-argument? (car arguments)))
         (let ([given (make-eqv-hashtable)])
           (let loop ([arguments arguments])
             (cond
               [(null? arguments)
                (and (not (fx= (hashtable-size given) count))
                     (violation who
                       (format "statement has ~a parameters, of which ~a were given by name" count
                         (hashtable-size given))
                       (sqlite-statement-sql s)))]
               [else
                (let* ([name (caar arguments)] [i (sqlite3-bind-parameter-index address name)])
                  (cond
                    [(fx= i 0) (violation who "statement has no parameter of this name" name (sqlite-statement-sql s))]
                    [(hashtable-contains? given i) (violation who "parameter given twice" name)]
                    [else
                     (hashtable-set! given i #t)
                     (or (bound (bind-value! address i (cdar arguments)))
                         (loop (cdr arguments)))]))])))]
        [(not (fx= (length arguments) count))
         (violation who (format "statement has ~a parameters, but ~a values were given" count (length arguments))
           (sqlite-statement-sql s))]
        [else
         (let loop ([arguments arguments] [i 1])
           (and (pair? arguments)
                (or (bound (bind-value! address i (car arguments)))
                    (loop (cdr arguments) (fx+ i 1)))))])))

  (define (sqlite-bind! s . arguments)
    (define who 'sqlite-bind!)
    (check-statement who s)
    (check-arguments who arguments)
    (deliver
      (with-connection (sqlite-statement-connection s)
        (or (statement-problem who s)
            (bind! who s arguments)
            (void)))))

  (define (sqlite-reset! s)
    (define who 'sqlite-reset!)
    (check-statement who s)
    (deliver
      (with-connection (sqlite-statement-connection s)
        (or (statement-problem who s)
            (reset! s)
            (void)))))

  ;; A statement's columns can change only when SQLite prepares it again,
  ;; which happens before its first row.
  (define (step! who s)
    (let ([connection (sqlite-statement-connection s)]
          [address (sqlite-statement-address s)]
          [first? (not (eq? (sqlite-statement-state s) 'row))])
      (sqlite-statement-state-set! s 'running)
      (let* ([code (calling connection (sqlite3-step address))]
             [failure (take-failure! connection)])
        (cond
          [(and (fx= code SQLITE_ROW) (not failure))
           (sqlite-statement-state-set! s 'row)
           (when first? (sqlite-statement-columns-set! s (sqlite3-column-count address)))
           #t]
          [(and (fx= code SQLITE_DONE) (not failure))
           (sqlite-statement-state-set! s 'done)
           #f]
          [else
           (let ([failure (or failure
                              (sqlite-failure who connection code (list (sqlite-statement-sql s)) #f))])
             (reset! s)
             failure)]))))

  (define (sqlite-step s)
    (define who 'sqlite-step)
    (check-statement who s)
    (deliver
      (with-connection (sqlite-statement-connection s)
        (or (statement-problem who s)
            (step! who s)))))

  (define (column-text who address i)
    (let ([p (sqlite3-column-text address i)])
      (if (eqv? p 0)
          (if (fx= (sqlite3-column-type address i) SQLITE_NULL) #f (out-of-memory who))
          (let* ([n (sqlite3-column-bytes address i)] [bytes (make-bytevector n)])
            (memcpy-from-c bytes p n)
            (or (utf8->text bytes)
                (make-failure
                  (decoding-condition who "column's text is not UTF-8"
                    (list i (c-string->string (sqlite3-column-name address i))))))))))

  (define (column-blob who address i)
    (let ([p (sqlite3-column-blob address i)])
      (if (eqv? p 0)
          (let ([type (sqlite3-column-type address i)])
            (cond
              [(fx= type SQLITE_NULL) #f]
              [(fx= 0 (sqlite3-column-bytes address i)) (make-bytevector 0)]
              [else (out-of-memory who)]))
          (let* ([n (sqlite3-column-bytes address i)] [bytes (make-bytevector n)])
            (memcpy-from-c bytes p n)
            bytes))))

  (define (column-value who address i)
    (let ([type (sqlite3-column-type address i)])
      (cond
        [(fx= type SQLITE_INTEGER) (sqlite3-column-int64 address i)]
        [(fx= type SQLITE_FLOAT) (sqlite3-column-double address i)]
        [(fx= type SQLITE_TEXT) (column-text who address i)]
        [(fx= type SQLITE_BLOB) (column-blob who address i)]
        [else #f])))

  (define (row-problem who s i)
    (cond
      [(statement-problem who s)]
      [(not (eq? (sqlite-statement-state s) 'row)) (violation who "statement has no row" s)]
      [(not (and (fixnum? i) (fx<= 0 i) (fx< i (sqlite-statement-columns s))))
       (violation who "index is not a column of the row" i)]
      [else #f]))

  (define-syntax define-column-reader
    (syntax-rules ()
      [(_ (name s address i) e)
       (define (name s i)
         (check-statement 'name s)
         (deliver
           (with-connection (sqlite-statement-connection s)
             (or (row-problem 'name s i)
                 (let ([address (sqlite-statement-address s)]) e)))))]))

  (define-column-reader (sqlite-column-integer s address i)
    (let ([v (sqlite3-column-int64 address i)])
      (if (and (eqv? v 0) (fx= (sqlite3-column-type address i) SQLITE_NULL)) #f v)))

  (define-column-reader (sqlite-column-real s address i)
    (let ([v (sqlite3-column-double address i)])
      (if (and (fl= v 0.0) (fx= (sqlite3-column-type address i) SQLITE_NULL)) #f v)))

  (define-column-reader (sqlite-column-text s address i)
    (column-text 'sqlite-column-text address i))

  (define-column-reader (sqlite-column-blob s address i)
    (column-blob 'sqlite-column-blob address i))

  (define-column-reader (sqlite-column-ref s address i)
    (column-value 'sqlite-column-ref address i))

  (define-column-reader (sqlite-column-type s address i)
    (let ([type (sqlite3-column-type address i)])
      (cond
        [(fx= type SQLITE_INTEGER) 'integer]
        [(fx= type SQLITE_FLOAT) 'real]
        [(fx= type SQLITE_TEXT) 'text]
        [(fx= type SQLITE_BLOB) 'blob]
        [else 'null])))

  (define (sqlite-column-count s)
    (define who 'sqlite-column-count)
    (check-statement who s)
    (deliver
      (with-connection (sqlite-statement-connection s)
        (or (statement-problem who s)
            (sqlite3-column-count (sqlite-statement-address s))))))

  (define (sqlite-column-name s i)
    (define who 'sqlite-column-name)
    (check-statement who s)
    (deliver
      (with-connection (sqlite-statement-connection s)
        (or (statement-problem who s)
            (let ([address (sqlite-statement-address s)])
              (if (and (fixnum? i) (fx<= 0 i) (fx< i (sqlite3-column-count address)))
                  (let ([p (sqlite3-column-name address i)])
                    (if (eqv? p 0) (out-of-memory who) (c-string->string p)))
                  (violation who "index is not a column of the statement" i)))))))

  (define (check-procedure who x)
    (unless (procedure? x) (assertion-violationf who "~s is not a procedure" x)))

  (define (check-source who connection sql)
    (cond
      [(string? sql) (check-sql who sql)]
      [(sqlite-statement? sql)
       (unless (eq? (sqlite-statement-connection sql) connection)
         (assertion-violationf who "~s belongs to another connection" sql))]
      [else (assertion-violationf who "~s is neither SQL text nor a statement" sql)]))

  (define (take-statement! who connection sql arguments)
    (or (connection-problem who connection)
        (let ([s (if (string? sql) (cached-statement! who connection sql) sql)])
          (cond
            [(failure? s) s]
            [(statement-problem who s)]
            [(bind! who s arguments) => (lambda (failure) (give-back! s) failure)]
            [else s]))))

  (define (serious? c) (or (not (condition? c)) (serious-condition? c)))

  (define (with-statement who connection sql arguments proc)
    (let ([s (deliver (with-connection connection (take-statement! who connection sql arguments)))]
          [given-back? #f])
      (define (give-back-once!)
        (and (not given-back?)
             (begin (set! given-back? #t) (give-back! s))))
      (define (next! read last?)
        (deliver
          (with-connection connection
            (let ([r (or (and given-back? (violation who "query has ended" s))
                         (statement-problem who s)
                         (let ([r (step! who s)])
                           (if (eq? r #t) (read who s) r)))])
              (if (or last? (not r) (failure? r))
                  (let ([failure (give-back-once!)])
                    (if (and failure (not (failure? r))) failure r))
                  r)))))
      (let ([result (proc next! (lambda () (with-connection connection (give-back-once!))))])
        (unless given-back? (deliver (with-connection connection (give-back-once!))))
        result)))

  ;; A serious condition gives the statement back when its raise leaves the
  ;; caller's procedure, and not when a handler returns to it, as the rows
  ;; then go on. Any other condition passes on without a winder, since a
  ;; guard that does not catch it leaves and re-enters on its way to a
  ;; handler that may return; a statement such a condition does leave is
  ;; released once lost, as after any escape.
  (define (with-statement-calling who connection sql arguments proc)
    (with-statement who connection sql arguments
      (lambda (next! give-back-early!)
        (with-exception-handler
          (lambda (c)
            (if (serious? c)
                (call-leaving (lambda () (raise-continuable c)) give-back-early!)
                (raise-continuable c)))
          (lambda () (proc next!))))))

  ;; The winder exists only while a condition passes to outer handlers, so
  ;; an engine that suspends the thunk that raised it does not run it.
  (define (call-leaving thunk leave!)
    (let ([returned? #f])
      (dynamic-wind
        void
        (lambda ()
          (call-with-values thunk
            (lambda results
              (set! returned? #t)
              (apply values results))))
        (lambda () (unless returned? (leave!))))))

  (define (read-row-list who s)
    (let ([address (sqlite-statement-address s)])
      (let loop ([i (fx- (sqlite-statement-columns s) 1)] [row '()])
        (if (fx< i 0)
            row
            (let ([v (column-value who address i)])
              (if (failure? v) v (loop (fx- i 1) (cons v row))))))))

  (define (read-row-vector who s)
    (let* ([address (sqlite-statement-address s)]
           [n (sqlite-statement-columns s)]
           [row (make-vector n)])
      (let loop ([i 0])
        (if (fx= i n)
            row
            (let ([v (column-value who address i)])
              (if (failure? v) v (begin (vector-set! row i v) (loop (fx+ i 1)))))))))

  (define (read-nothing who s) #t)

  (define (check-whole who connection sql arguments)
    (check-connection who connection)
    (check-source who connection sql)
    (check-arguments who arguments))

  (define (sqlite-fold proc init connection sql . arguments)
    (define who 'sqlite-fold)
    (check-procedure who proc)
    (check-whole who connection sql arguments)
    (with-statement-calling who connection sql arguments
      (lambda (next!)
        (let loop ([acc init])
          (let ([row (next! read-row-list #f)])
            (if row (loop (apply proc acc row)) acc))))))

  (define (sqlite-for-each proc connection sql . arguments)
    (define who 'sqlite-for-each)
    (check-procedure who proc)
    (check-whole who connection sql arguments)
    (with-statement-calling who connection sql arguments
      (lambda (next!)
        (let loop ()
          (let ([row (next! read-row-list #f)])
            (when row (apply proc row) (loop)))))))

  (define (sqlite-rows connection sql . arguments)
    (define who 'sqlite-rows)
    (check-whole who connection sql arguments)
    (with-statement who connection sql arguments
      (lambda (next! give-back-early!)
        (let loop ([rows '()])
          (let ([row (next! read-row-vector #f)])
            (if row (loop (cons row rows)) (reverse rows)))))))

  (define (sqlite-row connection sql . arguments)
    (define who 'sqlite-row)
    (check-whole who connection sql arguments)
    (with-statement who connection sql arguments
      (lambda (next! give-back-early!) (next! read-row-vector #t))))

  (define (sqlite-value connection sql . arguments)
    (define who 'sqlite-value)
    (check-whole who connection sql arguments)
    (let ([row (with-statement who connection sql arguments
                 (lambda (next! give-back-early!) (next! read-row-vector #t)))])
      (cond
        [(not row)
         (raise
           (condition (make-sqlite-no-row-error) (make-who-condition who)
             (make-message-condition "query returned no row")
             (make-irritants-condition (list (if (string? sql) sql (sqlite-statement-sql sql))))))]
        [else (vector-ref row 0)])))

  (define (run! who connection sql arguments)
    (with-statement who connection sql arguments
      (lambda (next! give-back-early!)
        (let loop ()
          (when (next! read-nothing #f) (loop))))))

  (define (sqlite-execute connection sql . arguments)
    (define who 'sqlite-execute)
    (check-whole who connection sql arguments)
    (run! who connection sql arguments))

  (define (sqlite-execute-script connection sql)
    (define who 'sqlite-execute-script)
    (check-connection who connection)
    (check-sql who sql)
    (release-lost!)
    (let ([sql (string->immutable-string sql)] [text (c-text sql)])
      (let loop ([start 0])
        (unless (fx>= start (fx- (bytevector-length text) 1))
          (loop
            (deliver
              (with-connection connection
                (or (connection-problem who connection)
                    (let-values ([(address tail) (prepare! who connection sql text start)])
                      (cond
                        [(failure? address) address]
                        [(eqv? address 0) (fx- (bytevector-length text) 1)]
                        [else
                         (let ([s (new-statement connection sql 'temporary address)])
                           (let run ()
                             (let ([r (step! who s)])
                               (cond
                                 [(eq? r #t) (run)]
                                 [(failure? r) (finalize! s) r]
                                 [else (finalize! s) tail]))))]))))))))))

  (define savepoint "\"sqlite-transaction\"")

  (define (run-sql! who connection sql)
    (run! who connection sql '()))

  (define (transaction-begin-sql mode)
    (case mode
      [(deferred) "BEGIN DEFERRED"]
      [(immediate) "BEGIN IMMEDIATE"]
      [else "BEGIN EXCLUSIVE"]))

  (define sqlite-begin
    (case-lambda
      [(connection) (sqlite-begin connection 'deferred)]
      [(connection mode)
       (define who 'sqlite-begin)
       (check-connection who connection)
       (check-choice who (sqlite-transaction-modes) mode)
       (run-sql! who connection (transaction-begin-sql mode))]))

  (define (sqlite-commit connection)
    (check-connection 'sqlite-commit connection)
    (run-sql! 'sqlite-commit connection "COMMIT"))

  (define (sqlite-rollback connection)
    (check-connection 'sqlite-rollback connection)
    (run-sql! 'sqlite-rollback connection "ROLLBACK"))

  ;; Any condition that reaches the transaction rolls it back and is raised
  ;; again, as Racket's call-with-transaction and sql-de-lite do. A winder
  ;; would also roll back a transaction whose thread an engine or a
  ;; coroutine merely suspended, and one that exists only while a condition
  ;; passes to outer handlers runs when a guard there leaves to test its
  ;; clauses and re-enters to pass the condition on, after which the thunk
  ;; could go on outside the transaction. When SQLite has already rolled
  ;; back, as an interrupt or ON CONFLICT ROLLBACK does, autocommit is back
  ;; on and nothing is left to undo.
  (define sqlite-call-with-transaction
    (case-lambda
      [(connection thunk) (call-with-transaction 'sqlite-call-with-transaction connection thunk #f)]
      [(connection thunk mode)
       (check-choice 'sqlite-call-with-transaction (sqlite-transaction-modes) mode)
       (call-with-transaction 'sqlite-call-with-transaction connection thunk mode)]))

  (define (call-with-transaction who connection thunk mode)
    (check-connection who connection)
    (check-procedure who thunk)
    (let ([outer? (autocommit? who connection)])
      (when (and mode (not outer?))
        (assertion-violationf who "a transaction inside another cannot have a mode: ~s" mode))
      (let ([finished? #f])
        (define (undo!)
          (unless finished?
            (set! finished? #t)
            (when (in-transaction? connection)
              (if outer?
                  (run-sql! who connection "ROLLBACK")
                  (begin
                    (run-sql! who connection (string-append "ROLLBACK TO " savepoint))
                    (run-sql! who connection (string-append "RELEASE " savepoint)))))))
        (define (undoing thunk)
          (guard (c [#t (undo!) (raise c)])
            (thunk)))
        (run-sql! who connection
          (if outer? (transaction-begin-sql (or mode 'deferred)) (string-append "SAVEPOINT " savepoint)))
        (call-with-values
          (lambda () (undoing thunk))
          (lambda results
            (unless finished?
              (undoing
                (lambda ()
                  (run-sql! who connection (if outer? "COMMIT" (string-append "RELEASE " savepoint)))
                  (set! finished? #t))))
            (apply values results))))))

  ;; A closed connection has nothing left to roll back.
  (define (in-transaction? connection)
    (with-connection connection
      (and (open? connection) (fx= 0 (sqlite3-get-autocommit (sqlite-connection-address connection))))))

  (define (value->scheme who v)
    (let ([type (sqlite3-value-type v)])
      (cond
        [(fx= type SQLITE_INTEGER) (sqlite3-value-int64 v)]
        [(fx= type SQLITE_FLOAT) (sqlite3-value-double v)]
        [(fx= type SQLITE_TEXT)
         (let ([p (sqlite3-value-text v)])
           (when (eqv? p 0) (raise (failure-object (out-of-memory who))))
           (let ([bytes (bytes-at p (sqlite3-value-bytes v))])
             (or (utf8->text bytes)
                 (raise (decoding-condition who "argument's text is not UTF-8" (list bytes))))))]
        [(fx= type SQLITE_BLOB)
         (let ([p (sqlite3-value-blob v)])
           (if (eqv? p 0) (make-bytevector 0) (bytes-at p (sqlite3-value-bytes v))))]
        [else #f])))

  (define (bytes-at address n)
    (let ([bytes (make-bytevector n)])
      (unless (fx= n 0) (memcpy-from-c bytes address n))
      bytes))

  (define (arguments->list who count argv)
    (let loop ([i (fx- count 1)] [arguments '()])
      (if (fx< i 0)
          arguments
          (loop (fx- i 1)
                (cons (value->scheme who (foreign-ref 'uptr argv (fx* i (foreign-sizeof 'uptr))))
                      arguments)))))

  (define (set-result! who context v)
    (check-bindable who v)
    (cond
      [(fixnum? v) (sqlite3-result-int64 context v)]
      [(flonum? v) (sqlite3-result-double context v)]
      [(string? v)
       (let ([bytes (string->utf8 v)])
         (sqlite3-result-text64 context bytes (bytevector-length bytes) SQLITE_TRANSIENT SQLITE_UTF8))]
      [(bytevector? v) (sqlite3-result-blob64 context v (bytevector-length v) SQLITE_TRANSIENT)]
      [(not v) (sqlite3-result-null context)]
      [else (sqlite3-result-int64 context v)]))

  ;; The statement fails with this message; the condition the procedure
  ;; raised is what its caller receives.
  (define (fail-context! context)
    (let ([message (string->utf8 "a Scheme procedure called from SQL raised a condition")])
      (sqlite3-result-error context message (bytevector-length message))))

  (define (function-flags who options)
    (check-options who options (enum-set-universe (sqlite-function-options)))
    (fxior SQLITE_UTF8
      (if (enum-set-member? 'deterministic options) SQLITE_DETERMINISTIC 0)
      (if (enum-set-member? 'direct-only options) SQLITE_DIRECTONLY 0)
      (if (enum-set-member? 'innocuous options) SQLITE_INNOCUOUS 0)))

  (define (check-arity who arity)
    (unless (and (fixnum? arity) (fx<= -1 arity 127))
      (assertion-violationf who "~s is not an arity from -1 to 127" arity)))

  ;; SQLite keeps the entry points it is given; the code objects behind
  ;; them stay reachable from the connection until SQLite drops them.
  ;; SQLite folds only ASCII letters in function and collation names, so
  ;; folding any other letter would let one registration drop another's
  ;; code while SQLite still calls it.
  (define (sql-name-key name)
    (let ([key (string-copy name)])
      (let loop ([i 0])
        (if (fx= i (string-length key))
            key
            (let ([c (string-ref key i)])
              (when (char<=? #\A c #\Z) (string-set! key i (char-downcase c)))
              (loop (fx+ i 1)))))))

  (define (register! who connection key irritant callables register)
    (deliver
      (with-connection connection
        (or (connection-problem who connection)
            (let ([code (register (sqlite-connection-address connection))])
              (cond
                [(fx= code SQLITE_OK)
                 (if (null? callables)
                     (hashtable-delete! (sqlite-connection-callables connection) key)
                     (hashtable-set! (sqlite-connection-callables connection) key callables))
                 (void)]
                [else (sqlite-failure who connection code (list irritant) #f)]))))))

  (define (register-function! who connection name arity flags callables x-func x-step x-final)
    (register! who connection (list 'function (sql-name-key name) arity) name callables
      (lambda (address)
        (sqlite3-create-function-v2 address name arity flags 0 x-func x-step x-final 0))))

  (define sqlite-create-function!
    (case-lambda
      [(connection name arity proc)
       (sqlite-create-function! connection name arity proc (sqlite-function-options))]
      [(connection name arity proc options)
       (define who 'sqlite-create-function!)
       (check-connection who connection)
       (check-name who "function name" name)
       (check-arity who arity)
       (check-procedure who proc)
       (let* ([flags (function-flags who options)]
              [entry (foreign-callable __collect_safe
                       (lambda (context count argv)
                         (call-from-sqlite connection (lambda () (fail-context! context))
                           (lambda ()
                             (set-result! who context (apply proc (arguments->list who count argv))))))
                       (uptr int uptr) void)])
         (register-function! who connection name arity flags (list entry)
           (foreign-callable-entry-point entry) 0 0))]))

  ;; SQLite calls the final step for every group it started, including when
  ;; the statement fails or is reset.
  (define sqlite-create-aggregate!
    (case-lambda
      [(connection name arity init step final)
       (sqlite-create-aggregate! connection name arity init step final (sqlite-function-options))]
      [(connection name arity init step final options)
       (define who 'sqlite-create-aggregate!)
       (check-connection who connection)
       (check-name who "function name" name)
       (check-arity who arity)
       (check-procedure who step)
       (check-procedure who final)
       (let ([flags (function-flags who options)] [states (make-eqv-hashtable)] [next-key 0])
         (define (group-key context)
           (let ([p (sqlite3-aggregate-context context 8)])
             (when (eqv? p 0) (raise (failure-object (out-of-memory who))))
             (let ([key (foreign-ref 'integer-64 p 0)])
               (if (eqv? key 0)
                   (begin
                     (set! next-key (+ next-key 1))
                     (foreign-set! 'integer-64 p 0 next-key)
                     next-key)
                   key))))
         (define (take-state! context)
           (let ([p (sqlite3-aggregate-context context 0)])
             (if (eqv? p 0)
                 init
                 (let* ([key (foreign-ref 'integer-64 p 0)] [state (hashtable-ref states key init)])
                   (hashtable-delete! states key)
                   state))))
         (let ([step-entry
                (foreign-callable __collect_safe
                  (lambda (context count argv)
                    (call-from-sqlite connection (lambda () (fail-context! context))
                      (lambda ()
                        (let ([key (group-key context)])
                          (hashtable-set! states key
                            (apply step (hashtable-ref states key init)
                              (arguments->list who count argv)))))))
                  (uptr int uptr) void)]
               [final-entry
                (foreign-callable __collect_safe
                  (lambda (context)
                    (let ([state (take-state! context)])
                      (if (sqlite-connection-failure connection)
                          (sqlite3-result-null context)
                          (call-from-sqlite connection (lambda () (fail-context! context))
                            (lambda () (set-result! who context (final state)))))))
                  (uptr) void)])
           (register-function! who connection name arity flags (list step-entry final-entry)
             0 (foreign-callable-entry-point step-entry) (foreign-callable-entry-point final-entry))))]))

  (define (sqlite-remove-function! connection name arity)
    (define who 'sqlite-remove-function!)
    (check-connection who connection)
    (check-name who "function name" name)
    (check-arity who arity)
    (register-function! who connection name arity SQLITE_UTF8 '() 0 0 0))

  (define (register-collation! who connection name callables entry)
    (register! who connection (list 'collation (sql-name-key name)) name callables
      (lambda (address)
        (sqlite3-create-collation-v2 address name SQLITE_UTF8 0 entry 0))))

  ;; SQLite gives a collation no way to stop the statement: one that raises
  ;; compares equal until the statement ends, and its condition is raised
  ;; then.
  (define (sqlite-create-collation! connection name compare)
    (define who 'sqlite-create-collation!)
    (check-connection who connection)
    (check-name who "collation name" name)
    (check-procedure who compare)
    (let ([entry (foreign-callable __collect_safe
                   (lambda (argument n1 p1 n2 p2)
                     (define (text n p)
                       (let ([bytes (bytes-at p n)])
                         (or (utf8->text bytes)
                             (raise (decoding-condition who "text to compare is not UTF-8" (list bytes))))))
                     (if (sqlite-connection-failure connection)
                         0
                         (call-hook-from-sqlite connection (lambda () 0)
                           (lambda ()
                             (let ([r (compare (text n1 p1) (text n2 p2))])
                               (unless (and (integer? r) (exact? r))
                                 (assertion-violationf who "~s returned ~s, not an exact integer" compare r))
                               (cond [(< r 0) -1] [(> r 0) 1] [else 0]))))))
                   (uptr int uptr int uptr) int)])
      (register-collation! who connection name (list entry) (foreign-callable-entry-point entry))))

  (define (sqlite-remove-collation! connection name)
    (define who 'sqlite-remove-collation!)
    (check-connection who connection)
    (check-name who "collation name" name)
    (register-collation! who connection name '() 0))

  (define (set-hook! who connection key proc make-entry register)
    (check-connection who connection)
    (unless (or (not proc) (procedure? proc))
      (assertion-violationf who "~s is neither a procedure nor #f" proc))
    (deliver
      (with-connection connection
        (or (connection-problem who connection)
            (let ([entry (and proc (make-entry proc))])
              (register (sqlite-connection-address connection)
                (if entry (foreign-callable-entry-point entry) 0) 0)
              (if entry
                  (hashtable-set! (sqlite-connection-callables connection) key (list entry))
                  (hashtable-delete! (sqlite-connection-callables connection) key))
              (void))))))

  (define (sqlite-set-commit-hook! connection proc)
    (set-hook! 'sqlite-set-commit-hook! connection 'commit proc
      (lambda (proc)
        (foreign-callable __collect_safe
          (lambda (argument)
            (call-hook-from-sqlite connection (lambda () 1)
              (lambda () (if (proc) 0 1))))
          (uptr) int))
      sqlite3-commit-hook))

  (define (sqlite-set-rollback-hook! connection proc)
    (set-hook! 'sqlite-set-rollback-hook! connection 'rollback proc
      (lambda (proc)
        (foreign-callable __collect_safe
          (lambda (argument)
            (call-hook-from-sqlite connection void (lambda () (proc))))
          (uptr) void))
      sqlite3-rollback-hook))

  (define (sqlite-set-update-hook! connection proc)
    (set-hook! 'sqlite-set-update-hook! connection 'update proc
      (lambda (proc)
        (foreign-callable __collect_safe
          (lambda (argument operation database table rowid)
            (call-hook-from-sqlite connection void
              (lambda ()
                (proc (cond
                        [(fx= operation SQLITE_INSERT) 'insert]
                        [(fx= operation SQLITE_UPDATE) 'update]
                        [else 'delete])
                      (c-string->string database)
                      (c-string->string table)
                      rowid))))
          (uptr int uptr uptr integer-64) void))
      sqlite3-update-hook))

  (define (c-string-or-false address)
    (and (not (eqv? address 0)) (c-string->string address)))

  ;; The statement cache needs no clearing here: SQLite expires every
  ;; prepared statement when an authorizer is set, so one cached or
  ;; prepared earlier is asked about when it next starts.
  (define (sqlite-set-authorizer! connection proc)
    (define who 'sqlite-set-authorizer!)
    (set-hook! who connection 'authorizer proc
      (lambda (proc)
        (foreign-callable __collect_safe
          (lambda (argument action first second database source)
            (call-hook-from-sqlite connection (lambda () SQLITE_DENY)
              (lambda ()
                (let ([answer (proc (vector-ref authorizer-actions action)
                                (c-string-or-false first) (c-string-or-false second)
                                (c-string-or-false database) (c-string-or-false source))])
                  (cond
                    [(eq? answer #t) SQLITE_OK]
                    [(not answer) SQLITE_DENY]
                    [(eq? answer 'ignore) SQLITE_IGNORE]
                    [else
                     (assertion-violationf who "~s returned ~s, not #t, #f or ignore"
                       proc answer)])))))
          (uptr int uptr uptr uptr uptr) int))
      sqlite3-set-authorizer))

  (define (check-schema who x)
    (check-name who "database name" x))

  ;; SQLite forbids any use of the destination until the backup finishes.
  (define make-sqlite-backup
    (case-lambda
      [(source destination) (make-sqlite-backup source destination "main" "main")]
      [(source destination source-name destination-name)
       (define who 'make-sqlite-backup)
       (check-connection who source)
       (check-schema who source-name)
       (check-connection who destination)
       (check-schema who destination-name)
       (when (eq? source destination)
         (assertion-violationf who "~s cannot be backed up into itself" source))
       (release-lost!)
       (let ([source-text (c-text source-name)] [destination-text (c-text destination-name)])
         (deliver
           (call-with-connections (in-opening-order source destination)
             (lambda ()
               (or (connection-problem who source)
                   (connection-problem who destination)
                   (let ([address (sqlite3-backup-init (sqlite-connection-address destination)
                                    destination-text (sqlite-connection-address source) source-text)])
                     (if (eqv? address 0)
                         (sqlite-failure who destination
                           (sqlite3-extended-errcode (sqlite-connection-address destination))
                           (list source-name destination-name) #f)
                         (let ([backup (new-backup source destination address)])
                           (lost backup)
                           (set-connection-backup! destination backup)
                           backup))))))))]))

  (define (check-backup who x)
    (unless (sqlite-backup? x) (assertion-violationf who "~s is not an SQLite backup" x)))

  (define (with-backup backup thunk)
    (call-with-connections (backup-connections backup) thunk))

  (define (sqlite-backup-step backup pages)
    (define who 'sqlite-backup-step)
    (check-backup who backup)
    (unless (and (fixnum? pages) (fx<= #x-80000000 pages #x7FFFFFFF))
      (assertion-violationf who "~s is not a number of pages" pages))
    (deliver
      (with-backup backup
        (lambda ()
          (let ([source (sqlite-backup-source backup)] [destination (sqlite-backup-destination backup)])
            (cond
              [(hook-problem who source)]
              [(hook-problem who destination)]
              [(eqv? 0 (sqlite-backup-address backup)) (violation who "backup is finished" backup)]
              [(not (open? source)) (violation who "connection is closed" source)]
              [(not (open? destination)) (violation who "connection is closed" destination)]
              [else
               (let ([code (calling destination
                             (calling source (sqlite3-backup-step (sqlite-backup-address backup) pages)))])
                 (cond
                   [(take-failure! destination)]
                   [(take-failure! source)]
                   [(fx= code SQLITE_DONE) #t]
                   [(fx= code SQLITE_OK) #f]
                   [else (code-failure who code (sqlite3-errstr code) '())]))]))))))

  (define (sqlite-backup-remaining backup)
    (check-backup 'sqlite-backup-remaining backup)
    (with-backup backup
      (lambda ()
        (if (eqv? 0 (sqlite-backup-address backup))
            0
            (sqlite3-backup-remaining (sqlite-backup-address backup))))))

  (define (sqlite-backup-page-count backup)
    (check-backup 'sqlite-backup-page-count backup)
    (with-backup backup
      (lambda ()
        (if (eqv? 0 (sqlite-backup-address backup))
            0
            (sqlite3-backup-pagecount (sqlite-backup-address backup))))))

  (define (sqlite-backup-finish backup)
    (define who 'sqlite-backup-finish)
    (check-backup who backup)
    (deliver
      (with-backup backup
        (lambda ()
          (let ([address (sqlite-backup-address backup)])
            (cond
              [(hook-problem who (sqlite-backup-source backup))]
              [(hook-problem who (sqlite-backup-destination backup))]
              [(eqv? address 0) (void)]
              [else
               (let ([code (begin (sqlite-backup-address-set! backup 0)
                                  (set-connection-backup! (sqlite-backup-destination backup) #f)
                                  (sqlite3-backup-finish address))])
                 (if (fx= code SQLITE_OK)
                     (void)
                     (code-failure who code (sqlite3-errstr code) '())))]))))))

  (define sqlite-open-blob
    (case-lambda
      [(connection table column rowid)
       (sqlite-open-blob connection table column rowid (sqlite-blob-options) "main")]
      [(connection table column rowid options)
       (sqlite-open-blob connection table column rowid options "main")]
      [(connection table column rowid options database)
       (define who 'sqlite-open-blob)
       (check-connection who connection)
       (check-schema who database)
       (check-name who "table name" table)
       (check-name who "column name" column)
       (unless (and (integer? rowid) (exact? rowid) (<= #x-8000000000000000 rowid #x7FFFFFFFFFFFFFFF))
         (assertion-violationf who "~s is not a rowid" rowid))
       (check-options who options (enum-set-universe (sqlite-blob-options)))
       (release-lost!)
       (let ([database-text (c-text database)] [table-text (c-text table)] [column-name-text (c-text column)]
             [out (make-immobile-bytevector 8 0)])
         (deliver
           (with-connection connection
             (or (connection-problem who connection)
                 (let* ([code (calling connection
                               (sqlite3-blob-open (sqlite-connection-address connection) database-text
                                 table-text column-name-text rowid
                                 (if (enum-set-member? 'read-only options) 0 1) out))]
                       [address (bytevector-u64-native-ref out 0)])
                   (cond
                     [(take-failure! connection)
                      => (lambda (failure)
                           (unless (eqv? address 0) (calling connection (sqlite3-blob-close address)))
                           failure)]
                     [(fx= code SQLITE_OK)
                      (let ([blob (new-blob connection address)])
                        (lost blob)
                        blob)]
                     [else (sqlite-failure who connection code (list table column rowid) #f)]))))))]))

  (define (check-blob who x)
    (unless (sqlite-blob? x) (assertion-violationf who "~s is not an SQLite blob" x)))

  (define (blob-problem who blob)
    (cond
      [(connection-problem who (sqlite-blob-connection blob))]
      [(eqv? 0 (sqlite-blob-address blob)) (violation who "blob is closed" blob)]
      [else #f]))

  (define (sqlite-blob-size blob)
    (define who 'sqlite-blob-size)
    (check-blob who blob)
    (deliver
      (with-connection (sqlite-blob-connection blob)
        (or (blob-problem who blob)
            (sqlite3-blob-bytes (sqlite-blob-address blob))))))

  (define (blob-range-problem who blob offset count)
    (let ([size (sqlite3-blob-bytes (sqlite-blob-address blob))])
      (and (not (and (fx<= offset size) (fx<= count (fx- size offset))))
           (violation who "range is not inside the blob" offset count size))))

  (define (check-count who what x)
    (unless (and (fixnum? x) (fx>= x 0)) (assertion-violationf who "~s is not a ~a" x what)))

  (define (sqlite-blob-read blob offset count)
    (define who 'sqlite-blob-read)
    (check-blob who blob)
    (check-count who "blob offset" offset)
    (check-count who "byte count" count)
    (deliver
      (with-connection (sqlite-blob-connection blob)
        (or (blob-problem who blob)
            (blob-range-problem who blob offset count)
            (let* ([bytes (make-immobile-bytevector count)]
                   [code (sqlite3-blob-read (sqlite-blob-address blob) bytes count offset)])
              (if (fx= code SQLITE_OK)
                  bytes
                  (sqlite-failure who (sqlite-blob-connection blob) code '() #f)))))))

  (define (sqlite-blob-write! blob offset bytes)
    (define who 'sqlite-blob-write!)
    (check-blob who blob)
    (check-count who "blob offset" offset)
    (unless (bytevector? bytes) (assertion-violationf who "~s is not a bytevector" bytes))
    (deliver
      (with-connection (sqlite-blob-connection blob)
        (or (blob-problem who blob)
            (blob-range-problem who blob offset (bytevector-length bytes))
            (begin
              (lock-object bytes)
              (let ([code (sqlite3-blob-write (sqlite-blob-address blob) bytes
                            (bytevector-length bytes) offset)])
                (unlock-object bytes)
                (if (fx= code SQLITE_OK)
                    (void)
                    (sqlite-failure who (sqlite-blob-connection blob) code '() #f))))))))

  (define (sqlite-blob-close blob)
    (define who 'sqlite-blob-close)
    (check-blob who blob)
    (deliver
      (with-connection (sqlite-blob-connection blob)
        (let ([connection (sqlite-blob-connection blob)] [address (sqlite-blob-address blob)])
          (cond
            [(hook-problem who connection)]
            [(eqv? address 0) (void)]
            [else
             (sqlite-blob-address-set! blob 0)
             (let ([code (calling connection (sqlite3-blob-close address))])
               (cond
                 [(take-failure! connection)]
                 [(fx= code SQLITE_OK) (void)]
                 [(open? connection) (sqlite-failure who connection code '() #f)]
                 [else (code-failure who code (sqlite3-errstr code) '())]))])))))

  (define sqlite-checkpoint
    (case-lambda
      [(connection) (sqlite-checkpoint connection 'passive #f)]
      [(connection mode) (sqlite-checkpoint connection mode #f)]
      [(connection mode database)
       (define who 'sqlite-checkpoint)
       (check-connection who connection)
       (let ([mode-index (check-choice who (sqlite-checkpoint-modes) mode)])
         (when database (check-schema who database))
         (let ([name (and database (c-text database))]
               [logged (make-immobile-bytevector 4 0)]
               [checkpointed (make-immobile-bytevector 4 0)])
           (deliver
             (with-connection connection
               (or (connection-problem who connection)
                   (let ([code (calling connection
                                 (sqlite3-wal-checkpoint-v2 (sqlite-connection-address connection)
                                   name mode-index logged checkpointed))])
                     (cond
                       [(take-failure! connection)]
                       [(fx= code SQLITE_OK) #t]
                       [else
                        (sqlite-failure who connection code (if database (list database) '()) #f)])))))
           (values (bytevector-s32-native-ref logged 0)
                   (bytevector-s32-native-ref checkpointed 0))))]))

  (define (sqlite-enable-load-extension! connection)
    (define who 'sqlite-enable-load-extension!)
    (check-connection who connection)
    (deliver
      (with-connection connection
        (or (connection-problem who connection)
            (let ([code (sqlite3-db-config-int (sqlite-connection-address connection)
                          SQLITE_DBCONFIG_ENABLE_LOAD_EXTENSION 1 0)])
              (if (fx= code SQLITE_OK)
                  (void)
                  (sqlite-failure who connection code '() #f)))))))

  (define sqlite-load-extension
    (case-lambda
      [(connection path) (load-extension 'sqlite-load-extension connection path #f)]
      [(connection path entry-point)
       (check-name 'sqlite-load-extension "entry point" entry-point)
       (load-extension 'sqlite-load-extension connection path entry-point)]))

  (define (load-extension who connection path entry-point)
    (check-connection who connection)
    (check-name who "file name" path)
    (let ([file (c-text path)] [entry (and entry-point (c-text entry-point))]
          [message (make-immobile-bytevector 8 0)])
      (deliver
        (with-connection connection
          (or (connection-problem who connection)
              (let* ([code (calling connection
                             (sqlite3-load-extension (sqlite-connection-address connection) file
                               entry message))]
                     [text (bytevector-u64-native-ref message 0)]
                     [reason (and (not (fx= code SQLITE_OK))
                                  (if (eqv? text 0) (sqlite3-errstr code) (c-string->string text)))])
                (unless (eqv? text 0) (sqlite3-free text))
                (cond
                  [(take-failure! connection)]
                  [reason (code-failure who code reason (list path))]
                  [else (void)])))))))

  (define (sqlite-limit connection name)
    (define who 'sqlite-limit)
    (check-connection who connection)
    (let ([id (check-choice who (sqlite-limit-names) name)])
      (deliver
        (with-connection connection
          (or (connection-problem who connection)
              (sqlite3-limit (sqlite-connection-address connection) id -1))))))

  (define (sqlite-set-limit! connection name value)
    (define who 'sqlite-set-limit!)
    (check-connection who connection)
    (let ([id (check-choice who (sqlite-limit-names) name)])
      (unless (and (fixnum? value) (fx<= 0 value #x7FFFFFFF))
        (assertion-violationf who "~s is not a limit" value))
      (deliver
        (with-connection connection
          (or (connection-problem who connection)
              (begin (sqlite3-limit (sqlite-connection-address connection) id value) (void)))))))

  (define (status who connection name reset?)
    (check-connection who connection)
    (let ([id (check-choice who (sqlite-status-names) name)]
          [current (make-bytevector 8 0)] [highest (make-bytevector 8 0)])
      (deliver
        (with-connection connection
          (or (connection-problem who connection)
              (let ([code (sqlite3-db-status64 (sqlite-connection-address connection) id current highest
                            (if reset? 1 0))])
                (if (fx= code SQLITE_OK)
                    (cons (bytevector-s64-native-ref current 0) (bytevector-s64-native-ref highest 0))
                    (sqlite-failure who connection code (list name) #f))))))))

  (define (sqlite-status connection name)
    (let ([r (status 'sqlite-status connection name #f)])
      (values (car r) (cdr r))))

  (define (sqlite-reset-status! connection name)
    (status 'sqlite-reset-status! connection name #t)
    (void)))
