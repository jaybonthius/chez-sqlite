(library (support)
  (export scratch-file spawn finishes-within? interrupt-disable-count milliseconds-since now
          sleep-milliseconds full-collect sqlite-error-with-code? memory-in-use)
  (import (chezscheme) (sqlite))

  (define scratch-directory "build/scratch")

  (define (ensure-directory path)
    (unless (file-directory? path)
      (let ([parent (path-parent path)])
        (unless (string=? parent "") (ensure-directory parent)))
      (mkdir path)))

  (define (scratch-file name)
    (ensure-directory scratch-directory)
    (let ([path (string-append scratch-directory "/" name)])
      (for-each
        (lambda (suffix)
          (let ([file (string-append path suffix)])
            (when (file-exists? file) (delete-file file))))
        '("" "-journal" "-wal" "-shm"))
      path))

  (define (spawn thunk)
    (let ([m (make-mutex)] [c (make-condition)] [done? #f] [value #f] [raised #f])
      (fork-thread
        (lambda ()
          (let ([r (guard (x [#t (set! raised (list x)) #f]) (thunk))])
            (with-mutex m
              (set! value r)
              (set! done? #t)
              (condition-broadcast c)))))
      (lambda ()
        (with-mutex m
          (let loop () (unless done? (condition-wait c m) (loop))))
        (if raised (raise (car raised)) value))))

  ;; A thread that never finishes is left behind, so that a test of a hang
  ;; fails instead of hanging.
  (define (finishes-within? ms thunk)
    (let ([m (make-mutex)] [c (make-condition)] [done? #f])
      (fork-thread
        (lambda ()
          (guard (x [#t #f]) (thunk))
          (with-mutex m
            (set! done? #t)
            (condition-broadcast c))))
      (let ([deadline (add-duration (now) (make-time 'time-duration (* (modulo ms 1000) 1000000) (quotient ms 1000)))])
        (with-mutex m
          (let loop ()
            (cond
              [done? #t]
              [(time>=? (now) deadline) #f]
              [else
               (condition-wait c m (make-time 'time-duration 10000000 0))
               (loop)]))))))

  (define (interrupt-disable-count)
    (let ([count (fx- (disable-interrupts) 1)])
      (enable-interrupts)
      count))

  (define (now) (current-time 'time-monotonic))

  (define (milliseconds-since start)
    (let ([d (time-difference (now) start)])
      (+ (* (time-second d) 1000.0) (/ (time-nanosecond d) 1e6))))

  (define (sleep-milliseconds ms)
    (sleep (make-time 'time-duration (* (modulo ms 1000) 1000000) (quotient ms 1000))))

  ;; collect refuses to run while another thread is active; a rendezvous
  ;; waits for every thread to stop.
  (define (full-collect)
    (parameterize ([collect-request-handler (lambda () (collect (collect-maximum-generation)))])
      (collect-rendezvous)))

  (define (sqlite-error-with-code? code)
    (lambda (c) (and (sqlite-error? c) (= (sqlite-error-code c) code))))

  ;; SQLite allocates from the C heap, which Chez's own accounting does not
  ;; see.
  (define malloc-in-use
    (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx))
        (let ()
          (define-ftype statistics
            (struct [blocks-in-use unsigned] [size-in-use size_t] [max-size-in-use size_t]
                    [size-allocated size_t]))
          (define zone-statistics
            (foreign-procedure "malloc_zone_statistics" (uptr (* statistics)) void))
          (lambda ()
            (let ([p (make-ftype-pointer statistics (foreign-alloc (ftype-sizeof statistics)))])
              (zone-statistics 0 p)
              (let ([used (ftype-ref statistics (size-in-use) p)])
                (foreign-free (ftype-pointer-address p))
                used))))
        (let ()
          (define-ftype statistics
            (struct [arena size_t] [ordblks size_t] [smblks size_t] [hblks size_t] [hblkhd size_t]
                    [usmblks size_t] [fsmblks size_t] [uordblks size_t] [fordblks size_t]
                    [keepcost size_t]))
          (define mallinfo2 (foreign-procedure "mallinfo2" () (& statistics)))
          (lambda ()
            (let ([p (make-ftype-pointer statistics (foreign-alloc (ftype-sizeof statistics)))])
              (mallinfo2 p)
              (let ([used (+ (ftype-ref statistics (uordblks) p) (ftype-ref statistics (hblkhd) p))])
                (foreign-free (ftype-pointer-address p))
                used))))))

  (define (memory-in-use)
    (full-collect)
    (values (malloc-in-use) (bytes-allocated))))
