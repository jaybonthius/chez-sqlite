(import (chezscheme) (test) (sqlite) (support))

(define extension "build/extension/rot13.so")

(test "an extension cannot be loaded until loading is enabled for the connection"
  (let ([db (sqlite-open ":memory:")])
    (check-raises sqlite-error? (sqlite-load-extension db extension))
    (sqlite-enable-load-extension! db)
    (sqlite-load-extension db extension)
    (check-equal? "uryyb" (sqlite-value db "SELECT rot13('hello')"))
    (sqlite-close db)))

(test "enabling the C interface leaves SQL's load_extension off"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-enable-load-extension! db)
    (check-raises sqlite-error? (sqlite-value db "SELECT load_extension(?)" extension))
    (sqlite-close db)))

(test "an entry point may be named, and a missing file or entry point fails with SQLite's message"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-enable-load-extension! db)
    (sqlite-load-extension db extension "sqlite3_rot_init")
    (let ([c (guard (c [(sqlite-error? c) c]) (sqlite-load-extension db extension "no_such_entry"))])
      (check (sqlite-error? c))
      (check (string? (condition-message c))))
    (check-raises sqlite-error? (sqlite-load-extension db "build/extension/missing.so"))
    (check-raises assertion-violation? (sqlite-load-extension db 'rot13))
    (sqlite-close db)))

(test "a condition raised while an extension starts reaches the load, not a later call"
  (let ([db (sqlite-open ":memory:")]
        [stop? (lambda (c) (eq? c 'stop))])
    (sqlite-enable-load-extension! db)
    (sqlite-set-authorizer! db (lambda (action . rest) (if (eq? action 'create-table) (raise 'stop) #t)))
    (check-raises stop? (sqlite-load-extension db "build/extension/startup.so"))
    (check-equal? 1 (sqlite-value db "SELECT 1"))
    (sqlite-set-authorizer! db #f)
    (sqlite-set-commit-hook! db (lambda () (raise 'stop)))
    (check-raises stop? (sqlite-load-extension db "build/extension/startup.so"))
    (check-equal? 1 (sqlite-value db "SELECT 1"))
    (sqlite-close db)))
