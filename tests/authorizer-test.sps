(import (chezscheme) (test) (sqlite) (support))

(define schema
  "PRAGMA foreign_keys = on;
   CREATE TABLE a(id INTEGER PRIMARY KEY, x);
   CREATE TABLE b(id INTEGER PRIMARY KEY, a REFERENCES a ON DELETE CASCADE);
   CREATE TABLE c(id INTEGER PRIMARY KEY, b REFERENCES b ON DELETE CASCADE);
   CREATE TABLE d(id INTEGER PRIMARY KEY, a REFERENCES a ON DELETE SET NULL);
   CREATE TABLE log(m);
   CREATE TRIGGER logged AFTER INSERT ON a BEGIN INSERT INTO log VALUES (new.x); END;
   CREATE VIEW v AS SELECT x FROM a;
   INSERT INTO a VALUES (1, 'one'); INSERT INTO b VALUES (1, 1);
   INSERT INTO c VALUES (1, 1); INSERT INTO d VALUES (1, 1);")

(define (open-schema)
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute-script db schema)
    db))

(define (row-counts db)
  (sqlite-row db "SELECT (SELECT count(*) FROM a), (SELECT count(*) FROM b),
                         (SELECT count(*) FROM c), (SELECT count(a) FROM d), (SELECT count(*) FROM log)"))

(define (actions db sql)
  (let ([seen '()])
    (sqlite-set-authorizer! db (lambda action (set! seen (cons action seen)) #t))
    (sqlite-finalize (sqlite-prepare db sql))
    (sqlite-set-authorizer! db #f)
    (reverse seen)))

(define (writes db sql)
  (filter (lambda (action) (memq (car action) '(insert update delete))) (actions db sql)))

(define (deny . names)
  (lambda (action . rest) (not (memq action names))))

(define sqlite-auth-error? (sqlite-error-with-code? 23))

(test "a delete reports what its cascades and SET NULL reach, without running"
  (let ([db (open-schema)])
    (check-equal?
      '((delete "a" #f "main" #f) (update "d" "a" "main" #f) (delete "b" #f "main" #f)
        (delete "c" #f "main" #f))
      (writes db "DELETE FROM a"))
    (check-equal? '#(1 1 1 1 1) (row-counts db))
    (sqlite-close db)))

(test "a trigger's actions name the trigger, and a view's reads name the view"
  (let ([db (open-schema)])
    (check-equal? '((insert "a" #f "main" #f) (insert "log" #f "main" "logged"))
      (writes db "INSERT INTO a(x) VALUES ('two')"))
    (check (member '(read "a" "x" "main" "v") (actions db "SELECT * FROM v")))
    (check (member '(read "v" "x" "main" #f) (actions db "SELECT * FROM v")))
    (sqlite-close db)))

(test "columns read and updated are reported"
  (let* ([db (open-schema)]
         [seen (actions db "UPDATE d SET a = NULL WHERE id = 1")])
    (check (member '(update "d" "a" "main" #f) seen))
    (check (member '(read "d" "id" "main" #f) seen))
    (sqlite-close db)))

(test "dropping a table reports the drop, its rows and what they cascade to"
  (let* ([db (open-schema)]
         [seen (actions db "DROP TABLE a")])
    (check (member '(drop-table "a" #f "main" #f) seen))
    (check (member '(delete "a" #f "main" #f) seen))
    (check (member '(delete "c" #f "main" #f) seen))
    (check (member '(drop-trigger "logged" "a" "main" #f) seen))
    (check-equal? '#(1 1 1 1 1) (row-counts db))
    (sqlite-close db)))

(test "rows that REPLACE removes are not reported as deleted"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute db "CREATE TABLE u(k UNIQUE, v)")
    (check-equal? '((insert "u" #f "main" #f)) (writes db "INSERT OR REPLACE INTO u VALUES (1, 2)"))
    (check-equal? '((update "u" "k" "main" #f)) (writes db "UPDATE OR REPLACE u SET k = 1"))
    (sqlite-close db)))

(test "every action is named"
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute-script db
      "ATTACH ':memory:' AS other;
       CREATE TABLE t(a); CREATE INDEX i ON t(a); CREATE VIEW w AS SELECT a FROM t;
       CREATE TRIGGER g AFTER DELETE ON t BEGIN SELECT 1; END;
       CREATE TEMP TABLE tt(a); CREATE INDEX temp.ti ON tt(a); CREATE TEMP VIEW tw AS SELECT 1;
       CREATE TEMP TRIGGER tg AFTER DELETE ON tt BEGIN SELECT 1; END;
       CREATE VIRTUAL TABLE f USING fts5(x)")
    (for-each
      (lambda (name sql)
        (unless (assq name (actions db sql))
          (check-equal? (list name sql) (actions db sql))))
      '(create-index create-table create-temp-index create-temp-table create-temp-trigger
        create-temp-view create-trigger create-view delete drop-index drop-table drop-temp-index
        drop-temp-table drop-temp-trigger drop-temp-view drop-trigger drop-view insert pragma read
        select transaction update attach detach alter-table reindex analyze create-vtable
        drop-vtable function savepoint recursive)
      '("CREATE INDEX j ON t(a)" "CREATE TABLE n(a)" "CREATE INDEX temp.tj ON tt(a)"
        "CREATE TEMP TABLE n(a)" "CREATE TEMP TRIGGER h AFTER INSERT ON t BEGIN SELECT 1; END"
        "CREATE TEMP VIEW n AS SELECT 1" "CREATE TRIGGER h AFTER INSERT ON t BEGIN SELECT 1; END"
        "CREATE VIEW n AS SELECT 1" "DELETE FROM t" "DROP INDEX i" "DROP TABLE t" "DROP INDEX temp.ti"
        "DROP TABLE temp.tt" "DROP TRIGGER temp.tg" "DROP VIEW temp.tw" "DROP TRIGGER g" "DROP VIEW w"
        "INSERT INTO t VALUES (1)" "PRAGMA table_info(t)" "SELECT a FROM t" "SELECT 1" "BEGIN"
        "UPDATE t SET a = 1" "ATTACH 'file.db' AS more" "DETACH other"
        "ALTER TABLE t ADD COLUMN c" "REINDEX i" "ANALYZE" "CREATE VIRTUAL TABLE n USING fts5(x)"
        "DROP TABLE f" "SELECT abs(1)" "SAVEPOINT s"
        "WITH RECURSIVE r(n) AS (SELECT 1 UNION ALL SELECT n + 1 FROM r WHERE n < 3) SELECT n FROM r"))
    (check-equal? '((attach "file.db" #f #f #f)) (actions db "ATTACH 'file.db' AS more"))
    (check-equal? '((detach "other" #f #f #f)) (actions db "DETACH other"))
    (check (member '(function #f "abs" #f #f) (actions db "SELECT abs(1)")))
    (sqlite-close db)))

(test "a denied ATTACH fails as not authorized, however the statement is run"
  (let ([db (sqlite-open ":memory:")]
        [file (scratch-file "authorizer-attached.db")])
    (define attach (format "ATTACH '~a' AS other" file))
    (sqlite-set-authorizer! db (deny 'attach))
    (check-raises sqlite-auth-error? (sqlite-prepare db attach))
    (check-raises sqlite-auth-error? (sqlite-execute db attach))
    (check-raises sqlite-auth-error? (sqlite-value db "ATTACH ? AS other" file))
    (check-raises sqlite-auth-error?
      (sqlite-execute-script db (string-append "CREATE TABLE kept(a); " attach "; CREATE TABLE after(a)")))
    (check-equal? '(#("kept")) (sqlite-rows db "SELECT name FROM sqlite_schema"))
    (check (not (file-exists? file)))
    (check-equal? '(#(0 "main" "")) (sqlite-rows db "PRAGMA database_list"))
    (sqlite-close db)))

(test "VACUUM attaches as it runs, to an empty name or to the file it writes"
  (let ([db (open-schema)]
        [copy (scratch-file "authorizer-vacuum.db")]
        [attached '()])
    (define into (format "VACUUM INTO '~a'" copy))
    (check-equal? '() (actions db "VACUUM"))
    (sqlite-set-authorizer! db (deny 'attach))
    (check-raises sqlite-auth-error? (sqlite-execute db "VACUUM"))
    (check-raises sqlite-auth-error? (sqlite-execute db into))
    (check (not (file-exists? copy)))
    (sqlite-set-authorizer! db
      (lambda (action first . rest)
        (when (eq? action 'attach) (set! attached (cons first attached)))
        (or (not (eq? action 'attach)) (equal? first ""))))
    (sqlite-execute db "VACUUM")
    (check-raises sqlite-auth-error? (sqlite-execute db into))
    (check-equal? (list copy "") attached)
    (sqlite-close db)))

(test "a pragma may act while it is prepared, unless it is denied"
  (let ([db (sqlite-open ":memory:")])
    (actions db "PRAGMA query_only = on")
    (check-equal? 1 (sqlite-value db "PRAGMA query_only"))
    (sqlite-execute db "PRAGMA query_only = off")
    (sqlite-set-authorizer! db (deny 'pragma))
    (check-raises sqlite-auth-error? (sqlite-prepare db "PRAGMA query_only = on"))
    (sqlite-set-authorizer! db #f)
    (check-equal? 0 (sqlite-value db "PRAGMA query_only"))
    (sqlite-close db)))

(test "a statement cached or prepared earlier is asked about when it next runs"
  (let* ([db (open-schema)]
         [sql "DELETE FROM a"]
         [s (sqlite-prepare db sql)])
    (sqlite-execute db "BEGIN")
    (sqlite-execute db sql)
    (sqlite-execute db "ROLLBACK")
    (sqlite-set-authorizer! db (deny 'delete))
    (check-raises sqlite-auth-error? (sqlite-execute db sql))
    (check-raises sqlite-auth-error? (sqlite-step s))
    (check-raises sqlite-auth-error? (sqlite-step s))
    (check-equal? '#(1 1 1 1 1) (row-counts db))
    (sqlite-set-authorizer! db #f)
    (check (not (sqlite-step s)))
    (sqlite-execute db sql)
    (check-equal? '#(0 0 0 0 1) (row-counts db))
    (sqlite-finalize s)
    (sqlite-close db)))

(test "a cached statement is not asked about again until the authorizer is set again"
  (let ([db (open-schema)] [allow? #t] [asked 0])
    (define authorize (lambda action (set! asked (+ asked 1)) allow?))
    (sqlite-set-authorizer! db authorize)
    (sqlite-value db "SELECT x FROM a")
    (let ([after-first asked])
      (check (> after-first 0))
      (set! allow? #f)
      (check-equal? "one" (sqlite-value db "SELECT x FROM a"))
      (check-equal? after-first asked))
    (sqlite-set-authorizer! db authorize)
    (check-raises sqlite-auth-error? (sqlite-value db "SELECT x FROM a"))
    (sqlite-close db)))

(test "another connection's schema change is seen once the schema is read, and a denial holds before that"
  (let* ([path (scratch-file "authorizer-schema.db")]
         [db (sqlite-open path)]
         [other (sqlite-open path)])
    (sqlite-execute-script db "CREATE TABLE t(a); CREATE TABLE u(a); INSERT INTO u VALUES (1)")
    (check-equal? '((delete "t" #f "main" #f)) (writes db "DELETE FROM t"))
    (sqlite-execute other "CREATE TRIGGER g AFTER INSERT ON t BEGIN DELETE FROM u; END")
    (check-equal? '((insert "t" #f "main" #f)) (writes db "INSERT INTO t VALUES (1)"))
    (let ([s (sqlite-prepare db "INSERT INTO t VALUES (1)")])
      (sqlite-set-authorizer! db (deny 'delete))
      (check-raises sqlite-auth-error? (sqlite-step s))
      (check-equal? 1 (sqlite-value db "SELECT count(*) FROM u"))
      (sqlite-set-authorizer! db #f)
      (sqlite-finalize s))
    (sqlite-execute other "CREATE TRIGGER h AFTER DELETE ON t BEGIN DELETE FROM u; END")
    (check-equal? '((delete "t" #f "main" #f)) (writes db "DELETE FROM t"))
    (sqlite-value db "SELECT 1 FROM sqlite_schema LIMIT 1")
    (check-equal? '((delete "t" #f "main" #f) (delete "u" #f "main" "h")) (writes db "DELETE FROM t"))
    (sqlite-close db)
    (sqlite-close other)))

(test "ignore reads a column as NULL and leaves a column out of an update"
  (let ([db (open-schema)])
    (sqlite-set-authorizer! db
      (lambda (action table column . rest)
        (if (and (memq action '(read update)) (equal? table "a") (equal? column "x")) 'ignore #t)))
    (check-equal? '#(1 #f) (sqlite-row db "SELECT id, x FROM a"))
    (sqlite-execute db "UPDATE a SET x = 'changed', id = 1")
    (sqlite-set-authorizer! db #f)
    (check-equal? "one" (sqlite-value db "SELECT x FROM a"))
    (sqlite-close db)))

(test "an answer that is not #t, #f or ignore denies and raises"
  (let ([db (open-schema)])
    (for-each
      (lambda (answer)
        (sqlite-set-authorizer! db (lambda action answer))
        (check-raises assertion-violation? (sqlite-execute db "DELETE FROM a")))
      (list (void) 'deny 'ok 0 1))
    (sqlite-set-authorizer! db #f)
    (check-equal? '#(1 1 1 1 1) (row-counts db))
    (sqlite-close db)))

(test "a condition the authorizer raises denies and reaches the caller"
  (let* ([db (open-schema)]
         [s (sqlite-prepare db "DELETE FROM a")]
         [fail (lambda (c) (eq? c 'stop))])
    (sqlite-set-authorizer! db (lambda action (raise 'stop)))
    (check-raises fail (sqlite-prepare db "DELETE FROM a"))
    (check-raises fail (sqlite-execute db "DELETE FROM a"))
    (check-raises fail (sqlite-execute-script db "DELETE FROM a"))
    (check-raises fail (sqlite-step s))
    (check-raises fail (sqlite-step s))
    (check-equal? 0 (interrupt-disable-count))
    (sqlite-set-authorizer! db (lambda action (warning 'authorizer "careful") #t))
    (check-raises warning? (sqlite-execute db "DELETE FROM a"))
    (sqlite-set-authorizer! db #f)
    (check-equal? '#(1 1 1 1 1) (row-counts db))
    (sqlite-finalize s)
    (sqlite-close db)))

(test "a continuation cannot leave the authorizer"
  (let ([db (open-schema)])
    (check-raises violation?
      (call/cc
        (lambda (escape)
          (sqlite-set-authorizer! db (lambda action (escape 'out)))
          (sqlite-execute db "DELETE FROM a"))))
    (sqlite-set-authorizer! db #f)
    (check-equal? '#(1 1 1 1 1) (row-counts db))
    (sqlite-close db)))

(test "the authorizer may not use or close its connection, but may use another"
  (let ([db (open-schema)] [other (sqlite-open ":memory:")])
    (for-each
      (lambda (use)
        (sqlite-set-authorizer! db (lambda action (use) #t))
        (check-raises assertion-violation? (sqlite-value db "SELECT x FROM a")))
      (list
        (lambda () (sqlite-value db "SELECT 1"))
        (lambda () (sqlite-prepare db "SELECT 1"))
        (lambda () (sqlite-set-authorizer! db #f))
        (lambda () (sqlite-autocommit? db))
        (lambda () (sqlite-close db))))
    (sqlite-set-authorizer! db (lambda action (full-collect) (sqlite-value other "SELECT 1") #t))
    (check-equal? "one" (sqlite-value db "SELECT x FROM a"))
    (sqlite-set-authorizer! db #f)
    (check-equal? "one" (sqlite-value db "SELECT x FROM a"))
    (sqlite-close db)
    (sqlite-close other)))

(test "the authorizer runs on the thread whose call prepares the statement"
  (let ([db (open-schema)] [threads '()])
    (sqlite-set-authorizer! db (lambda action (set! threads (cons (get-thread-id) threads)) #t))
    (let ([id ((spawn (lambda () (sqlite-value db "SELECT x FROM a") (get-thread-id))))])
      (check (pair? threads))
      (check (for-all (lambda (t) (eqv? t id)) threads))
      (check (not (eqv? id (get-thread-id)))))
    (sqlite-close db)))

(test "the library's own transaction statements are asked about"
  (let ([db (open-schema)] [ran? #f])
    (sqlite-set-authorizer! db (deny 'transaction 'savepoint))
    (check-raises sqlite-auth-error? (sqlite-begin db))
    (check-raises sqlite-auth-error? (sqlite-call-with-transaction db (lambda () (set! ran? #t))))
    (check (not ran?))
    (sqlite-set-authorizer! db (deny 'savepoint))
    (sqlite-call-with-transaction db
      (lambda ()
        (check-raises sqlite-auth-error? (sqlite-call-with-transaction db (lambda () (set! ran? #t))))))
    (check (not ran?))
    (sqlite-close db)))

(test "blob reads and writes and backups are not asked about"
  (let ([db (sqlite-open ":memory:")] [copy (sqlite-open ":memory:")])
    (sqlite-execute-script db "CREATE TABLE t(b); INSERT INTO t VALUES (x'0102')")
    (sqlite-set-authorizer! db (lambda action #f))
    (let ([blob (sqlite-open-blob db "t" "b" 1)])
      (sqlite-blob-write! blob 0 #vu8(3))
      (check-equal? #vu8(3 2) (sqlite-blob-read blob 0 2))
      (sqlite-blob-close blob))
    (let ([backup (make-sqlite-backup db copy)])
      (check (sqlite-backup-step backup -1))
      (sqlite-backup-finish backup))
    (check-equal? #vu8(3 2) (sqlite-value copy "SELECT b FROM t"))
    (sqlite-close db)
    (sqlite-close copy)))

(test "an authorizer is a procedure or #f, on an open connection, and is not called after closing"
  (let ([db (open-schema)] [calls 0])
    (check-raises assertion-violation? (sqlite-set-authorizer! db 'deny))
    (check-raises assertion-violation? (sqlite-set-authorizer! "db" #f))
    (let ([s (sqlite-prepare db "SELECT x FROM a")])
      (sqlite-set-authorizer! db (lambda action (set! calls (+ calls 1)) #t))
      (sqlite-close db)
      (check-raises assertion-violation? (sqlite-step s))
      (sqlite-finalize s))
    (check-equal? 0 calls)
    (check-raises assertion-violation? (sqlite-set-authorizer! db #f))))

(test "a denial inside SQL that SQLite writes itself leaves the connection usable"
  (let ([db (open-schema)])
    (sqlite-set-authorizer! db (deny 'function))
    (for-each
      (lambda (sql)
        (let ([c (guard (c [#t c]) (sqlite-execute db sql))])
          (check (sqlite-error? c))
          (check (not (sqlite-error-offset c)))))
      '("ALTER TABLE log ADD COLUMN n" "ALTER TABLE log RENAME COLUMN m TO n"))
    (check-equal? 0 (interrupt-disable-count))
    (check (finishes-within? 2000 (lambda () (sqlite-autocommit? db))))
    (sqlite-set-authorizer! db #f)
    (sqlite-close db)))

(test "a denied function or column is named by SQLite's message"
  (let ([db (open-schema)])
    (define (failure sql)
      (guard (c [(sqlite-error? c)
                 (list (sqlite-error-code c) (condition-message c) (sqlite-error-offset c))])
        (sqlite-value db sql)))
    (sqlite-set-authorizer! db (deny 'function))
    (check-equal? '(1 "not authorized to use function: abs" 10) (failure "SELECT 1, abs(1)"))
    (sqlite-set-authorizer! db (deny 'read))
    (check-equal? '(23 "access to a.x is prohibited" #f) (failure "SELECT x FROM a"))
    (sqlite-close db)))

(define (open-with-trigger)
  (let ([db (sqlite-open ":memory:")])
    (sqlite-execute-script db
      "CREATE TABLE a(id INTEGER PRIMARY KEY);
       CREATE TABLE b(id INTEGER PRIMARY KEY, data);
       CREATE TABLE log(m);
       CREATE TRIGGER logged AFTER DELETE ON a WHEN old.id > 0 BEGIN
         INSERT INTO log VALUES (old.id); INSERT INTO log VALUES (old.id + 1); INSERT INTO log VALUES (old.id + 2);
       END;
       INSERT INTO b VALUES (1, x'00')")
    db))

;; Ending the write that holds the transaction commits it, which the hook
;; turns into a rollback of the new table, so SQLite reads its schema again
;; and frees the triggers it had.
(define (undo-schema-at-commit db)
  (sqlite-execute db "CREATE TABLE z(c)")
  (sqlite-set-commit-hook! db (lambda () #f)))

(define (leave-unfinished db)
  (let ([s (sqlite-prepare db "INSERT INTO b(data) VALUES (1), (2), (3) RETURNING id")])
    (sqlite-step s)
    (undo-schema-at-commit db)
    s))

(define (in-trigger use)
  (let ([used? #f])
    (lambda (action first second database source)
      (when (and source (not used?))
        (set! used? #t)
        (use))
      #t)))

(define (tables-named db name)
  (sqlite-value db "SELECT count(*) FROM sqlite_schema WHERE name = ?" name))

(test "the authorizer cannot finalize a statement of its connection"
  (let* ([db (open-with-trigger)]
         [s (leave-unfinished db)])
    (sqlite-set-authorizer! db (in-trigger (lambda () (sqlite-finalize s))))
    (check-raises assertion-violation? (sqlite-prepare db "DELETE FROM a"))
    (sqlite-set-authorizer! db #f)
    (sqlite-finalize s)
    (check-equal? 0 (tables-named db "z"))
    (sqlite-close db)))

(test "the authorizer cannot close a blob of its connection"
  (let* ([db (open-with-trigger)]
         [blob (sqlite-open-blob db "b" "data" 1)])
    (undo-schema-at-commit db)
    (sqlite-set-authorizer! db (in-trigger (lambda () (sqlite-blob-close blob))))
    (check-raises assertion-violation? (sqlite-prepare db "DELETE FROM a"))
    (sqlite-set-authorizer! db #f)
    (check-raises sqlite-constraint-error? (sqlite-blob-close blob))
    (check-equal? 0 (tables-named db "z"))
    (sqlite-close db)))

(test "a statement lost while the authorizer runs is released only afterwards"
  (let ([db (open-with-trigger)] [other (sqlite-open ":memory:")])
    (leave-unfinished db)
    (sqlite-set-authorizer! db
      (in-trigger (lambda () (full-collect) (sqlite-finalize (sqlite-prepare other "SELECT 1")))))
    (sqlite-finalize (sqlite-prepare db "DELETE FROM a"))
    (sqlite-set-authorizer! db #f)
    (check-equal? 1 (tables-named db "z"))
    (full-collect)
    (sqlite-finalize (sqlite-prepare db "SELECT 1"))
    (check-equal? 0 (tables-named db "z"))
    (sqlite-close db)
    (sqlite-close other)))

(test "releasing lost statements does not drop what the authorizer raised"
  (let ([db (open-with-trigger)] [other (sqlite-open ":memory:")] [raised? #f])
    (leave-unfinished db)
    (sqlite-set-authorizer! db
      (lambda (action . rest)
        (cond
          [(and (not raised?) (eq? action 'read))
           (set! raised? #t)
           (raise 'stop)]
          [raised? (full-collect) (sqlite-finalize (sqlite-prepare other "SELECT 1")) #t]
          [else #t])))
    (check-raises (lambda (c) (eq? c 'stop))
      (sqlite-prepare db "UPDATE b SET data = id + id WHERE id = 1"))
    (sqlite-set-authorizer! db #f)
    (sqlite-close db)
    (sqlite-close other)))

(test "the authorizer of a backup's source cannot step, finish or close the backup"
  (let* ([db (open-schema)]
         [copy (sqlite-open ":memory:")]
         [backup (make-sqlite-backup db copy)])
    (for-each
      (lambda (use)
        (sqlite-set-authorizer! db (lambda action (use) #t))
        (check-raises assertion-violation? (sqlite-value db "SELECT x FROM a")))
      (list
        (lambda () (sqlite-backup-step backup 1))
        (lambda () (sqlite-backup-finish backup))
        (lambda () (sqlite-close copy))))
    (sqlite-set-authorizer! db #f)
    (check (sqlite-backup-step backup -1))
    (sqlite-backup-finish backup)
    (check-equal? "one" (sqlite-value copy "SELECT x FROM a"))
    (sqlite-close db)
    (sqlite-close copy)))

(test "only #f refuses: an ignored delete, table or BEGIN goes on"
  (let ([db (open-schema)])
    (define (ignore name)
      (sqlite-set-authorizer! db (lambda (action . rest) (if (eq? action name) 'ignore #t))))
    (ignore 'delete)
    (sqlite-execute db "DELETE FROM log")
    (check-equal? 0 (sqlite-value db "SELECT count(*) FROM log"))
    (ignore 'create-vtable)
    (sqlite-execute db "CREATE VIRTUAL TABLE f USING fts5(x)")
    (check-equal? 1 (tables-named db "f"))
    (ignore 'transaction)
    (sqlite-begin db)
    (check (sqlite-autocommit? db))
    (sqlite-close db)))
