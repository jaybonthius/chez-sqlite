(library (sqlite ffi)
  (export
    sqlite3-libversion sqlite3-errstr sqlite3-free

    sqlite3-open-v2 sqlite3-close-v2 sqlite3-errmsg sqlite3-extended-errcode sqlite3-error-offset
    sqlite3-interrupt sqlite3-busy-handler
    sqlite3-changes64 sqlite3-total-changes64 sqlite3-last-insert-rowid sqlite3-get-autocommit
    sqlite3-limit sqlite3-db-status64 sqlite3-db-config-int sqlite3-load-extension
    sqlite3-wal-checkpoint-v2 sqlite3-commit-hook sqlite3-rollback-hook sqlite3-update-hook
    sqlite3-set-authorizer

    sqlite3-prepare-v3 sqlite3-finalize sqlite3-finalize-halted sqlite3-reset sqlite3-reset-halted
    sqlite3-clear-bindings sqlite3-step
    sqlite3-bind-parameter-count sqlite3-bind-parameter-index sqlite3-bind-parameter-name
    sqlite3-bind-int64 sqlite3-bind-double sqlite3-bind-text64 sqlite3-bind-blob64 sqlite3-bind-null
    sqlite3-column-count sqlite3-column-name sqlite3-column-type sqlite3-column-int64
    sqlite3-column-double sqlite3-column-text sqlite3-column-blob sqlite3-column-bytes

    sqlite3-create-function-v2 sqlite3-create-collation-v2 sqlite3-aggregate-context
    sqlite3-value-type sqlite3-value-int64 sqlite3-value-double sqlite3-value-text
    sqlite3-value-blob sqlite3-value-bytes
    sqlite3-result-int64 sqlite3-result-double sqlite3-result-text64 sqlite3-result-blob64
    sqlite3-result-null sqlite3-result-error

    sqlite3-backup-init sqlite3-backup-step sqlite3-backup-finish sqlite3-backup-remaining
    sqlite3-backup-pagecount

    sqlite3-blob-open sqlite3-blob-close sqlite3-blob-bytes sqlite3-blob-read sqlite3-blob-write

    memcpy-from-c)
  (import (chezscheme) (sqlite shared-object))

  (define c-dlopen
    (begin
      (load-shared-object #f)
      (foreign-procedure "dlopen" (string int) uptr)))
  (define c-dlsym (foreign-procedure "dlsym" (uptr string) uptr))
  (define c-dlerror (foreign-procedure "dlerror" () string))
  (define memcpy-from-c (foreign-procedure "memcpy" (u8* uptr size_t) uptr))

  (define rtld-now 2)
  (define rtld-local
    (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx)) 4 0))

  ;; Chez looks a name given to foreign-procedure up in every object loaded,
  ;; where another SQLite, such as the system's, may answer first; SQLite's
  ;; functions are found in this build's own handle instead.
  (define sqlite-library
    (let ([handle (c-dlopen sqlite-shared-object (fxior rtld-now rtld-local))])
      (when (= handle 0) (errorf 'sqlite "~a" (c-dlerror)))
      handle))

  (define (sqlite name)
    (let ([address (c-dlsym sqlite-library name)])
      (when (= address 0) (errorf 'sqlite "~a" (c-dlerror)))
      address))

  (define sqlite3-libversion (foreign-procedure (sqlite "sqlite3_libversion") () string))
  (define sqlite3-errstr (foreign-procedure (sqlite "sqlite3_errstr") (int) string))
  (define sqlite3-free (foreign-procedure (sqlite "sqlite3_free") (uptr) void))

  ;; Every call that can wait, for a lock, for the disk or in the busy
  ;; handler, or that runs SQL, lets other threads collect meanwhile. Their
  ;; bytevector arguments are immobile.
  (define sqlite3-open-v2
    (foreign-procedure __collect_safe (sqlite "sqlite3_open_v2") (u8* u8* int uptr) int))
  (define sqlite3-close-v2
    (foreign-procedure __collect_safe (sqlite "sqlite3_close_v2") (uptr) int))
  (define sqlite3-errmsg (foreign-procedure (sqlite "sqlite3_errmsg") (uptr) string))
  (define sqlite3-extended-errcode (foreign-procedure (sqlite "sqlite3_extended_errcode") (uptr) int))
  (define sqlite3-error-offset (foreign-procedure (sqlite "sqlite3_error_offset") (uptr) int))
  (define sqlite3-interrupt (foreign-procedure (sqlite "sqlite3_interrupt") (uptr) void))
  (define sqlite3-busy-handler
    (foreign-procedure (sqlite "sqlite3_busy_handler") (uptr uptr uptr) int))
  (define sqlite3-changes64 (foreign-procedure (sqlite "sqlite3_changes64") (uptr) integer-64))
  (define sqlite3-total-changes64
    (foreign-procedure (sqlite "sqlite3_total_changes64") (uptr) integer-64))
  (define sqlite3-last-insert-rowid
    (foreign-procedure (sqlite "sqlite3_last_insert_rowid") (uptr) integer-64))
  (define sqlite3-get-autocommit (foreign-procedure (sqlite "sqlite3_get_autocommit") (uptr) int))
  (define sqlite3-limit (foreign-procedure (sqlite "sqlite3_limit") (uptr int int) int))
  (define sqlite3-db-status64
    (foreign-procedure (sqlite "sqlite3_db_status64") (uptr int u8* u8* int) int))
  (define sqlite3-db-config-int
    (foreign-procedure (__varargs_after 2) (sqlite "sqlite3_db_config") (uptr int int uptr) int))
  (define sqlite3-load-extension
    (foreign-procedure __collect_safe (sqlite "sqlite3_load_extension") (uptr u8* u8* u8*) int))
  (define sqlite3-wal-checkpoint-v2
    (foreign-procedure __collect_safe (sqlite "sqlite3_wal_checkpoint_v2") (uptr u8* int u8* u8*) int))
  (define sqlite3-commit-hook (foreign-procedure (sqlite "sqlite3_commit_hook") (uptr uptr uptr) uptr))
  (define sqlite3-rollback-hook
    (foreign-procedure (sqlite "sqlite3_rollback_hook") (uptr uptr uptr) uptr))
  (define sqlite3-update-hook (foreign-procedure (sqlite "sqlite3_update_hook") (uptr uptr uptr) uptr))
  (define sqlite3-set-authorizer
    (foreign-procedure (sqlite "sqlite3_set_authorizer") (uptr uptr uptr) int))

  (define sqlite3-prepare-v3
    (foreign-procedure __collect_safe (sqlite "sqlite3_prepare_v3") (uptr uptr int unsigned-int u8* u8*)
      int))
  (define sqlite3-finalize (foreign-procedure __collect_safe (sqlite "sqlite3_finalize") (uptr) int))
  (define sqlite3-reset (foreign-procedure __collect_safe (sqlite "sqlite3_reset") (uptr) int))
  ;; A statement that has not started, or has run to its end, has nothing
  ;; left to commit or roll back, so ending it cannot wait.
  (define sqlite3-finalize-halted (foreign-procedure (sqlite "sqlite3_finalize") (uptr) int))
  (define sqlite3-reset-halted (foreign-procedure (sqlite "sqlite3_reset") (uptr) int))
  (define sqlite3-clear-bindings (foreign-procedure (sqlite "sqlite3_clear_bindings") (uptr) int))
  (define sqlite3-step (foreign-procedure __collect_safe (sqlite "sqlite3_step") (uptr) int))
  (define sqlite3-bind-parameter-count
    (foreign-procedure (sqlite "sqlite3_bind_parameter_count") (uptr) int))
  (define sqlite3-bind-parameter-index
    (foreign-procedure (sqlite "sqlite3_bind_parameter_index") (uptr string) int))
  (define sqlite3-bind-parameter-name
    (foreign-procedure (sqlite "sqlite3_bind_parameter_name") (uptr int) uptr))
  (define sqlite3-bind-int64 (foreign-procedure (sqlite "sqlite3_bind_int64") (uptr int integer-64) int))
  (define sqlite3-bind-double (foreign-procedure (sqlite "sqlite3_bind_double") (uptr int double) int))
  (define sqlite3-bind-text64
    (foreign-procedure (sqlite "sqlite3_bind_text64") (uptr int u8* unsigned-64 iptr unsigned-8) int))
  (define sqlite3-bind-blob64
    (foreign-procedure (sqlite "sqlite3_bind_blob64") (uptr int u8* unsigned-64 iptr) int))
  (define sqlite3-bind-null (foreign-procedure (sqlite "sqlite3_bind_null") (uptr int) int))
  (define sqlite3-column-count (foreign-procedure (sqlite "sqlite3_column_count") (uptr) int))
  (define sqlite3-column-name (foreign-procedure (sqlite "sqlite3_column_name") (uptr int) uptr))
  (define sqlite3-column-type (foreign-procedure (sqlite "sqlite3_column_type") (uptr int) int))
  (define sqlite3-column-int64
    (foreign-procedure (sqlite "sqlite3_column_int64") (uptr int) integer-64))
  (define sqlite3-column-double (foreign-procedure (sqlite "sqlite3_column_double") (uptr int) double))
  (define sqlite3-column-text (foreign-procedure (sqlite "sqlite3_column_text") (uptr int) uptr))
  (define sqlite3-column-blob (foreign-procedure (sqlite "sqlite3_column_blob") (uptr int) uptr))
  (define sqlite3-column-bytes (foreign-procedure (sqlite "sqlite3_column_bytes") (uptr int) int))

  (define sqlite3-create-function-v2
    (foreign-procedure (sqlite "sqlite3_create_function_v2")
      (uptr string int int uptr uptr uptr uptr uptr) int))
  (define sqlite3-create-collation-v2
    (foreign-procedure (sqlite "sqlite3_create_collation_v2") (uptr string int uptr uptr uptr) int))
  (define sqlite3-aggregate-context
    (foreign-procedure (sqlite "sqlite3_aggregate_context") (uptr int) uptr))
  (define sqlite3-value-type (foreign-procedure (sqlite "sqlite3_value_type") (uptr) int))
  (define sqlite3-value-int64 (foreign-procedure (sqlite "sqlite3_value_int64") (uptr) integer-64))
  (define sqlite3-value-double (foreign-procedure (sqlite "sqlite3_value_double") (uptr) double))
  (define sqlite3-value-text (foreign-procedure (sqlite "sqlite3_value_text") (uptr) uptr))
  (define sqlite3-value-blob (foreign-procedure (sqlite "sqlite3_value_blob") (uptr) uptr))
  (define sqlite3-value-bytes (foreign-procedure (sqlite "sqlite3_value_bytes") (uptr) int))
  (define sqlite3-result-int64
    (foreign-procedure (sqlite "sqlite3_result_int64") (uptr integer-64) void))
  (define sqlite3-result-double (foreign-procedure (sqlite "sqlite3_result_double") (uptr double) void))
  (define sqlite3-result-text64
    (foreign-procedure (sqlite "sqlite3_result_text64") (uptr u8* unsigned-64 iptr unsigned-8) void))
  (define sqlite3-result-blob64
    (foreign-procedure (sqlite "sqlite3_result_blob64") (uptr u8* unsigned-64 iptr) void))
  (define sqlite3-result-null (foreign-procedure (sqlite "sqlite3_result_null") (uptr) void))
  (define sqlite3-result-error
    (foreign-procedure (sqlite "sqlite3_result_error") (uptr u8* int) void))

  (define sqlite3-backup-init
    (foreign-procedure __collect_safe (sqlite "sqlite3_backup_init") (uptr u8* uptr u8*) uptr))
  (define sqlite3-backup-step
    (foreign-procedure __collect_safe (sqlite "sqlite3_backup_step") (uptr int) int))
  (define sqlite3-backup-finish
    (foreign-procedure __collect_safe (sqlite "sqlite3_backup_finish") (uptr) int))
  (define sqlite3-backup-remaining
    (foreign-procedure (sqlite "sqlite3_backup_remaining") (uptr) int))
  (define sqlite3-backup-pagecount
    (foreign-procedure (sqlite "sqlite3_backup_pagecount") (uptr) int))

  (define sqlite3-blob-open
    (foreign-procedure __collect_safe (sqlite "sqlite3_blob_open")
      (uptr u8* u8* u8* integer-64 int u8*) int))
  (define sqlite3-blob-close (foreign-procedure __collect_safe (sqlite "sqlite3_blob_close") (uptr) int))
  (define sqlite3-blob-bytes (foreign-procedure (sqlite "sqlite3_blob_bytes") (uptr) int))
  (define sqlite3-blob-read
    (foreign-procedure __collect_safe (sqlite "sqlite3_blob_read") (uptr u8* int int) int))
  (define sqlite3-blob-write
    (foreign-procedure __collect_safe (sqlite "sqlite3_blob_write") (uptr u8* int int) int)))
