#include <sqlite3.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define N 1000000

static double now(void)
{
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return t.tv_sec * 1e3 + t.tv_nsec / 1e6;
}

static void check(int rc, sqlite3 *db)
{
    if (rc != SQLITE_OK && rc != SQLITE_DONE && rc != SQLITE_ROW) {
        fprintf(stderr, "%s\n", sqlite3_errmsg(db));
        exit(1);
    }
}

int main(void)
{
    sqlite3 *db;
    sqlite3_stmt *st;
    char names[1000][32];
    for (int k = 0; k < 1000; k++)
        snprintf(names[k], 32, "entry-%04d lorem ipsum", k);
    check(sqlite3_open_v2(":memory:", &db, SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE | SQLITE_OPEN_FULLMUTEX, 0), db);
    check(sqlite3_exec(db, "CREATE TABLE t(id INTEGER PRIMARY KEY, n INTEGER NOT NULL, x REAL NOT NULL, s TEXT NOT NULL)", 0, 0, 0), db);
    double t0 = now();
    check(sqlite3_exec(db, "BEGIN", 0, 0, 0), db);
    check(sqlite3_prepare_v3(db, "INSERT INTO t VALUES (?1, ?2, ?3, ?4)", -1, SQLITE_PREPARE_PERSISTENT, &st, 0), db);
    for (long i = 1; i <= N; i++) {
        sqlite3_bind_int64(st, 1, i);
        sqlite3_bind_int64(st, 2, i * 7);
        sqlite3_bind_double(st, 3, i * 0.5);
        sqlite3_bind_text(st, 4, names[i % 1000], strlen(names[i % 1000]), SQLITE_TRANSIENT);
        check(sqlite3_step(st), db);
        sqlite3_reset(st);
    }
    sqlite3_finalize(st);
    check(sqlite3_exec(db, "COMMIT", 0, 0, 0), db);
    double t1 = now();
    check(sqlite3_prepare_v3(db, "SELECT id, n, x, s FROM t", -1, SQLITE_PREPARE_PERSISTENT, &st, 0), db);
    long long sum = 0;
    double xs = 0;
    long chars = 0;
    while (sqlite3_step(st) == SQLITE_ROW) {
        sum += sqlite3_column_int64(st, 0) + sqlite3_column_int64(st, 1);
        xs += sqlite3_column_double(st, 2);
        const unsigned char *s = sqlite3_column_text(st, 3);
        int n = sqlite3_column_bytes(st, 3);
        char *copy = malloc(n + 1);
        memcpy(copy, s, n);
        copy[n] = 0;
        chars += n + copy[0] - 'e';
        free(copy);
    }
    sqlite3_finalize(st);
    double t2 = now();
    check(sqlite3_prepare_v3(db, "SELECT n, s FROM t WHERE id = ?1", -1, SQLITE_PREPARE_PERSISTENT, &st, 0), db);
    long long lookups = 0;
    for (long i = 0; i < N; i++) {
        sqlite3_bind_int64(st, 1, (i * 7919) % N + 1);
        if (sqlite3_step(st) == SQLITE_ROW) {
            lookups += sqlite3_column_int64(st, 0);
            const unsigned char *s = sqlite3_column_text(st, 1);
            int n = sqlite3_column_bytes(st, 1);
            char *copy = malloc(n + 1);
            memcpy(copy, s, n);
            copy[n] = 0;
            lookups += n + copy[0] - 'e';
            free(copy);
        }
        sqlite3_reset(st);
    }
    sqlite3_finalize(st);
    double t3 = now();
    printf("%.1f %.1f %.1f %lld %.1f %ld %lld\n", t1 - t0, t2 - t1, t3 - t2, sum, xs, chars, lookups);
    sqlite3_close(db);
    return 0;
}
