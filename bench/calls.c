#include <sqlite3.h>
#include <stdio.h>
#include <time.h>

static double now(void)
{
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return t.tv_sec * 1e9 + t.tv_nsec;
}

int main(void)
{
    sqlite3 *db;
    sqlite3_stmt *row, *one;
    volatile long long sink = 0;
    const int m = 5000000;
    sqlite3_open_v2(":memory:", &db, SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE | SQLITE_OPEN_FULLMUTEX, 0);
    sqlite3_prepare_v2(db, "SELECT 42", -1, &row, 0);
    sqlite3_step(row);
    double t0 = now();
    for (int k = 0; k < m; k++)
        sink += sqlite3_column_int64(row, 0);
    printf("sqlite-column-integer %.1f\n", (now() - t0) / m);
    sqlite3_prepare_v2(db, "SELECT 1", -1, &one, 0);
    t0 = now();
    for (int k = 0; k < m; k++) {
        sqlite3_step(one);
        sqlite3_reset(one);
    }
    printf("sqlite-step and sqlite-reset!, SELECT 1 %.1f\n", (now() - t0) / m);
    sqlite3_finalize(row);
    sqlite3_finalize(one);
    sqlite3_close(db);
    return (int)(sink & 0);
}
