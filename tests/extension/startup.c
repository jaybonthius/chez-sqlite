#include "sqlite3ext.h"
SQLITE_EXTENSION_INIT1

/* The result is ignored so that the load succeeds although the statement
   failed, which leaves the binding alone to report a condition raised
   while it ran. */
int sqlite3_extension_init(sqlite3 *db, char **error, const sqlite3_api_routines *api){
  SQLITE_EXTENSION_INIT2(api);
  sqlite3_exec(db, "CREATE TABLE made_at_startup(x)", 0, 0, 0);
  return SQLITE_OK;
}
