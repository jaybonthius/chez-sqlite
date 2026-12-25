import os
import random
import re
import shutil
import sqlite3
import struct
import subprocess
import sys

SEED = int(os.environ.get("SEED", "20261212"))
OUT = os.path.abspath(os.environ.get("OUT", "build/differential"))

SETUP = [
    "CREATE TABLE u(id INTEGER PRIMARY KEY, a UNIQUE, b NOT NULL, c CHECK (c >= 0))",
    "CREATE TABLE s(i INTEGER, r REAL, t TEXT, b BLOB, a ANY) STRICT",
    "CREATE TABLE f(x, y)",
]


def hexs(b):
    return b.hex().upper()


def encode_value(v):
    if v is None:
        return "n", ""
    if isinstance(v, bool):
        raise TypeError(v)
    if isinstance(v, int):
        return "i", hexs(str(v).encode())
    if isinstance(v, float):
        return "r", hexs(struct.pack(">d", v))
    if isinstance(v, str):
        return "t", hexs(v.encode("utf-8"))
    return "b", hexs(bytes(v))


def cell(v):
    if v is None:
        return "null:"
    if isinstance(v, int):
        return "integer:" + hexs(str(v).encode())
    if isinstance(v, float):
        return "real:" + hexs(struct.pack(">d", v))
    if isinstance(v, str):
        return "text:" + hexs(v.encode("utf-8"))
    return "blob:" + hexs(bytes(v))


TEXT_POOL = (list("abcXYZ019 _%'\"\\;,|") + ["\x00", "\t", "\n", "é", "ü", "ß", "日", "本", "\u0301",
             "\ufffd", "\ufeff", "\U0001F600", "\U0010FFFF", "\u2028", "\x7f"])

INTEGERS = [0, 1, -1, 2**31 - 1, -2**31, 2**53, 2**53 + 1, 2**60 - 1, 2**60, -2**60, -2**60 - 1,
            2**62, 2**63 - 1, -2**63, -2**63 + 1, 10**18]

REALS = [0.0, -0.0, 1.5, -2.25, float("inf"), float("-inf"), float("nan"), 5e-324, 2.2250738585072014e-308,
         1.7976931348623157e308, 0.1, 1e15 + 0.3, 2.0**53, 2.0**63, -2.0**63, 9.223372036854775e18, 1e-7]


def random_value(rng):
    kind = rng.choice("iirrttbn")
    if kind == "i":
        if rng.random() < 0.5:
            return rng.choice(INTEGERS)
        return rng.randint(-10**rng.randint(0, 18), 10**rng.randint(0, 18))
    if kind == "r":
        if rng.random() < 0.4:
            return rng.choice(REALS)
        if rng.random() < 0.5:
            return struct.unpack(">d", rng.getrandbits(64).to_bytes(8, "big"))[0]
        return round(rng.uniform(-1e6, 1e6), rng.randint(0, 6))
    if kind == "t":
        return "".join(rng.choice(TEXT_POOL) for _ in range(rng.randint(0, 12)))
    if kind == "b":
        return bytes(rng.getrandbits(8) for _ in range(rng.randint(0, 12)))
    return None


def literal(rng):
    kind = rng.choice("iirtbn")
    if kind == "i":
        n = rng.choice(INTEGERS[:-4] + [rng.randint(-1000, 1000)])
        return str(n) if n >= 0 else "(%d)" % n
    if kind == "r":
        return rng.choice(["0.0", "1.5", "-2.25", "1e308", "1e-300", "0.1", "3.0", "1e999", "-0.0", "2.5e3"])
    if kind == "t":
        s = "".join(rng.choice("abcXYZ019 _%é日") for _ in range(rng.randint(0, 6)))
        return "'" + s.replace("'", "''") + "'"
    if kind == "b":
        return "X'" + hexs(bytes(rng.getrandbits(8) for _ in range(rng.randint(0, 6)))) + "'"
    return "NULL"


UNARY = ["(- %s)", "(+ %s)", "(NOT %s)", "(~ %s)", "(%s IS NULL)", "(%s ISNULL)"]
BINARY = ["+", "-", "*", "/", "%", "||", "=", "<>", "<", "<=", ">", ">=", "AND", "OR", "&", "|", "<<",
          ">>", "IS", "IS NOT", "LIKE", "GLOB", "->>"]
FUNCTIONS = {
    1: ["abs", "length", "octet_length", "lower", "upper", "hex", "quote", "typeof", "round", "trim",
        "ltrim", "rtrim", "unicode", "likely", "unlikely", "sign", "sqrt", "floor", "ceil", "trunc",
        "ln", "exp", "json_quote", "json_valid", "unhex", "char", "zeroblob",
        "radians", "degrees", "sin", "atan", "log10", "json_type", "lower"],
    2: ["round", "coalesce", "ifnull", "nullif", "instr", "max", "min", "pow", "mod", "atan2", "log",
        "concat", "substr", "json_array", "printf", "format", "glob", "like", "ltrim", "rtrim", "trim"],
    3: ["substr", "replace", "iif", "concat_ws", "coalesce", "max", "min", "json_object", "printf"],
}
CASTS = ["INTEGER", "REAL", "TEXT", "BLOB", "NUMERIC", "ANY"]


class Expressions:
    def __init__(self, rng, named):
        self.rng = rng
        self.named = named
        self.parameters = []

    def parameter(self):
        rng = self.rng
        if self.parameters and rng.random() < 0.3:
            return rng.choice(self.parameters)[0]
        value = random_value(rng)
        if self.named:
            name = rng.choice(":@$") + "p%d" % len(self.parameters)
        else:
            name = "?%d" % (len(self.parameters) + 1)
        self.parameters.append((name, value))
        return name

    def expression(self, depth):
        rng = self.rng
        if depth == 0 or rng.random() < 0.25:
            return self.parameter() if rng.random() < 0.5 else literal(rng)
        choice = rng.random()
        if choice < 0.15:
            return rng.choice(UNARY) % self.expression(depth - 1)
        if choice < 0.5:
            return "(%s %s %s)" % (self.expression(depth - 1), rng.choice(BINARY), self.expression(depth - 1))
        if choice < 0.6:
            return "CAST(%s AS %s)" % (self.expression(depth - 1), rng.choice(CASTS))
        if choice < 0.65:
            return "(CASE WHEN %s THEN %s ELSE %s END)" % tuple(self.expression(depth - 1) for _ in range(3))
        arity = rng.choice([1, 1, 2, 2, 3])
        name = rng.choice(FUNCTIONS[arity])
        if name in ("printf", "format"):
            form = rng.choice(["%d", "%s", "%5.2f", "%x", "%q", "%c", "%-4s|", "%e", "%%"])
            arguments = ["'%s'" % form] + [self.expression(depth - 1) for _ in range(arity - 1)]
        else:
            arguments = [self.expression(depth - 1) for _ in range(arity)]
        if name == "zeroblob":
            arguments = ["(%s %% 64)" % arguments[0]]
        if name == "char":
            arguments = ["(%s %% 1114112)" % arguments[0]]
        return "%s(%s)" % (name, ", ".join(arguments))


def cases():
    rng = random.Random(SEED)
    out = []

    def add(kind, sql, parameters=()):
        out.append(dict(id="c%d" % len(out), kind=kind, sql=sql, parameters=list(parameters)))

    for sql in SETUP:
        add("exec", sql)
    for _ in range(3000):
        values = [random_value(rng) for _ in range(rng.randint(1, 4))]
        add("query", "SELECT " + ", ".join("?%d AS c%d" % (i + 1, i) for i in range(len(values))),
            [("?%d" % (i + 1), v) for i, v in enumerate(values)])
    for _ in range(500):
        names = [rng.choice(":@$") + "v%d" % i for i in range(rng.randint(1, 3))]
        values = [random_value(rng) for _ in names]
        add("query", "SELECT " + ", ".join("%s AS c%d" % (n, i) for i, n in enumerate(names)),
            list(zip(names, values)))
    for _ in range(10000):
        e = Expressions(rng, rng.random() < 0.2)
        columns = [e.expression(rng.randint(1, 4)) for _ in range(rng.randint(1, 3))]
        add("query", "SELECT " + ", ".join("%s AS c%d" % (c, i) for i, c in enumerate(columns)), e.parameters)
    for _ in range(2000):
        table = rng.choice(["u", "s", "f"])
        if table == "u":
            values = [rng.choice([None, rng.randint(1, 30)]), random_value(rng), random_value(rng),
                      rng.choice([random_value(rng), rng.randint(-3, 30)])]
            add("exec", "INSERT INTO u(id, a, b, c) VALUES (?1, ?2, ?3, ?4)",
                [("?%d" % (i + 1), v) for i, v in enumerate(values)])
        elif table == "s":
            values = [random_value(rng) for _ in range(5)]
            add("exec", "INSERT INTO s VALUES (?1, ?2, ?3, ?4, ?5)",
                [("?%d" % (i + 1), v) for i, v in enumerate(values)])
        else:
            e = Expressions(rng, False)
            add("exec", "INSERT INTO f VALUES (%s, %s)" % (e.expression(2), e.expression(2)), e.parameters)
        if rng.random() < 0.1:
            add("query", "SELECT count(*) AS c0, total(length(a)) AS c1, max(id) AS c2 FROM u")
            add("query", "SELECT i AS c0, r AS c1, t AS c2, b AS c3, a AS c4 FROM s ORDER BY rowid DESC LIMIT 1")
            add("query", "SELECT x AS c0, y AS c1 FROM f ORDER BY rowid DESC LIMIT 1")
    for sql in ["SELECT FRM", "SELECT * FROM nowhere", "SELECT (1 +)", "SELECT count(*, 1)", "SELECT abs()",
                "SELECT max()", "SELECT 9223372036854775807 + 1 AS c0", "SELECT sum(x) AS c0 FROM (SELECT 9223372036854775807 AS x UNION ALL SELECT 1)",
                "SELECT json('{') AS c0", "SELECT zeroblob(2000000000) AS c0", "SELECT printf('%.*c', 2000000000, 'x') AS c0",
                "INSERT INTO u(id) VALUES (1)", "SELECT 'é' FRM t"]:
        add("query", sql)
    return out


AUTHORIZER_SETUP = [
    "PRAGMA foreign_keys = on",
    "CREATE TABLE p(id INTEGER PRIMARY KEY, x, y)",
    "CREATE TABLE k(id INTEGER PRIMARY KEY, p REFERENCES p ON DELETE CASCADE ON UPDATE CASCADE, x)",
    "CREATE TABLE g(id INTEGER PRIMARY KEY, k REFERENCES k ON DELETE CASCADE, x)",
    "CREATE TABLE n(id INTEGER PRIMARY KEY, p REFERENCES p ON DELETE SET NULL, x)",
    "CREATE TABLE l(id INTEGER PRIMARY KEY, x)",
    "CREATE VIEW w AS SELECT p.id, p.x, k.id AS y FROM p JOIN k ON k.p = p.id",
    "CREATE TRIGGER pi AFTER INSERT ON p BEGIN INSERT INTO l(x) VALUES (new.x); END",
    "CREATE TRIGGER pu AFTER UPDATE OF x ON p BEGIN DELETE FROM l WHERE x = old.x; END",
    "CREATE TRIGGER wi INSTEAD OF INSERT ON w BEGIN INSERT INTO p(x) VALUES (new.x); END",
]

# The actions SQLite documents, by the names Python gives their codes.
ACTIONS = ["create-index", "create-table", "create-temp-index", "create-temp-table", "create-temp-trigger",
           "create-temp-view", "create-trigger", "create-view", "delete", "drop-index", "drop-table",
           "drop-temp-index", "drop-temp-table", "drop-temp-trigger", "drop-temp-view", "drop-trigger",
           "drop-view", "insert", "pragma", "read", "select", "transaction", "update", "attach", "detach",
           "alter-table", "reindex", "analyze", "create-vtable", "drop-vtable", "function", "savepoint",
           "recursive"]


def authorized_statement(rng):
    table = rng.choice("pkgnl")
    column = rng.choice(["id", "x", "p" if table in "kn" else "k" if table == "g" else "x"])
    value = rng.choice(["1", "2", "3", "NULL", "'a'"])
    number = rng.randint(1, 4)
    where = rng.choice(["", " WHERE id = %d" % number, " WHERE x = %s" % value])
    return rng.choice([
        "SELECT * FROM %s%s" % (table, where),
        "SELECT count(*) FROM %s" % table,
        "SELECT %s FROM %s ORDER BY id" % (column, table),
        "SELECT * FROM w",
        "SELECT p.x, abs(k.x) FROM p LEFT JOIN k ON k.p = p.id WHERE p.id IN (SELECT p FROM n)",
        "WITH RECURSIVE r(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM r WHERE i < 3) SELECT i FROM r",
        "INSERT INTO %s(id) VALUES (%d)" % (table, number),
        "INSERT OR REPLACE INTO %s(id, x) VALUES (%d, %s)" % (table, number, value),
        "INSERT INTO %s(id, x) VALUES (%d, %s) ON CONFLICT(id) DO UPDATE SET x = excluded.x" % (table, number, value),
        "INSERT INTO w(x) VALUES (%s)" % value,
        "UPDATE %s SET %s = %s%s" % (table, column, value, where),
        "UPDATE p SET id = id + 10%s" % where,
        "DELETE FROM %s%s" % (table, where),
        "DELETE FROM p",
        "CREATE TABLE extra(a REFERENCES %s)" % table,
        "DROP TABLE extra",
        "CREATE TEMP TABLE scratch(a)",
        "DROP TABLE temp.scratch",
        "CREATE INDEX i%s ON %s(x)" % (table, table),
        "DROP INDEX i%s" % table,
        "CREATE VIEW v2 AS SELECT x FROM %s" % table,
        "DROP VIEW v2",
        "CREATE TEMP TRIGGER t2 AFTER DELETE ON %s BEGIN DELETE FROM l; END" % table,
        "DROP TRIGGER t2",
        "ALTER TABLE %s ADD COLUMN more%d" % (table, number),
        "ALTER TABLE %s RENAME COLUMN more%d TO other%d" % (table, number, number),
        "ALTER TABLE %s DROP COLUMN other%d" % (table, number),
        "PRAGMA table_info(%s)" % table,
        "ATTACH ':memory:' AS m%d" % number,
        "DETACH m%d" % number,
        "BEGIN", "COMMIT", "ROLLBACK", "SAVEPOINT s", "RELEASE s", "ROLLBACK TO s",
        "ANALYZE", "REINDEX", "VACUUM",
    ])


def authorizer_cases():
    rng = random.Random(SEED)
    out = []

    def add(sql, rules=()):
        out.append(dict(id="a%d" % len(out), kind="|".join(["authorize"] + list(rules)), sql=sql, parameters=[]))

    for sql in AUTHORIZER_SETUP:
        add(sql)
    for _ in range(3000):
        rules = []
        if rng.random() < 0.15:
            rules = ["deny:" + rng.choice(["read", "insert", "delete", "update", "drop-table", "attach",
                                           "function", "transaction", "pragma", "select"])]
        elif rng.random() < 0.1:
            rules = ["ignore:%s:%s:%s" % (rng.choice(["read", "update"]), rng.choice("pkgnl"),
                                         rng.choice(["x", "p", "id"]))]
        add(authorized_statement(rng), rules)
    return out


def run_binding(case_list):
    path_in = os.path.join(OUT, "cases.txt")
    path_out = os.path.join(OUT, "binding.txt")
    with open(path_in, "w") as f:
        for c in case_list:
            fields = [c["id"], c["kind"], hexs(c["sql"].encode())]
            for name, value in c["parameters"]:
                tag, payload = encode_value(value)
                fields.append("%s/%s/%s" % (name, tag, payload))
            f.write("\t".join(fields) + "\n")
    if os.path.exists(path_out):
        os.remove(path_out)
    subprocess.run([os.environ["SCHEME"], "--libdirs", os.environ["LIBDIRS"], "--program",
                    "tests/differential/driver.sps", path_in, path_out], check=True)
    results = {}
    with open(path_out) as f:
        for line in f:
            fields = line.rstrip("\n").split("\t")
            results[fields[0]] = parse_result(fields[1:])
    return results


# An action is written as a field starting "!", after the result's own.
def parse_result(fields):
    actions = tuple(f for f in fields if f.startswith("!"))
    fields = [f for f in fields if not f.startswith("!")]
    if fields[0] == "ok":
        return ("ok", [tuple(row.split(",")) if row else () for row in fields[1:]], actions)
    code = None if fields[1] == "-" else int(fields[1])
    return ("error", code, fields[2], bytes.fromhex(fields[3]).decode("utf-8", "replace"), actions)


# Python's module runs in a child process so that LD_LIBRARY_PATH can give
# it this build of SQLite; it is compared only when it runs the same version.

def recording_authorizer(rules, actions):
    names = {getattr(sqlite3, "SQLITE_" + n.upper().replace("-", "_")): n for n in ACTIONS}

    def field(s):
        if s is None:
            return "-"
        # VACUUM names its temporary database at random.
        return "=" + hexs(re.sub(r"^vacuum_[0-9a-f]+$", "vacuum", s).encode())

    def authorize(code, *arguments):
        name = names[code]
        actions.append("!" + ":".join([name] + [field(a) for a in arguments]))
        for rule in rules:
            verdict, *match = rule.split(":")
            if match[0] == name and list(arguments[:len(match) - 1]) == match[1:]:
                return sqlite3.SQLITE_DENY if verdict == "deny" else sqlite3.SQLITE_IGNORE
        return sqlite3.SQLITE_OK

    return authorize


def python_side(cases_path, out_path):
    con = sqlite3.connect(":memory:", isolation_level=None)
    with open(cases_path) as f, open(out_path, "w") as out:
        for line in f:
            fields = line.rstrip("\n").split("\t")
            sql = bytes.fromhex(fields[2]).decode()
            parameters = {}
            for field in fields[3:]:
                name, tag, payload = field.split("/")
                raw = bytes.fromhex(payload)
                value = {"i": lambda: int(raw.decode()), "r": lambda: struct.unpack(">d", raw)[0],
                         "t": lambda: raw.decode(), "b": lambda: raw, "n": lambda: None}[tag]()
                parameters[name[1:]] = value
            kind, *rules = fields[1].split("|")
            actions = []
            if kind == "authorize":
                con.set_authorizer(recording_authorizer(rules, actions))
            try:
                rows = con.execute(sql, parameters).fetchall()
                result = [fields[0], "ok"] + [",".join(cell(v) for v in row) for row in rows]
            except sqlite3.Error as e:
                message = str(e)
                if message.startswith("Could not decode to UTF-8"):
                    result = [fields[0], "error", "-", "decoding", ""]
                else:
                    code = getattr(e, "sqlite_errorcode", None)
                    result = [fields[0], "error", "-" if code is None else str(code), "sqlite",
                              hexs(message.encode())]
            except (OverflowError, ValueError) as e:
                result = [fields[0], "error", "-", "other", hexs(str(e).encode())]
            out.write("\t".join(result + actions) + "\n")


def run_python(case_list):
    library = os.path.abspath(os.environ["SQLITE_LIBRARY"])
    lib = os.path.join(OUT, "lib")
    os.makedirs(lib, exist_ok=True)
    for name in ("libsqlite3.so.0", "libsqlite3.so"):
        link = os.path.join(lib, name)
        if os.path.lexists(link):
            os.remove(link)
        os.symlink(library, link)
    environment = dict(os.environ, LD_LIBRARY_PATH=lib)
    version = subprocess.run([sys.executable, "-c", "import sqlite3; print(sqlite3.sqlite_version)"],
                             env=environment, capture_output=True, text=True, check=True).stdout.strip()
    path_out = os.path.join(OUT, "python.txt")
    subprocess.run([sys.executable, __file__, "python-side", os.path.join(OUT, "cases.txt"), path_out],
                   env=environment, check=True)
    results = {}
    with open(path_out) as f:
        for line in f:
            fields = line.rstrip("\n").split("\t")
            results[fields[0]] = parse_result(fields[1:])
    return version, results


def program_literal(value):
    if value is None or (isinstance(value, float) and value != value):
        return "NULL"
    if isinstance(value, int):
        return "(%d)" % value if value != -2**63 else "(-9223372036854775807-1)"
    if isinstance(value, float):
        return "\"ieee754_from_blob(X'%s')\"" % hexs(struct.pack(">d", value))
    if isinstance(value, str):
        return "\"CAST(X'%s' AS TEXT)\"" % hexs(value.encode())
    return "X'%s'" % hexs(bytes(value))


# The sqlite3 program prints neither error codes nor reals exactly, so each
# query is wrapped to print every value's type and bytes, reals as their
# IEEE 754 bits, and its errors are compared by message alone.
def wrapped(sql, columns):
    cells = []
    for i in range(columns):
        c = "c%d" % i
        cells.append("typeof(%s), CASE typeof(%s) WHEN 'real' THEN hex(ieee754_to_blob(%s)) ELSE hex(%s) END"
                     % (c, c, c, c))
    return "SELECT %s FROM (%s)" % (", ".join(cells), sql)


def column_count(sql):
    return len(re.findall(r"\bAS c(\d+)\b", sql))


def run_program(case_list):
    lines = [".mode list", ".separator |", ".nullvalue ''"]
    case_lines = {}
    for c in case_list:
        lines.append(".print @@%s" % c["id"])
        lines.append(".parameter clear")
        for name, value in c["parameters"]:
            lines.append(".parameter set %s %s" % (name, program_literal(value)))
        columns = column_count(c["sql"]) if c["kind"] == "query" else 0
        lines.append((wrapped(c["sql"], columns) if columns else c["sql"]) + ";")
        case_lines[len(lines)] = c["id"]
    script = os.path.join(OUT, "program.sql")
    with open(script, "w") as f:
        f.write("\n".join(lines) + "\n")
    with open(script) as f:
        run = subprocess.run([os.environ["SQLITE3"], "-batch", ":memory:"], stdin=f, capture_output=True)
    errors = {}
    for line in run.stderr.decode("utf-8", "replace").split("\n"):
        m = re.match(r"^(?:Parse error|Runtime error|Error) near line (\d+): (.*)$", line)
        if m:
            errors[case_lines[int(m.group(1))]] = m.group(2)
    results = {}
    current = None
    for line in run.stdout.decode("utf-8", "replace").split("\n"):
        if line.startswith("@@"):
            current = line[2:]
            results[current] = ("ok", [], ())
        elif line and current is not None:
            fields = line.split("|")
            results[current][1].append(tuple("%s:%s" % (fields[i], fields[i + 1]) for i in range(0, len(fields), 2)))
    for id, message in errors.items():
        results[id] = ("error", None, "sqlite", message, ())
    return results


def valid_utf8(hex_payload):
    try:
        bytes.fromhex(hex_payload).decode("utf-8")
        return True
    except UnicodeDecodeError:
        return False


def same(binding, other, codes):
    if binding[-1] != other[-1]:
        return False
    if binding[0] == "ok" and other[0] == "ok":
        return binding[1] == other[1]
    if binding[0] == "error" and binding[2] == "decoding":
        if other[0] == "error":
            return other[2] == "decoding"
        cells = [c for row in other[1] for c in row]
        return any(c.startswith("text:") and not valid_utf8(c[5:]) for c in cells)
    if binding[0] == "error" and other[0] == "error":
        return binding[3] == other[3] and (not codes or binding[1] == other[1])
    return False


def compare(name, case_list, binding, other, codes):
    agreed, differences = 0, []
    for c in case_list:
        b = binding.get(c["id"])
        o = other.get(c["id"])
        if b is not None and o is not None and same(b, o, codes):
            agreed += 1
        else:
            differences.append((c, b, o))
    print("%s: %d cases, %d agree, %d differ" % (name, len(case_list), agreed, len(differences)))
    for c, b, o in differences[:20]:
        print("  %s %s %r\n    binding %r\n    %s %r" % (c["id"], c["sql"], c["parameters"], b, name, o))
    return len(differences)


def summary(case_list, binding):
    kinds = {}
    for c in case_list:
        r = binding[c["id"]]
        key = r[0] if r[0] == "ok" else "error " + r[2]
        kinds[key] = kinds.get(key, 0) + 1
    print("binding results: " + ", ".join("%s %d" % kv for kv in sorted(kinds.items())))


def main():
    if len(sys.argv) > 1 and sys.argv[1] == "python-side":
        python_side(sys.argv[2], sys.argv[3])
        return
    if os.path.isdir(OUT):
        shutil.rmtree(OUT)
    os.makedirs(OUT)
    case_list = cases()
    authorized = authorizer_cases()
    binding = run_binding(case_list + authorized)
    summary(case_list + authorized, binding)
    failures = compare("sqlite3 program", case_list, binding, run_program(case_list), False)
    version, python = run_python(case_list + authorized)
    ours = subprocess.run([os.environ["SQLITE3"], "-batch", ":memory:", "SELECT sqlite_version()"],
                          capture_output=True, text=True, check=True).stdout.strip()
    if version == ours:
        failures += compare("Python %s, SQLite %s" % (sys.version.split()[0], version), case_list + authorized,
                            binding, python, True)
        print("authorizer: %d statements, %d actions compared with Python's" %
              (len(authorized), sum(len(binding[c["id"]][-1]) for c in authorized)))
    else:
        print("Python's sqlite3 runs SQLite %s, not %s; not compared" % (version, ours))
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
