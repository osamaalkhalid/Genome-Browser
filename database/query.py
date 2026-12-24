"""Execute a parameterized read from the bundled SQLite snapshot for R Shiny."""
import base64
import json
import sqlite3
import sys
from pathlib import Path

DB = Path(__file__).resolve().with_name("genome.sqlite3")


def execute(request):
    db = sqlite3.connect(DB.as_uri()+"?mode=ro",uri=True)
    try:
        db.execute("PRAGMA query_only=ON")
        if db.execute("PRAGMA user_version").fetchone()[0] != 1:
            raise ValueError("Unsupported database schema.")
        result = {}
        for name, query in request["queries"].items():
            cursor = db.execute(query["sql"],query.get("params",[]))
            names = [f[0] for f in cursor.description]
            columns = [[] for _ in names]
            for row in cursor:
                for column, value in zip(columns,row):
                    column.append(value)
            result[name] = dict(zip(names,columns))
        return result
    finally:
        db.close()


if __name__ == "__main__":
    request = json.loads(base64.b64decode(sys.stdin.buffer.read()))
    data = execute(request)
    Path(request["result"]).write_text(json.dumps(data,ensure_ascii=False,separators=(",",":")),
                                       encoding="utf-8")

