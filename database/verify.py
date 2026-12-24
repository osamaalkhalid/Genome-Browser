"""Verify the SQLite snapshot alone or compare all raw rows with --csv."""
import argparse
import csv
import hashlib
import json
import sqlite3
from itertools import zip_longest
from pathlib import Path

folder=Path(__file__).resolve().parent
options=argparse.ArgumentParser()
options.add_argument("--csv",action="store_true")
args=options.parse_args()
db=sqlite3.connect((folder/"genome.sqlite3").as_uri()+"?mode=ro", uri=True)
try:
    assert db.execute("PRAGMA integrity_check").fetchall()==[("ok",)]
    assert not db.execute("PRAGMA foreign_key_check").fetchall()
    sources=db.execute("SELECT * FROM sources").fetchall()
    assert len(sources)==10
    for table,filename,count,digest,header in sources:
        name='"'+table.replace('"','""')+'"'
        assert db.execute("SELECT count(*) FROM "+name).fetchone()[0]==count
        if args.csv:
            path=folder.parent/"data"/filename
            assert hashlib.sha256(path.read_bytes()).hexdigest()==digest
            with path.open("r",encoding="utf-8-sig",newline="") as f:
                rows=csv.reader(f) if table=="genes" else csv.reader(f,delimiter="\t",quoting=csv.QUOTE_NONE)
                assert next(rows)==json.loads(header)
                stored=db.execute("SELECT * FROM "+name+" ORDER BY rowid")
                for i,(original,actual) in enumerate(zip_longest(rows,stored),1):
                    assert original and tuple(original)==actual,(filename,i)
    print("Verified",len(sources),"tables and",sum(r[2] for r in sources),"rows")
    print("GRCh37",db.execute("SELECT count(*) FROM annotations").fetchone()[0])
    print("Clinical matches",db.execute("SELECT count(*) FROM clinical").fetchone()[0])
finally:
    db.close()
