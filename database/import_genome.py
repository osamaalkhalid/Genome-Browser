"""Build a checked, standalone SQLite snapshot. The running app never imports CSV."""
import argparse
import csv
import hashlib
import json
import os
import sqlite3
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
FILES = {
    "donors":"donor_paca_au", "samples":"sample_paca_au", "specimens":"specimen_paca_au",
    "genes":"genes", "clinvar":"filt_clinvar_variant_summary",
    "mutations":"filt_simple_somatic_mutation_paca_au",
    "original_mutations":"filt_simple_somatic_mutation_paca_au_2",
    "copy_number":"filt_copy_number_somatic_mutation_paca_au",
    "structural":"filt_structural_somatic_mutation_paca_au",
    "expression":"filt_exp_seq_paca_au",
}


def load_table(db, name, path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        rows = csv.reader(f) if name == "genes" else csv.reader(f,delimiter="\t",quoting=csv.QUOTE_NONE)
        header = next(rows)
        # The ClinVar header has both Guidelines and guidelines. Preserve both columns.
        names = [key if key.lower() not in [k.lower() for k in header[:i]] else key+"_2"
                 for i,key in enumerate(header)]
        fields = ",".join('"'+key.replace('"','""')+'" TEXT NOT NULL' for key in names)
        db.execute(f'CREATE TABLE "{name}" ({fields})')
        marks = ",".join("?" for _ in names)
        count = db.executemany(f'INSERT INTO "{name}" VALUES({marks})',rows).rowcount
    db.execute("INSERT INTO sources VALUES (?,?,?,?,?)",
               (name,path.name,count,hashlib.sha256(path.read_bytes()).hexdigest(),json.dumps(header)))
    print(name,count)


def build(folder, target):
    with tempfile.NamedTemporaryFile(dir=target.parent, suffix=".sqlite3", delete=False) as stream:
        temp = Path(stream.name)
    try:
        db = sqlite3.connect(temp)
        try:
            db.execute("PRAGMA foreign_keys=ON")
            db.execute("CREATE TABLE sources(name TEXT PRIMARY KEY, filename TEXT, rows INTEGER, sha256 TEXT, header TEXT)")
            for name, stem in FILES.items():
                load_table(db,name,folder/(stem+".csv"))
            db.executescript((HERE/"schema.sql").read_text(encoding="utf-8-sig"))
            if db.execute("PRAGMA integrity_check").fetchone()[0]!="ok" or db.execute("PRAGMA foreign_key_check").fetchall():
                raise ValueError("SQLite integrity check failed")
            counts = db.execute("""SELECT mode,method,sum(records),sum(events),sum(observations)
                                   FROM scenario_counts GROUP BY mode,method""").fetchall()
            print(counts)
            if len(counts)!=4 or db.execute("SELECT count(*) FROM clinical").fetchone()[0]==0:
                raise ValueError("Unexpected cohort or missing clinical matches")
            db.commit()
        finally:
            db.close()
        os.replace(temp,target)
    finally:
        temp.unlink(missing_ok=True)


if __name__=="__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--replace",action="store_true",help="Replace existing genome database after validation")
    opts = parser.parse_args()
    destination = HERE/"genome.sqlite3"
    if destination.exists() and not opts.replace:
        parser.error("Database already exists. Use --replace to refresh it.")
    build(HERE.parent/"data",destination)

