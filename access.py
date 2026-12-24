"""Local SQLite storage. The Shiny server sends one JSON request over stdin."""
import base64
import hashlib
import hmac
import json
import os
import re
import secrets
import sqlite3
import sys
import time
from pathlib import Path

ROLES = ("admin", "researcher", "viewer")


def password_key(password, salt):
    return hashlib.scrypt(password.encode("utf-8"), salt=bytes.fromhex(salt),
                          n=2**17, r=8, p=1, maxmem=256*1024*1024, dklen=32).hex()


def credentials(password):
    if not isinstance(password, str) or not 12 <= len(password) <= 128 or not password.strip():
        raise ValueError("Parola 12–128 karakter olmalıdır.")
    salt = os.urandom(16).hex()
    return salt, password_key(password, salt)


def initialize(db, folder):
    db.executescript("""
        CREATE TABLE IF NOT EXISTS users(
          name TEXT PRIMARY KEY, role TEXT NOT NULL, enabled INTEGER DEFAULT 1,
          salt TEXT NOT NULL, hash TEXT NOT NULL, created INTEGER);
        CREATE TABLE IF NOT EXISTS sessions(
          sid TEXT PRIMARY KEY, name TEXT, touched INTEGER);
        CREATE TABLE IF NOT EXISTS audit(
          id INTEGER PRIMARY KEY, ts INTEGER, actor TEXT, event TEXT, detail TEXT);
        CREATE INDEX IF NOT EXISTS audit_time ON audit(ts);
        CREATE TABLE IF NOT EXISTS notes(
          id INTEGER PRIMARY KEY, owner TEXT NOT NULL, title TEXT, body TEXT,
          context TEXT, pinned INTEGER DEFAULT 0, archived INTEGER DEFAULT 0, updated INTEGER);
        CREATE TABLE IF NOT EXISTS policy(
          id INTEGER PRIMARY KEY, minutes INTEGER, attempts INTEGER, cooldown INTEGER);
        INSERT OR IGNORE INTO policy VALUES(1,30,5,5);
    """)
    legacy = folder / "owner.json"
    if legacy.exists() and not db.execute("SELECT 1 FROM users").fetchone():
        record = json.loads(legacy.read_text(encoding="utf-8"))
        db.execute("INSERT OR IGNORE INTO users VALUES('admin','admin',1,?,?,?)",
                   (record["salt"], record["key"], int(time.time())))
    db.commit()


def run(db, req):
    now = int(time.time())
    op = req["op"]
    query = db.execute
    policy = dict(query("SELECT minutes,attempts,cooldown FROM policy").fetchone())

    def ok(**kw):
        return dict(ok=True, **kw)

    def fail(error):
        return dict(ok=False, error=error)

    def log(event, detail=""):
        query("INSERT INTO audit(ts,actor,event,detail) VALUES(?,?,?,?)",
              (now, name, event, detail))

    def rows(sql, args=()):
        return [dict(r) for r in query(sql, args)]

    def sid(token):
        return hashlib.sha256(token.encode()).hexdigest()

    if op == "init":
        return ok(setup=not bool(query("SELECT 1 FROM users").fetchone()))
    if op in ("setup", "login"):
        name = str(req.get("username","")).lower().strip()[:64]
        password = req.get("password","")
        if op == "setup":
            if name != "admin" or query("SELECT 1 FROM users").fetchone():
                return fail("Kurulum için admin adını kullanın veya sayfayı yenileyin.")
            salt, key = credentials(password)
            query("INSERT INTO users VALUES(?,?,1,?,?,?)", (name,"admin",salt,key,now))
            log("setup")
        user = query("SELECT * FROM users WHERE name=?", (name,)).fetchone()
        cutoff = now - policy["cooldown"]*60
        count = query("""SELECT count(*) FROM audit WHERE actor=? AND event='failed'
                      AND ts>? AND id>coalesce((SELECT max(id) FROM audit WHERE actor=?
                      AND event IN ('success','unlock')),0)""", (name,cutoff,name)).fetchone()[0]
        if count >= policy["attempts"]:
            log("blocked","Deneme sınırı")
            return fail("Deneme sınırı aşıldı. Bir süre sonra yeniden deneyin.")
        salt = user["salt"] if user else "00"*16
        valid = isinstance(password,str) and 0<len(password)<=128 and hmac.compare_digest(
            password_key(password,salt), user["hash"] if user else "00"*32)
        if not valid or not user or not user["enabled"]:
            log("failed","Pasif hesap" if user and not user["enabled"] else "Geçersiz bilgiler")
            return fail("Kullanıcı adı veya parola hatalı ya da hesap pasif.")
        token = secrets.token_urlsafe(32)
        query("DELETE FROM sessions WHERE touched<=?",(now-policy["minutes"]*60,))
        query("INSERT INTO sessions VALUES(?,?,?)",(sid(token),name,now))
        log("success")
        return ok(token=token, name=name, role=user["role"], policy=policy)

    key = sid(req.get("token",""))
    user = query("""SELECT users.*,touched FROM users JOIN sessions USING(name)
                    WHERE enabled=1 AND sid=?""",(key,)).fetchone()
    if not user:
        return fail("expired")
    name, role = user["name"],user["role"]
    if now-user["touched"] >= policy["minutes"]*60 or op=="logout":
        query("DELETE FROM sessions WHERE sid=?",(key,))
        log("logout" if op=="logout" else "timeout")
        return ok() if op=="logout" else fail("expired")
    if op!="check":
        query("UPDATE sessions SET touched=? WHERE sid=?",(now,key))
    if op in ("check","touch"):
        return ok(role=role,policy=policy)
    if op=="password":
        old=req.get("old","")
        if not isinstance(old,str) or len(old)>128 or not hmac.compare_digest(password_key(old,user["salt"]),user["hash"]):
            log("password_failed")
            return fail("Mevcut parola hatalı.")
        salt, digest = credentials(req["password"])
        query("UPDATE users SET salt=?,hash=? WHERE name=?",(salt,digest,name))
        query("DELETE FROM sessions WHERE name=? AND sid<>?",(name,key))
        log("password")
        return ok()
    if op=="history":
        return ok(items=rows("SELECT ts,event,detail FROM audit WHERE actor=? ORDER BY id DESC LIMIT 25",(name,)))
    if role=="viewer":
        return fail("Yetkiniz yok.")
    if op=="export":
        return ok()
    if op=="notes":
        return ok(items=rows("SELECT * FROM notes WHERE owner=? ORDER BY pinned DESC,updated DESC,id DESC",(name,)))
    if op=="save":
        title,body=req["title"].strip(),req["body"].strip()
        if not title or not body or len(title)>100 or len(body)>6000:
            return fail("Başlık 1–100, not 1–6000 karakter olmalıdır.")
        if req.get("id"):
            changed=query("UPDATE notes SET title=?,body=?,updated=? WHERE owner=? AND id=?",
                          (title,body,now,name,req["id"])).rowcount
            if not changed:
                return fail("Not bulunamadı.")
        else:
            context=json.dumps(req["context"],ensure_ascii=False)
            query("INSERT INTO notes(owner,title,body,context,updated) VALUES(?,?,?,?,?)",
                  (name,title,body,context,now))
        return ok()
    if op in ("pin","archive"):
        field="pinned" if op=="pin" else "archived"
        changed=query(f"UPDATE notes SET {field}=1-{field},updated=? WHERE owner=? AND id=?",
                      (now,name,req["id"])).rowcount
        return ok() if changed else fail("Not bulunamadı.")
    if role!="admin":
        return fail("Yönetici yetkisi gerekiyor.")
    if op=="policy":
        values=[int(req[k]) for k in ("minutes","attempts","cooldown")]
        if not (5<=values[0]<=180 and 3<=values[1]<=10 and 1<=values[2]<=60):
            return fail("Güvenlik değerleri aralık dışında.")
        query("UPDATE policy SET minutes=?,attempts=?,cooldown=? WHERE id=1",values)
        log("policy"," / ".join(map(str,values)))
        return ok()
    if op=="users":
        return ok(items=rows("""SELECT name,role,enabled,created,
          (SELECT max(ts) FROM audit WHERE actor=name AND event='success') AS last_login
          FROM users ORDER BY name"""),policy=policy)
    if op=="audit":
        event,search=req.get("event","*"),req.get("search","").lower()
        clause=" WHERE (?='*' OR event=?) AND instr(actor,?)>0"
        args=(event,event,search)
        total=query("SELECT count(*) FROM audit"+clause,args).fetchone()[0]
        offset=max(0,int(req.get("offset",0)))
        return ok(total=total,items=rows("SELECT ts,actor,event,detail FROM audit"+clause+
                  " ORDER BY id DESC LIMIT 20 OFFSET ?",args+(offset,)),
                  counts=dict(query("SELECT event,count(*) FROM audit WHERE ts>=? GROUP BY event",(now-86400,))))
    target=req.get("target","").lower().strip()
    if not re.fullmatch("[a-z][a-z0-9_.-]{2,31}",target):
        return fail("Ad 3–32 karakter olmalı ve harfle başlamalıdır (a-z, 0-9, _, ., -).")
    if target==name:
        return fail("Kendi hesabınız için Profil bölümünü kullanın.")
    new_role=req.get("role")
    if op in ("add","update") and new_role not in ROLES:
        return fail("Geçersiz rol.")
    exists=query("SELECT 1 FROM users WHERE name=?",(target,)).fetchone()
    if op=="add":
        if exists:
            return fail("Bu ad zaten kullanılıyor.")
        salt,digest=credentials(req["password"])
        query("INSERT INTO users VALUES(?,?,1,?,?,?)",(target,new_role,salt,digest,now))
        log("add",target+" · "+new_role)
        return ok()
    if not exists:
        return fail("Hesap bulunamadı.")
    if op=="update":
        enabled=int(bool(req["enabled"]))
        if target=="admin" and (not enabled or new_role!="admin"):
            return fail("Ana yönetici hesabı korunuyor.")
        query("UPDATE users SET role=?,enabled=? WHERE name=?",(new_role,enabled,target))
        log("update",target+" · "+new_role+(" · Aktif" if enabled else " · Pasif"))
    elif op=="reset":
        if target=="admin":
            return fail("Ana yönetici parolası sadece profilinden değiştirilebilir.")
        salt,digest=credentials(req["password"])
        query("UPDATE users SET salt=?,hash=? WHERE name=?",(salt,digest,target))
        query("INSERT INTO audit(ts,actor,event,detail) VALUES(?,?,'unlock',?)",(now,target,name))
        log("reset",target)
    elif op=="revoke":
        log("revoke",target)
    else:
        return fail("Geçersiz işlem.")
    query("DELETE FROM sessions WHERE name=?",(target,))
    return ok()


def dispatch(req):
    folder=Path(req["folder"])
    folder.mkdir(parents=True,exist_ok=True)
    db=sqlite3.connect(folder/"workspace.sqlite3",timeout=10)
    db.row_factory=sqlite3.Row
    try:
        if req["op"]=="init":
            initialize(db,folder)
        with db:
            db.execute("BEGIN IMMEDIATE")
            return run(db,req)
    except ValueError as e:
        return {"ok":False,"error":str(e)}
    finally:
        db.close()


if __name__=="__main__":
    req=json.loads(base64.b64decode(sys.stdin.buffer.read()))
    try:
        result=dispatch(req)
    except Exception:
        result={"ok":False,"error":"Yerel veritabanı işlemi tamamlanamadı."}
    Path(req["result"]).write_text(json.dumps(result),encoding="ascii")

