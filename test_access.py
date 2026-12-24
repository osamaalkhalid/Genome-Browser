"""Run with python -B test_access.py. No real accounts are touched."""
import json
import sqlite3
from tempfile import TemporaryDirectory
from pathlib import Path
from access import dispatch, credentials


def exercise(folder):
    def call(op, token="", **values):
        return dispatch(dict(op=op, token=token, folder=folder, **values))

    password = "test-only-long-secret"
    salt, digest = credentials(password)
    Path(folder,"owner.json").write_text(json.dumps({"salt":salt,"key":digest}))
    assert not call("init")["setup"]
    def login(user):
        return call("login", username=user,password=password)["token"]
    admin=login("admin")
    for name in ["viewer","researcher","second"]:
        role = "viewer" if name=="viewer" else "researcher"
        assert call("add",admin,target=name,password=password,role=role)["ok"]
    viewer=login("viewer")
    researcher=login("researcher")
    second=login("second")
    assert not call("export",viewer)["ok"]
    assert not call("notes",viewer)["ok"]
    assert not call("users",researcher)["ok"]
    assert not call("audit",researcher)["ok"]
    assert not call("update",researcher,target="second",role="admin",enabled=True)["ok"]
    assert call("export",researcher)["ok"]
    assert call("save",researcher,title="A",body="private",context={})["ok"]
    note=call("notes",researcher)["items"][0]
    for other in (second,admin):
        assert call("notes",other)["items"]==[]
        assert not call("save",other,id=note["id"],title="B",body="other")["ok"]
        assert not call("archive",other,id=note["id"])["ok"]
    assert call("pin",researcher,id=note["id"])["ok"]
    assert call("archive",researcher,id=note["id"])["ok"]
    assert call("notes",researcher)["items"][0]["archived"]==1
    assert call("update",admin,target="researcher",enabled=False,role="viewer")["ok"]
    assert call("check",researcher)["error"]=="expired"
    assert not call("login",username="researcher",password=password)["ok"]
    assert call("policy",admin,minutes=5,attempts=3,cooldown=2)["ok"]
    for _ in range(3):
        assert not call("login",username="second",password="invalid")["ok"]
    assert not call("login",username="second",password=password)["ok"]
    assert call("audit",admin,event="blocked")["total"]==1
    assert call("reset",admin,target="second",password=password)["ok"]
    assert call("check",second)["error"]=="expired"
    second=login("second")
    assert call("password",second,old=password,password=password+"2")["ok"]
    assert call("revoke",admin,target="second")["ok"]
    assert call("check",second)["error"]=="expired"
    with sqlite3.connect(Path(folder,"workspace.sqlite3")) as db:
        db.execute("UPDATE sessions SET touched=0 WHERE name='viewer'")
    db.close()
    assert call("touch",viewer)["error"]=="expired"
    assert call("audit",admin,event="timeout")["total"]==1
    assert all(password not in str(r) for r in call("audit",admin)["items"])
    assert call("logout",admin)["ok"]
    assert not call("users",admin)["ok"]


with TemporaryDirectory() as folder:
    exercise(folder)
print("Access, isolation, lockout, session expiry and migration OK")

