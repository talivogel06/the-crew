#!/usr/bin/env python3
"""Serves the built game at http://localhost:8000 for testing.

Rooms are kept in this program's memory, not in the real Firestore database, so
nothing here can disturb a real game. Rooms disappear when the server stops.
"""

import json
import re
import sys
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from threading import Lock
from urllib.parse import parse_qs, urlsplit

PORT = int(sys.argv[1]) if len(sys.argv) > 1 else 8000
SITE = Path(__file__).resolve().parent.parent / "_build" / "default" / "web"

rooms = {}
lock = Lock()
saves = 0


def save(path, query, document):
    """Firestore's rules for saving a document with a precondition."""
    global saves
    current = rooms.get(path)
    if query.get("currentDocument.exists") == ["false"] and current:
        return 409, {"error": {"status": "ALREADY_EXISTS"}}
    if "currentDocument.updateTime" in query:
        if not current:
            return 404, {"error": {"status": "NOT_FOUND"}}
        if query["currentDocument.updateTime"] != [current["updateTime"]]:
            return 400, {"error": {"status": "FAILED_PRECONDITION"}}
    saves += 1
    updated = f"2026-01-01T00:00:00.{saves:06d}Z"
    rooms[path] = {"fields": document["fields"], "updateTime": updated}
    return 200, rooms[path]


class Handler(SimpleHTTPRequestHandler):
    def __init__(self, *args):
        super().__init__(*args, directory=SITE)

    def reply(self, status, content, content_type):
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(content)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(content)

    def reply_json(self, status, value):
        self.reply(status, json.dumps(value).encode(), "application/json")

    def do_GET(self):
        path = urlsplit(self.path).path
        if path in ("/", "/index.html"):
            page = (SITE / "index.html").read_text()
            page = re.sub(r'content="https://firestore[^"]*"', 'content="/rooms"', page)
            self.reply(200, page.encode(), "text/html; charset=utf-8")
        elif path.startswith("/rooms/"):
            room = rooms.get(path)
            missing = {"error": {"status": "NOT_FOUND"}}
            self.reply_json(200 if room else 404, room or missing)
        else:
            super().do_GET()

    def do_PATCH(self):
        url = urlsplit(self.path)
        body = self.rfile.read(int(self.headers["Content-Length"]))
        with lock:
            status, value = save(url.path, parse_qs(url.query), json.loads(body))
        self.reply_json(status, value)

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    if not (SITE / "index.html").exists():
        sys.exit("Run `dune build` first.")
    print(f"Playing at http://localhost:{PORT} (Ctrl-C to stop)")
    try:
        ThreadingHTTPServer(("127.0.0.1", PORT), Handler).serve_forever()
    except KeyboardInterrupt:
        pass
