#!/usr/bin/env python3
"""Exercise the native Silver LSP through its framed stdio protocol."""

import argparse
import concurrent.futures
import io
import json
import os
from pathlib import Path
import queue
import subprocess
import tempfile
import threading
import time
import unittest


SEMANTIC_TYPES = ["namespace", "type", "struct", "enum", "enumMember", "typeParameter", "parameter",
                  "variable", "property", "function", "method", "macro", "keyword", "comment", "string", "number", "operator"]
SEMANTIC_MODIFIERS = ["declaration", "definition", "readonly"]


def semantic_capability(**overrides):
    return {"tokenTypes": SEMANTIC_TYPES, "tokenModifiers": SEMANTIC_MODIFIERS,
            "formats": ["relative"], "requests": {"full": {"delta": True}, "range": True}, **overrides}


def decode_tokens(data, legend):
    if len(data) % 5:
        raise AssertionError(f"incomplete semantic token data: {data}")
    tokens = []
    line = character = 0
    for delta_line, delta_character, length, kind, modifiers in zip(*[iter(data)] * 5):
        line += delta_line
        character = delta_character if delta_line else character + delta_character
        tokens.append((line, character, length, legend["tokenTypes"][kind],
                       tuple(name for bit, name in enumerate(legend["tokenModifiers"]) if modifiers & (1 << bit))))
    return tokens


def position(text, offset):
    prefix = text[:offset].replace("\r\n", "\n").replace("\r", "\n")
    return {"line": prefix.count("\n"), "character": len(prefix.rsplit("\n", 1)[-1].encode("utf-16-le")) // 2}


def location(text, word, start=0):
    at = text.index(word, start)
    return {"start": position(text, at), "end": position(text, at + len(word))}


def apply_edits(text, edits):
    lines = text.splitlines(keepends=True)

    def offset(pos):
        if pos["line"] == len(lines) and pos["character"] == 0:
            return len(text)
        prefix = lines[pos["line"]].encode("utf-16-le")[:pos["character"] * 2].decode("utf-16-le")
        return sum(map(len, lines[:pos["line"]])) + len(prefix)

    replacements = [(offset(edit["range"]["start"]), offset(edit["range"]["end"]), edit["newText"]) for edit in edits]
    for start, end, replacement in sorted(replacements, reverse=True):
        text = text[:start] + replacement + text[end:]
    return text


class Session:
    def __init__(self, binary, root, env=None):
        self.stderr = tempfile.TemporaryFile()
        self.process = subprocess.Popen([str(binary)], cwd=root, stdin=subprocess.PIPE,
                                        stdout=subprocess.PIPE, stderr=self.stderr, env=env)
        self.messages = queue.Queue()
        self.diagnostics = {}
        self.notifications = []
        self.next_id = 0
        self.reader = threading.Thread(target=self.read, daemon=True)
        self.reader.start()

    def read(self):
        try:
            while True:
                headers = {}
                while True:
                    line = self.process.stdout.readline()
                    if not line:
                        raise EOFError("language server closed stdout")
                    if line == b"\r\n":
                        break
                    key, value = line.decode("ascii").split(":", 1)
                    headers[key.lower()] = value.strip()
                size = int(headers["content-length"])
                body = self.process.stdout.read(size)
                if len(body) != size:
                    raise EOFError("truncated JSON-RPC message")
                self.messages.put(json.loads(body))
        except Exception as error:
            self.messages.put(error)

    def send(self, method, params=None, request_id=None):
        message = {"jsonrpc": "2.0", "method": method}
        if params is not None:
            message["params"] = params
        if request_id is not None:
            message["id"] = request_id
        body = json.dumps(message, ensure_ascii=False).encode()
        self.send_raw(body)

    def send_raw(self, body):
        self.process.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        self.process.stdin.flush()

    def send_batch(self, messages):
        """Write several messages in one go, so the server reads them back to back."""
        frames = []
        for message in messages:
            body = json.dumps({"jsonrpc": "2.0", **message}, ensure_ascii=False).encode()
            frames.append(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        self.process.stdin.write(b"".join(frames))
        self.process.stdin.flush()

    def respond(self, request_id, result=None, error=None):
        message = {"jsonrpc": "2.0", "id": request_id}
        message["error" if error is not None else "result"] = error if error is not None else result
        self.send_raw(json.dumps(message).encode())

    def request(self, method, params=None):
        self.next_id += 1
        self.send(method, params, self.next_id)
        return self.wait_response(self.next_id, method)

    def wait_response(self, request_id, method="request"):
        # A response may have arrived while an earlier wait was looking for another.
        for index, stored in enumerate(self.notifications):
            if stored.get("id") == request_id and "method" not in stored:
                return self.notifications.pop(index)
        while True:
            try:
                message = self.messages.get(timeout=30)
            except queue.Empty as error:
                raise AssertionError(f"timeout waiting for {method}") from error
            if isinstance(message, Exception):
                self.stderr.seek(0)
                raise AssertionError(f"{method}: {message}\n{self.stderr.read().decode(errors='replace')}")
            if message.get("id") == request_id:
                return message
            self.notifications.append(message)
            if message.get("method") == "textDocument/publishDiagnostics":
                self.diagnostics[message["params"]["uri"]] = message["params"]

    def result(self, method, params=None):
        response = self.request(method, params)
        if "error" in response:
            raise AssertionError(f"{method}: {response['error']}")
        return response["result"]

    def wait_notification(self, method):
        """Wait for a server-sent message with the given method (request or notification)."""
        while True:
            try:
                message = self.messages.get(timeout=30)
            except queue.Empty as error:
                raise AssertionError(f"timeout waiting for {method}") from error
            if isinstance(message, Exception):
                self.stderr.seek(0)
                raise AssertionError(f"{method}: {message}\n{self.stderr.read().decode(errors='replace')}")
            if message.get("method") == method:
                return message
            self.notifications.append(message)
            if message.get("method") == "textDocument/publishDiagnostics":
                self.diagnostics[message["params"]["uri"]] = message["params"]

    def pump(self, timeout=30):
        """Read one server message into `notifications` (and `diagnostics`) and
        return it, or None when `timeout` passes first and is short."""
        try:
            message = self.messages.get(timeout=timeout)
        except queue.Empty as error:
            if timeout < 30:
                return None
            raise AssertionError("timeout waiting for a server message") from error
        if isinstance(message, Exception):
            self.stderr.seek(0)
            raise AssertionError(f"{message}\n{self.stderr.read().decode(errors='replace')}")
        self.notifications.append(message)
        if message.get("method") == "textDocument/publishDiagnostics":
            self.diagnostics[message["params"]["uri"]] = message["params"]
        return message

    def published(self, uri, version=None, accept=lambda params: True):
        """The latest push diagnostics of `uri` once they are for `version` or newer
        and `accept` approves them. The server checks in the background, so a report
        follows the edit that caused it."""
        while True:
            params = self.diagnostics.get(uri)
            if (params is not None and (version is None or params.get("version", 0) >= version)
                    and accept(params)):
                return params
            self.pump()

    def settle(self):
        """Round-trip, then read until the server is quiet for a moment, so the
        refresh requests it holds back while a message waits have arrived."""
        self.request("silver/settle")
        while self.pump(timeout=0.15) is not None:
            pass

    def wait_refreshes(self, count):
        """Wait until `count` refresh requests are in `notifications`; returns them."""
        def refreshes():
            return [message for message in self.notifications
                    if message.get("method", "").endswith("/refresh")]
        while len(refreshes()) < count:
            self.pump()
        return refreshes()

    def close(self):
        try:
            if self.process.poll() is None:
                self.result("shutdown")
                self.send("exit")
                self.process.wait(timeout=10)
                if self.process.returncode != 0:
                    self.stderr.seek(0)
                    raise AssertionError(f"server exit {self.process.returncode}: {self.stderr.read().decode(errors='replace')}")
        finally:
            if self.process.poll() is None:
                self.process.kill()
            self.process.wait()
            self.process.stdin.close()
            self.process.stdout.close()
            self.reader.join(timeout=2)
            self.stderr.close()


class NativeLsp(unittest.TestCase):
    binary = None
    stdlib_root = None

    def clean_env(self):
        # Keep sessions hermetic: the server's sysroot cascade must not pick
        # up the host's installed Silver via HOME/XDG_DATA_HOME. Tests that
        # need a stdlib set SILVER_SYSROOT explicitly.
        env = {key: value for key, value in os.environ.items()
               if key not in ("SILVER_SYSROOT", "XDG_DATA_HOME")}
        env["HOME"] = str(self.root)
        return env

    def setUp(self):
        self.directory = tempfile.TemporaryDirectory(prefix="silver-lsp-review- ")
        self.root = Path(self.directory.name)
        (self.root / "helper.ag").write_text("/// The answer.\ni32 answer(i32 value) { return value; }\n")
        (self.root / "other.ag").write_text("import helper;\ni32 other() { return answer(7); }\n")
        self.session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(self.directory.cleanup)
        self.addCleanup(self.session.close)
        self.capabilities = self.session.result("initialize", {
            "processId": None, "rootUri": self.root.as_uri(), "capabilities": {"textDocument": {
                "hover": {"contentFormat": ["markdown", "plaintext"]},
                "completion": {"completionItem": {"documentationFormat": ["markdown"]}},
                "signatureHelp": {"signatureInformation": {"documentationFormat": ["markdown"]}},
                "documentSymbol": {"hierarchicalDocumentSymbolSupport": True},
                "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix", "refactor"]}}},
                "documentLink": {"tooltipSupport": True},
                "publishDiagnostics": {"versionSupport": True, "relatedInformation": True},
                "semanticTokens": semantic_capability(),
            }},
        })["capabilities"]
        self.session.send("initialized", {})

    def open(self, text, name="main.ag", version=1):
        uri = (self.root / name).as_uri()
        self.session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": version, "text": text,
        }})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        return uri

    def at(self, uri, text, word, start=0):
        return {"textDocument": {"uri": uri}, "position": location(text, word, start)["start"]}

    def folder_session(self, folders, env=None):
        session = Session(self.binary, self.root, env=env if env is not None else self.clean_env())
        self.addCleanup(session.close)
        capabilities = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(),
            "workspaceFolders": [{"uri": path.as_uri(), "name": path.name} for path in folders],
            "capabilities": {"workspace": {"workspaceFolders": True}, "textDocument": {"diagnostic": {}}}})["capabilities"]
        self.assertEqual(capabilities["workspace"]["workspaceFolders"], {"supported": True, "changeNotifications": True})
        session.send("initialized", {})
        return session

    def semantic_session(self, capability=..., refresh=False):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        requested = {"workspace": {"semanticTokens": {"refreshSupport": refresh}}}
        if capability is not ...:
            requested["textDocument"] = {"semanticTokens": capability}
        capabilities = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": requested})["capabilities"]
        session.send("initialized", {})
        return session, capabilities

    def inlay_session(self, refresh=..., pull=False, semantic=False):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        requested = {"workspace": {"inlayHint": {}}, "textDocument": {}}
        if refresh is not ...:
            requested["workspace"]["inlayHint"]["refreshSupport"] = refresh
        if pull:
            requested["textDocument"]["diagnostic"] = {}
            requested["workspace"]["diagnostics"] = {"refreshSupport": True}
        if semantic:
            requested["textDocument"]["semanticTokens"] = semantic_capability()
            requested["workspace"]["semanticTokens"] = {"refreshSupport": True}
        capabilities = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": requested})["capabilities"]
        session.send("initialized", {})
        return session, capabilities

    def assert_refreshes(self, session, methods):
        session.settle()
        self.assertTrue(all("method" in message for message in session.notifications), session.notifications)
        requests = [message for message in session.notifications if message["method"].endswith("/refresh")]
        self.assertEqual([message["method"] for message in requests], methods)
        self.assertEqual(len({message["id"] for message in requests}), len(requests))
        for message in requests:
            self.assertIsInstance(message["id"], str)
            self.assertEqual(message, {"jsonrpc": "2.0", "id": message["id"], "method": message["method"]})
        return requests

    def test_workspace_folder_removal_excludes_closed_files_from_all_workspace_queries(self):
        active = self.root / "active"; active.mkdir()
        external = self.root / "external"; external.mkdir()
        api = 'trait Readable { i32 read(&self); }\ni32 target() { return 1; }'
        main = 'import api;\ni32 main() { return target(); }'
        outside = ('import active.api;\nstruct Other {}\nimpl Readable for Other { i32 read(&self) { return 1; } }\n'
                   'i32 loose() { return target(); }')
        (active / "api.ag").write_text(api); (active / "main.ag").write_text(main)
        (external / "outside.ag").write_text(outside)
        session = self.folder_session([active])
        self.assertEqual(session.result("workspace/symbol", {"query": "loose"}), [])
        folder = {"uri": external.as_uri(), "name": external.name}
        session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [folder], "removed": []}})
        self.assertEqual([symbol["name"] for symbol in session.result("workspace/symbol", {"query": "loose"})], ["loose"])
        api_uri = (active / "api.ag").as_uri(); main_uri = (active / "main.ag").as_uri(); outside_uri = (external / "outside.ag").as_uri()
        self.assertEqual(len(session.result("workspace/symbol", {"query": "target"})), 1)
        links = session.result("textDocument/documentLink", {"textDocument": {"uri": outside_uri}})
        self.assertEqual(links[0]["target"], api_uri)
        target = self.at(api_uri, api, "target")
        references = session.result("textDocument/references", {**target, "context": {"includeDeclaration": True}})
        self.assertEqual({item["uri"] for item in references}, {api_uri, main_uri, outside_uri})
        readable = self.at(api_uri, api, "Readable")
        self.assertEqual(len(session.result("textDocument/implementation", readable)), 1)
        hierarchy = session.result("textDocument/prepareTypeHierarchy", readable)[0]
        self.assertEqual([item["name"] for item in session.result("typeHierarchy/subtypes", {"item": hierarchy})], ["Other"])
        reports = session.result("workspace/diagnostic", {"previousResultIds": []})["items"]
        # Closed loose files are indexed but not reported: nothing opened or imports them.
        self.assertNotIn(outside_uri, {report["uri"] for report in reports})
        previous = [{"uri": report["uri"], "value": report["resultId"]} for report in reports]
        previous.append({"uri": outside_uri, "value": "stale"})
        session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [], "removed": [folder]}})
        self.assertEqual(session.result("workspace/symbol", {"query": "loose"}), [])
        references = session.result("textDocument/references", {**target, "context": {"includeDeclaration": True}})
        self.assertEqual({item["uri"] for item in references}, {api_uri, main_uri})
        self.assertEqual(session.result("textDocument/implementation", readable), [])
        self.assertEqual(session.result("typeHierarchy/subtypes", {"item": hierarchy}), [])
        call = session.result("textDocument/prepareCallHierarchy", target)[0]
        self.assertEqual([item["from"]["name"] for item in session.result("callHierarchy/incomingCalls", {"item": call})], ["main"])
        renamed = session.result("textDocument/rename", {**target, "newName": "renamed"})
        self.assertEqual(set(renamed["changes"]), {api_uri, main_uri})
        explicit = session.result("textDocument/rename", {**self.at(outside_uri, outside, "target"), "newName": "renamed"})
        self.assertEqual(set(explicit["changes"]), {api_uri, main_uri, outside_uri})
        self.assertEqual(session.result("workspace/symbol", {"query": "loose"}), [])
        reports = session.result("workspace/diagnostic", {"previousResultIds": previous})["items"]
        self.assertIn({"uri": outside_uri, "version": None, "kind": "full", "items": []}, reports)
        session.send("textDocument/didOpen", {"textDocument": {"uri": outside_uri, "version": 1, "text": outside}})
        self.assertEqual([item["name"] for item in session.result("workspace/symbol", {"query": "loose"})], ["loose"])
        session.send("textDocument/didClose", {"textDocument": {"uri": outside_uri}})
        self.assertEqual(session.result("workspace/symbol", {"query": "loose"}), [])

    def test_parallel_workspace_checks_match_sequential_and_do_not_block_requests(self):
        (self.root / "src").mkdir()
        modules = [f"part{index}" for index in range(8)]
        main_text = "".join(f"import {name};\n" for name in modules) + "i32 main() { return 0; }\n"
        (self.root / "silver.toml").write_text('name = "app"\nversion = "1"\n[bin."app"]\nentry = "src/main.ag"\n')
        (self.root / "src/main.ag").write_text(main_text)
        for index, name in enumerate(modules):
            (self.root / f"src/{name}.ag").write_text(f"i32 value{index}() {{ return missing{index}(); }}\n")
        def session(jobs):
            # A fresh cache per session: every file is checked, none reused.
            env = dict(self.clean_env(), AGLSP_JOBS=str(jobs),
                       SILVER_CACHE_DIR=str(self.root / f".cache-{jobs}-{len(os.listdir(self.root))}"))
            return self.folder_session([self.root], env=env)
        def normalized(items):
            return sorted((item["uri"], json.dumps(item["items"], sort_keys=True)) for item in items)
        sequential = session(1)
        expected = normalized(sequential.result("workspace/diagnostic", {"previousResultIds": []})["items"])
        sequential.close()
        self.assertEqual(len(expected), len(modules) + 1)
        for index, name in enumerate(modules):
            report = dict(expected)[(self.root / f"src/{name}.ag").as_uri()]
            self.assertIn(f"missing{index}", report)
        parallel = session(3)
        self.assertEqual(normalized(parallel.result("workspace/diagnostic", {"previousResultIds": []})["items"]), expected)
        parallel.close()
        # A cold pull parks while workers check; requests behind it are answered
        # meanwhile and the pull completes with the full report, never an error.
        busy = session(3)
        uri = (self.root / "src/main.ag").as_uri()
        busy.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": main_text}})
        busy.next_id += 1; pull = busy.next_id
        busy.send("workspace/diagnostic", {"previousResultIds": []}, pull)
        hover = busy.request("textDocument/hover", {"textDocument": {"uri": uri}, "position": position(main_text, main_text.index("part0"))})
        self.assertNotIn("error", hover)
        # The pull may answer while the hover is awaited; the session files it with notifications.
        answered = next((message for message in busy.notifications
                         if message.get("id") == pull and "method" not in message), None) or busy.wait_response(pull)
        self.assertNotIn("error", answered)
        self.assertEqual(normalized(answered["result"]["items"]), expected)
        busy.close()

    def pull_client(self):
        """A session that, like Zed, pulls diagnostics and accepts refresh requests."""
        env = dict(self.clean_env(), AGLSP_JOBS="1")
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {"relatedDocumentSupport": True}},
            "workspace": {"diagnostics": {"refreshSupport": True}}}})
        session.send("initialized", {})
        return session

    @staticmethod
    def heavy_text(error):
        """A document whose check takes long enough to overlap later messages."""
        body = "".join(f"i32 work{index}(i32 value) {{ return value + {index}; }}\n" for index in range(3000))
        return body + (f"i32 broken() {{ return {error}; }}\n" if error else "")

    @staticmethod
    def did_open(uri, text, version=1):
        return {"method": "textDocument/didOpen", "params": {"textDocument": {
            "uri": uri, "languageId": "silver", "version": version, "text": text}}}

    @staticmethod
    def did_change(uri, text, version):
        return {"method": "textDocument/didChange", "params": {
            "textDocument": {"uri": uri, "version": version}, "contentChanges": [{"text": text}]}}

    def test_background_pull_waits_for_the_check_and_other_requests_do_not_wait_for_it(self):
        session = self.pull_client()
        uri = (self.root / "heavy.ag").as_uri()
        text = self.heavy_text("missing_symbol")
        document = {"textDocument": {"uri": uri}}
        session.send_batch([self.did_open(uri, text),
                            {"id": 100, "method": "textDocument/diagnostic", "params": document},
                            {"id": 101, "method": "textDocument/hover", "params": {**document,
                             "position": position(text, text.index("work7("))}}])
        hover = session.wait_response(101)
        self.assertNotIn("error", hover)
        report = session.wait_response(100)
        self.assertEqual(report["result"]["kind"], "full")
        self.assertTrue(any("missing_symbol" in item["message"] for item in report["result"]["items"]))
        # Clean again: answered at once, with `unchanged` for a client that has the report.
        again = session.result("textDocument/diagnostic", {**document, "previousResultId": report["result"]["resultId"]})
        self.assertEqual(again["kind"], "unchanged")

    def test_cancelled_parked_pull_is_answered_cancelled_and_the_server_keeps_working(self):
        session = self.pull_client()
        uri = (self.root / "heavy.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send_batch([self.did_open(uri, self.heavy_text("missing_symbol")),
                            {"id": "parked", "method": "textDocument/diagnostic", "params": document},
                            {"method": "$/cancelRequest", "params": {"id": "parked"}}])
        self.assertEqual(session.wait_response("parked")["error"]["code"], -32800)
        # The check still finishes and a fresh pull gets the report; nothing was leaked or stuck.
        report = session.result("textDocument/diagnostic", document)
        self.assertTrue(any("missing_symbol" in item["message"] for item in report["items"]))

    def test_parked_pull_is_answered_when_a_newer_edit_makes_its_report_stale(self):
        session = self.pull_client()
        uri = (self.root / "heavy.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send_batch([self.did_open(uri, self.heavy_text("missing_old")),
                            {"id": 100, "method": "textDocument/diagnostic", "params": document},
                            self.did_change(uri, self.heavy_text("missing_new"), 2)])
        self.assertNotIn("error", session.wait_response(100))
        # Only the report for the newer text is ever reported afterwards.
        report = session.result("textDocument/diagnostic", document)
        messages = [item["message"] for item in report["items"]]
        self.assertTrue(any("missing_new" in message for message in messages), messages)
        self.assertFalse(any("missing_old" in message for message in messages), messages)

    def test_workspace_pull_completes_with_current_reports_after_edits(self):
        session = self.pull_client()
        uri = (self.root / "heavy.ag").as_uri()
        session.send_batch([self.did_open(uri, self.heavy_text("missing_old")),
                            {"id": 100, "method": "workspace/diagnostic", "params": {"previousResultIds": []}}])
        # An edit while the pull is parked does not complete it with the old text's report.
        session.send_batch([self.did_change(uri, self.heavy_text("missing_new"), 2)])
        answered = session.wait_response(100)
        self.assertNotIn("error", answered)
        reports = {item["uri"]: item for item in answered["result"]["items"]}
        messages = [item["message"] for item in reports[uri]["items"]]
        self.assertTrue(any("missing_new" in message for message in messages), messages)
        self.assertFalse(any("missing_old" in message for message in messages), messages)

    def test_background_result_that_changes_a_report_no_pull_waits_on_requests_a_refresh(self):
        session = self.pull_client()
        uri = (self.root / "heavy.ag").as_uri()
        session.send_batch([self.did_open(uri, self.heavy_text("missing_symbol"))])
        refresh = session.wait_notification("workspace/diagnostic/refresh")
        session.respond(refresh["id"])
        report = session.result("textDocument/diagnostic", {"textDocument": {"uri": uri}})
        self.assertTrue(any("missing_symbol" in item["message"] for item in report["items"]))

    def test_edit_that_stales_a_closed_importer_requests_a_refresh_after_a_workspace_pull(self):
        # The project entry is closed and imports the open library, so a workspace pull reports it.
        (self.root / "src").mkdir()
        (self.root / "silver.toml").write_text('name = "app"\nversion = "1"\n[bin."app"]\nentry = "src/main.ag"\n')
        library = "i32 base_value() { return 1; }\n"
        (self.root / "src/used.ag").write_text(library)
        (self.root / "src/main.ag").write_text("import used;\ni32 main() { return base_value(); }\n")
        session = self.pull_client()
        uri = (self.root / "src/used.ag").as_uri()
        session.send_batch([self.did_open(uri, library),
                            {"id": 100, "method": "workspace/diagnostic", "params": {"previousResultIds": []}}])
        self.assertNotIn("error", session.wait_response(100))
        for message in [m for m in session.notifications if m.get("method") == "workspace/diagnostic/refresh"]:
            session.respond(message["id"]); session.notifications.remove(message)
        # The open library stays clean, but the closed entry now calls a missing function and
        # no workspace pull is parked: only a refresh tells the client to pull again.
        session.send_batch([self.did_change(uri, "i32 renamed_value() { return 1; }\n", 2)])
        refresh = session.wait_notification("workspace/diagnostic/refresh")
        session.respond(refresh["id"])
        report = session.result("workspace/diagnostic", {"previousResultIds": []})
        reports = {item["uri"]: item for item in report["items"]}
        entry = reports[(self.root / "src/main.ag").as_uri()]
        self.assertTrue(any("base_value" in item["message"] for item in entry["items"]), entry)

    def test_workspace_diagnostics_cover_project_imports_and_open_files(self):
        (self.root / "src").mkdir()
        (self.root / "silver.toml").write_text('name = "app"\nversion = "1"\n[bin."app"]\nentry = "src/main.ag"\n')
        main = self.root / "src/main.ag"; used = self.root / "src/used.ag"
        loose = self.root / "examples/loose.ag"; loose.parent.mkdir()
        main.write_text('import used;\ni32 main() { return used_value(); }\n')
        used.write_text('i32 used_value() { return missing(); }\n')
        loose_text = 'import vendor.absent;\ni32 loose() { return nope(); }\n'
        loose.write_text(loose_text)
        # A nested checkout's manifest is indexed but is not this project's dependency.
        nested = self.root / "checkout/main.ag"; nested.parent.mkdir()
        (nested.parent / "silver.toml").write_text('name = "copy"\nversion = "1"\n[bin."copy"]\nentry = "main.ag"\n')
        nested.write_text('i32 main() { return copied(); }\n')
        session = self.folder_session([self.root])
        reports = {item["uri"]: item for item in session.result("workspace/diagnostic", {"previousResultIds": []})["items"]}
        self.assertIn(main.as_uri(), reports)
        self.assertTrue(any("missing" in item["message"] for item in reports[used.as_uri()]["items"]))
        self.assertNotIn(loose.as_uri(), reports)
        self.assertNotIn(nested.as_uri(), reports)
        # The loose file is still indexed for workspace queries.
        self.assertEqual([item["name"] for item in session.result("workspace/symbol", {"query": "loose"})], ["loose"])
        session.send("textDocument/didOpen", {"textDocument": {"uri": loose.as_uri(), "languageId": "silver",
                                                               "version": 1, "text": loose_text}})
        previous = [{"uri": uri, "value": report["resultId"]} for uri, report in reports.items()]
        opened = {item["uri"]: item for item in session.result("workspace/diagnostic", {"previousResultIds": previous})["items"]}
        self.assertTrue(opened[loose.as_uri()]["items"])
        session.send("textDocument/didClose", {"textDocument": {"uri": loose.as_uri()}})
        previous = [{"uri": uri, "value": report.get("resultId", "x")} for uri, report in opened.items()]
        closed = {item["uri"]: item for item in session.result("workspace/diagnostic", {"previousResultIds": previous})["items"]}
        self.assertEqual(closed[loose.as_uri()]["items"], [])

    def test_workspace_folder_batches_are_atomic_and_preserve_sysroot_imports(self):
        active = self.root / "active"; active.mkdir()
        external = self.root / "external"; external.mkdir()
        main = 'import shared;\ni32 main() { return answer(); }'
        shared = 'i32 answer() { return 7; }'
        (active / "main.ag").write_text(main); (external / "shared.ag").write_text(shared)
        (external / "unrelated.ag").write_text('i32 unrelated() { return 0; }')
        session = self.folder_session([active])
        uri = (active / "main.ag").as_uri(); target = self.at(uri, main, "answer")
        folder = {"uri": external.as_uri(), "name": external.name}
        self.assertIsNone(session.result("textDocument/definition", target))
        session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [folder], "removed": [{"uri": active.as_uri()}]}})
        self.assertIsNone(session.result("textDocument/definition", target))
        session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [folder], "removed": []}})
        self.assertEqual(session.result("textDocument/definition", target), {"uri": (external / "shared.ag").as_uri(), "range": location(shared, "answer")})
        alias = {"uri": external.as_uri() + "/./", "name": "alias"}
        session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [alias], "removed": []}})
        session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [], "removed": [folder]}})
        self.assertIsNone(session.result("textDocument/definition", target))
        installed = self.folder_session([active], env=dict(os.environ, SILVER_SYSROOT=external.name))
        installed.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [folder], "removed": []}})
        self.assertTrue(installed.result("workspace/symbol", {"query": "unrelated"}))
        installed.send("workspace/didChangeWorkspaceFolders", {"event": {"added": [], "removed": [folder]}})
        self.assertEqual(installed.result("textDocument/definition", target)["uri"], (external / "shared.ag").as_uri())
        links = installed.result("textDocument/documentLink", {"textDocument": {"uri": uri}})
        self.assertEqual(links[0]["target"], (external / "shared.ag").as_uri())
        self.assertEqual(installed.result("workspace/symbol", {"query": "unrelated"}), [])
        self.assertEqual([item["name"] for item in installed.result("workspace/symbol", {"query": "answer"})], ["answer"])

    def test_scope_aware_navigation_and_rename(self):
        text = ("/// Sum values.\ni32 add(i32 left, i32 right) { return left + right; }\n"
                "i32 main() {\n i32 value = 1;\n { i32 value = 2; @println(\"{}\", value); }\n"
                " return add(value, 3);\n}\n")
        uri = self.open(text)
        params = self.at(uri, text, "value", text.index("return add"))
        definition = self.session.result("textDocument/definition", params)
        declaration = location(text, "value", text.index("i32 main"))
        self.assertEqual(definition, {"uri": uri, "range": declaration})
        references = self.session.result("textDocument/references", {**params, "context": {"includeDeclaration": True}})
        self.assertEqual([item["range"] for item in references], [declaration, location(text, "value", text.index("return add"))])
        hover = self.session.result("textDocument/hover", params)
        self.assertIn("i32 value", hover["contents"]["value"])
        prepared = self.session.result("textDocument/prepareRename", params)
        self.assertEqual(prepared["placeholder"], "value")
        renamed = self.session.result("textDocument/rename", {**params, "newName": "result"})
        self.assertEqual(renamed["changes"][uri], [{"range": item["range"], "newText": "result"} for item in references])
        for invalid in ["return", "i32", "é", "", "9name", "let"]:
            self.assertEqual(self.session.request("textDocument/rename", {**params, "newName": invalid})["error"]["code"], -32602)
        highlights = self.session.result("textDocument/documentHighlight", params)
        self.assertEqual([item["range"] for item in highlights], [item["range"] for item in references])
        function = self.session.result("textDocument/hover", self.at(uri, text, "add", text.index("return add")))
        self.assertIn("Sum values.", function["contents"]["value"])
        self.assertIn("i32 add", function["contents"]["value"])

    def test_match_bindings_are_scoped_to_their_arm_and_payload_calls_are_not_declarations(self):
        text = ('enum Choice { First(i32); Second(i32); }\n'
                'i32 evaluate(Choice choice) {\n i32 value = 5;\n return match choice {\n'
                ' First(value): value,\n Second(other): value,\n };\n}\n')
        uri = self.open(text)
        second_value = text.index("value,", text.index("Second(other)"))
        self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(text, second_value)}),
                         {"uri": uri, "range": location(text, "value", text.index("i32 value"))})
        first_binding = text.index("value", text.index("First(value)"))
        first_use = text.index("value,", first_binding)
        rename = self.session.result("textDocument/rename", {"textDocument": {"uri": uri}, "position": position(text, first_binding), "newName": "payload"})
        self.assertEqual(rename["changes"][uri], [{"range": {"start": position(text, at), "end": position(text, at + 5)}, "newText": "payload"} for at in (first_binding, first_use)])
        updated = apply_edits(text, rename["changes"][uri])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": updated}]})
        self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(updated, updated.index("value,", updated.index("Second(other)")))}),
                         {"uri": uri, "range": location(updated, "value", updated.index("i32 value"))})
        call = ('enum Choice { First(i32); }\nChoice main() { i32 value = 3; return match value {\n'
                ' 0: Choice.First(value), _: Choice.First(value), }; }')
        uri = self.open(call, "payload-call.ag")
        for at in (call.index("value)", call.index("0:")), call.index("value)", call.index("_:"))):
            self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(call, at)}),
                             {"uri": uri, "range": location(call, "value", call.index("i32 value"))})

    def test_tuple_pattern_and_if_let_bindings_are_scoped_to_their_arm_or_then_block(self):
        text = ('i64 pick(Optional<[i64, [i64, i64]]> opt, i64 left) {\n'
                ' if let Some([left, [mid, _]]) = opt {\n  return left + mid;\n } else {\n  return left;\n }\n}\n'
                'i64 shadow(Optional<i64> x) {\n'
                ' if let Some(x) = x {\n  return x;\n }\n return 0;\n}\n'
                'i64 arm(Optional<[i64, i64]> opt, i64 first) {\n'
                ' return match opt {\n  Some(move [first, second]): first + second,\n  None: first,\n };\n}\n'
                'i64 leak([i64, i64] pair, i64 x) {\n'
                ' if let [x, y] = pair {\n  return x + y;\n }\n return x;\n}\n'
                'i64 chain(Optional<i64> left, Optional<i64> right) {\n'
                ' if let Some(a) = left {\n  return a;\n } else if let Some(b) = right {\n  return b;\n }\n return 0;\n}\n')
        uri = self.open(text, "tuple-if-let.ag")

        def definition(word, after, offset=0):
            at = text.index(word, text.index(after)) + offset
            return self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(text, at)})

        pattern_left = text.index("left", text.index("Some([left"))
        param_left = text.index("left", text.index("i64 left"))
        mid_binding = text.index("mid", text.index("Some([left"))
        self.assertEqual(definition("left", "return left + mid")["range"]["start"], position(text, pattern_left))
        self.assertEqual(definition("mid", "return left + mid")["range"]["start"], position(text, mid_binding))
        self.assertEqual(definition("left", "return left;")["range"]["start"], position(text, param_left))
        param_x = text.index("x)", text.index("Optional<i64> x"))
        pattern_x = text.index("x)", text.index("if let Some(x)"))
        self.assertEqual(definition("x {", "= x {")["range"]["start"], position(text, param_x))
        self.assertEqual(definition("x;", "return x;")["range"]["start"], position(text, pattern_x))
        first_binding = text.index("first", text.index("move [first"))
        param_first = text.index("first", text.index("i64 first"))
        self.assertEqual(definition("first", "first + second")["range"]["start"], position(text, first_binding))
        self.assertEqual(definition("first", "None: first")["range"]["start"], position(text, param_first))
        # The header's `let` is not also a declaration visible after the then block.
        self.assertEqual(definition("x;", "return x + y;")["range"]["start"],
                         position(text, text.index("x", text.index("pair, i64 x"))))
        # A chained `else if let` head binds in its own then block.
        self.assertEqual(definition("b;", "return b;")["range"]["start"],
                         position(text, text.index("b)", text.index("if let Some(b)"))))

    def test_nested_match_and_guard_occurrences_keep_distinct_binding_identities(self):
        text = ('i32 classify(i32 input) { i32 value = 5; return match input {\n'
                ' value, value > 0: match input {\n'
                '  value, value > 1: value, _: value,\n'
                ' }, _: value,\n}; }')
        uri = self.open(text)
        outer = text.index("value,", text.index("return match"))
        inner = text.index("value,", text.index("match input", outer))
        after_inner = text.index("value,", text.index("_:"))
        after_outer = text.index("value,", text.index("}, _:"))
        for use, definition in [(after_inner, outer), (after_outer, text.index("value ="))]:
            self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(text, use)}),
                             {"uri": uri, "range": {"start": position(text, definition), "end": position(text, definition + 5)}})
        renamed = self.session.result("textDocument/rename", {"textDocument": {"uri": uri}, "position": position(text, inner), "newName": "nested"})
        expected = [inner, text.index("value > 1"), text.index("value,", text.index("value > 1"))]
        self.assertEqual(renamed["changes"][uri], [{"range": {"start": position(text, at), "end": position(text, at + 5)}, "newText": "nested"} for at in expected])

    def test_lambda_parameters_shadow_captures_only_inside_their_own_body(self):
        text = ('i32 outer(i32 value) {\n'
                ' let first = (i32 value) => value + 1;\n'
                ' let next = (i32 other) => value + other;\n'
                ' i32(i32) single = (value) => value;\n'
                ' return value;\n}\n')
        uri = self.open(text)
        outer = text.index("value")
        first = text.index("value", text.index("let first"))
        untyped = text.index("value", text.index("single ="))
        for use, definition in [(text.index("value + 1"), first), (text.index("value + other"), outer),
                                (text.index("value;", untyped), untyped), (text.index("value;", text.index("return")), outer)]:
            self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(text, use)}),
                             {"uri": uri, "range": {"start": position(text, definition), "end": position(text, definition + 5)}})
        renamed = self.session.result("textDocument/rename", {"textDocument": {"uri": uri}, "position": position(text, outer), "newName": "captured"})
        expected = [outer, text.index("value + other"), text.index("value;", text.index("return"))]
        self.assertEqual(renamed["changes"][uri], [{"range": {"start": position(text, at), "end": position(text, at + 5)}, "newText": "captured"} for at in expected])

    def test_nested_and_incomplete_lambda_parameters_remain_local(self):
        text = ('i32 outer(i32 value) {\n let first = (i32 value) => {\n'
                ' let nested = (i32 value) => value;\n return value;\n };\n return value;\n}')
        uri = self.open(text)
        definitions = [text.index("value"), text.index("value", text.index("first =")), text.index("value", text.index("nested ="))]
        uses = [text.index("value;", text.index("nested =")), text.index("value;", text.index("return")), text.rindex("value;")]
        for use, definition in zip(uses, reversed(definitions)):
            self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri}, "position": position(text, use)}),
                             {"uri": uri, "range": {"start": position(text, definition), "end": position(text, definition + 5)}})
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(text, uses[0] + 5)})["items"]
        self.assertEqual(sum(item["label"] == "value" for item in items), 1)
        incomplete = 'i32 main() { let f = (i32 argument) =>'
        uri = self.open(incomplete, "incomplete-lambda.ag")
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(incomplete, len(incomplete))})["items"]
        self.assertIn("argument", {item["label"] for item in items})

    def test_local_inference_uses_the_lambda_scope_without_leaking_parameter_types(self):
        text = ('struct Point { i32 field; }\n'
                'i32 outer(Point value) { let f = (i32 value) => { let copy = value; return copy; };\n'
                ' let copy = value; return copy.field; }')
        uri = self.open(text)
        inner = text.index("copy =")
        outer = text.index("copy =", inner + 1)
        for at, expected in [(inner, "i32 copy"), (outer, "Point copy")]:
            hover = self.session.result("textDocument/hover", {"textDocument": {"uri": uri}, "position": position(text, at)})
            self.assertIn(expected, hover["contents"]["value"])
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(text, text.rindex("field;"))})["items"]
        self.assertEqual({item["label"] for item in items}, {"field"})

    def test_lambda_example_diagnostics_and_hints_use_lambda_semantics(self):
        repo = Path(__file__).resolve().parent.parent
        text = (repo / "examples" / "lambdas.ag").read_text()
        env = os.environ.copy()
        env["SILVER_SYSROOT"] = str(repo)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}}}})
        session.send("initialized", {})
        uri = (self.root / "lambdas.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        report = session.result("textDocument/diagnostic", document)
        self.assertEqual([item for item in report["items"] if item["severity"] == 1], [])
        hints = session.result("textDocument/inlayHint", {**document, "range": {
            "start": position(text, 0), "end": position(text, len(text))}})
        self.assertFalse(any("unknown" in item["label"] for item in hints))
        at = text.index("value * 2")
        before = session.result("textDocument/definition", {**document, "position": position(text, at)})
        self.assertEqual(before, {"uri": uri, "range": location(text, "value")})
        self.assertEqual(session.result("textDocument/diagnostic", {**document,
            "previousResultId": report["resultId"]})["kind"], "unchanged")
        self.assertEqual(session.result("textDocument/definition", {**document,
            "position": position(text, at)}), before)

    def test_inferred_unsafe_scope_warns_and_shows_inlay_hint(self):
        # Silver has no unsafe keyword (#117): stage1 infers unsafe operations,
        # warns at each, and the server draws `unsafe` before the `{` of the
        # innermost block holding one: a function body, a loop body or a bare
        # block, never the enclosing `if` around that bare block.
        text = ("struct Node { i64 value; }\n"
                "i64 read(Node* node) {\n    return node.value;\n}\n"
                "#[inline]\ni64 first(i64* items) {\n    return *items;\n}\n"
                "i64 safe(i64 x) {\n    i64 y = x;\n    i64* p = &y;\n    return y;\n}\n"
                "i64 sum(i64* items, i64 n) {\n    i64 total = 0;\n"
                "    for (i64 i = 0; i < n; i += 1) {\n        total += items[i];\n    }\n"
                "    if (n > 0) {\n        { total += *items; }\n    }\n    return total;\n}\n"
                "i32 main() {\n    Node n = { .value = 1 };\n    return (i32)read(&n);\n}\n")
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}}}})
        session.send("initialized", {})
        uri = (self.root / "unsafe_hint.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        report = session.result("textDocument/diagnostic", document)
        warnings = sorted((item["range"]["start"]["line"], item["message"].split("\n")[0]) for item in report["items"]
                          if item["message"].startswith("unsafe operation:"))
        self.assertEqual(warnings, [
            (2, "unsafe operation: accesses field `value` through raw pointer `Node*`"),
            (6, "unsafe operation: dereferences raw pointer `i64*`"),
            (16, "unsafe operation: indexes raw pointer `i64*` without a bounds check"),
            (19, "unsafe operation: dereferences raw pointer `i64*`"),
            # `read` touches the pointer its caller passes, so calling it is
            # unsafe too (#166) and marks `main`'s body.
            (25, "unsafe operation: calls `read`, whose unsafe operations use its raw pointer arguments")],
            report["items"])
        self.assertTrue(all(item["severity"] == 2 for item in report["items"]), report["items"])
        hints = session.result("textDocument/inlayHint", {**document, "range": {
            "start": position(text, 0), "end": position(text, len(text))}})
        unsafe = [hint for hint in hints if hint["label"] == "unsafe"]
        braces = [text.index("{", text.index("i64 read")), text.index("{", text.index("i64 first")),
                  text.index("{", text.index("i += 1)")), text.index("{ total += *items"),
                  text.index("{", text.index("i32 main"))]
        self.assertEqual(sorted((hint["position"]["line"], hint["position"]["character"]) for hint in unsafe),
                         sorted((position(text, at)["line"], position(text, at)["character"]) for at in braces), hints)
        self.assertTrue(all(hint["paddingRight"] for hint in unsafe))
        self.assertTrue(any("`read`: this block has 1 unsafe operation" in hint["tooltip"] for hint in unsafe), unsafe)

    def test_call_to_imported_unsafe_function_warns_and_follows_its_body(self):
        # Whether a function is unsafe to call (#166) depends on its body,
        # which dependency signatures otherwise drop: a call into another
        # module warns, and stops warning once that body changes.
        (self.root / "src").mkdir()
        (self.root / "silver.toml").write_text('name = "app"\nversion = "1"\n[bin."app"]\nentry = "src/main.ag"\n')
        library = "i64 peek(i64* p) {\n    return *p;\n}\ni64 peek_own() {\n    i64 v = 1;\n    i64* p = &v;\n    return *p;\n}\n"
        main_text = "import used;\ni32 main() {\n    i64 v = 1;\n    return (i32)(peek(&v) - peek_own());\n}\n"
        (self.root / "src/used.ag").write_text(library)
        (self.root / "src/main.ag").write_text(main_text)
        session = self.pull_client()
        main_uri = (self.root / "src/main.ag").as_uri()
        used_uri = (self.root / "src/used.ag").as_uri()
        session.send_batch([self.did_open(main_uri, main_text), self.did_open(used_uri, library)])
        def warnings():
            report = session.result("textDocument/diagnostic", {"textDocument": {"uri": main_uri}})
            return [(item["range"]["start"]["line"], item["message"].split("\n")[0]) for item in report["items"]]
        self.assertEqual(warnings(), [
            (3, "unsafe operation: calls `peek`, whose unsafe operations use its raw pointer arguments")])
        session.send_batch([self.did_change(used_uri, library.replace("return *p;", "return 0;", 1), 2)])
        self.assertEqual(warnings(), [])

    def test_json_macros_check_against_implicit_std_json_and_synthesized_impls(self):
        repo = Path(__file__).resolve().parent.parent
        example = (repo / "examples" / "struct_attributes.ag").read_text()
        env = os.environ.copy()
        env["SILVER_SYSROOT"] = str(repo)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}}}})
        session.send("initialized", {})
        broken = example.replace("i32 main() {\n", "i32 main() {\n    i32 wrong = \"text\";\n", 1)
        cases = [("attributes.ag", example, []),
                 ("primitive.ag", "i32 main() {\n    @println(\"{}\", @json(5));\n    return 0;\n}\n", []),
                 ("broken.ag", broken, ["type mismatch: expected i32, found str"])]
        for name, text, expected in cases:
            uri = (self.root / name).as_uri()
            session.send("textDocument/didOpen", {"textDocument": {
                "uri": uri, "languageId": "silver", "version": 1, "text": text}})
            report = session.result("textDocument/diagnostic", {"textDocument": {"uri": uri}})
            self.assertEqual([item["message"] for item in report["items"]], expected, name)

    def test_cast_block_bodies_are_checked_like_methods(self):
        text = ("struct Point { f64 x; f64 y; }\nimpl Point {\n"
                " cast f64(Point self) {\n  return \"far\";\n }\n"
                " cast i64(Point self) {\n  return (i64)self.x;\n }\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(3, "return type mismatch: expected f64, found str")])

    def test_generic_calls_require_the_methods_their_bodies_call(self):
        # Methods on a type parameter come from its bounds (#179): `unused`
        # calls one no bound declares, and `Box` lacks the bound's trait
        # (#189).
        text = ("struct Box { i64 v; }\nstruct Bag { i64 v; }\n"
                "trait Getter { i64 get(&self); }\n"
                "impl Getter for Bag {\n i64 get(&self) { return self.v; }\n}\n"
                "i64 call_get<T{Getter}>(&T value) {\n return value.get() + value.get();\n}\n"
                "i64 unused<T>(T value) {\n return value.missing();\n}\n"
                "i64 outer<U{Getter}>(U value) {\n return call_get(&value);\n}\n"
                "i64 shadowed<T>(T value) {\n {\n  Bag value = { .v = 3 };\n  return value.get();\n }\n}\n"
                "i64 main() {\n Box b = { .v = 1 };\n Bag g = { .v = 2 };\n"
                " i64 direct = call_get(&b) + call_get(&g);\n"
                " return direct + outer(b) + outer(g) + shadowed(b);\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(10, "cannot call method `missing` on type parameter `T`: `T` has no bounds"),
                          (24, "`Box` does not implement `Getter`, which `call_get` requires of `T`"),
                          (25, "`Box` does not implement `Getter`, which `outer` requires of `U`")])

    def test_generic_method_calls_check_arity_and_concrete_parameters(self):
        text = ("struct Box { i64 v; }\nimpl Box {\n"
                " i64 put<U>(&self, U value, i64 extra) { return self.v + extra; }\n}\n"
                "i64 main() {\n Box b = { .v = 1 };\n"
                " i64 fits = b.put(3, 2) + b.put(\"x\", 4);\n"
                " return fits + b.put(3);\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(7, "no matching overload for 'put', given i32, expected one of: put(&Box, U, i64)")])

    def test_global_and_designated_initializers_match_build(self):
        # Each initializer that `build` cannot emit fails `check` too. A
        # constant expression such as `1 + 2` folds, so it is accepted.
        text = ("struct P { i64 x; i64 y; i64 z; }\n"
                "i64 second = 3;\n"
                "i64 first = second;\n"
                "i64 sum = 1 + 2;\n"
                "P mixed = { .y = 1, 2 };\n"
                "P typed = { .x = \"x\" };\n"
                "P ordered = { 1, 2, 3 };\n"
                "i32 grid[4] = { 1, [2] = 5, 6 };\n"
                "i64 calls() { return 1; }\n"
                "i64 main() {\n"
                " i32 past[2] = { [1] = 7, 8 };\n"
                " return first + sum + ordered.x + (i64)grid[2] + (i64)past[1];\n}\n"
                "i64 dynamic() {\n i32 slots[4] = { [calls()] = 7 };\n return (i64)slots[1];\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(2, "global initializer must be a compile-time constant expression"),
                          (4, "cannot mix positional/indexed items with named struct initializer"),
                          (5, "type mismatch: expected i64, found str"),
                          (10, "array initializer index 2 is out of bounds for 2 elements"),
                          (14, "array initializer index must be a constant integer")])

    def test_self_parameters_in_pointer_impls_take_the_pointer_type(self):
        text = ("struct Record { i64 v; }\nimpl Record* {\n"
                " Self pick(Self self, Self other) { return other; }\n"
                " i64 get(Self self) { return self.v; }\n}\n"
                "i64 main() {\n Record r = { .v = 3 };\n Record s = { .v = 5 };\n"
                " Record* p = &r;\n Record* q = p.pick(&s);\n return q.v + p.get();\n}\n")
        uri = self.open(text)
        # `self.v` through the receiver is safe; `q.v` in main is the one
        # inferred unsafe operation (#118).
        self.assertEqual([item["message"].split("\n")[0] for item in self.session.published(uri, 1)["diagnostics"]],
                         ["unsafe operation: accesses field `v` through raw pointer `Record*`"])

    def test_positional_and_self_struct_literals_are_checked(self):
        text = ("struct P { i64 x; str y; }\nimpl P {\n"
                " Self make(i64 v) {\n  Self r = { .x = v, .y = 1 };\n  return r;\n }\n}\n"
                "i64 main() {\n P ok = { 1, \"a\" };\n P bad = { 1, 2 };\n return ok.x + bad.x;\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(3, "type mismatch: expected str, found i32"),
                          (9, "type mismatch: expected str, found i32")])

    def test_moves_and_initialization_are_checked_at_each_control_flow_boundary(self):
        # Each function from `branch` to `rvalue_field` misuses one boundary; `controls`
        # moves and reinitializes on every path, moves once in a compound
        # assignment's subscript, and a compound store reinitializes its
        # target, so it must stay accepted.
        text = ("trait Drop { void drop(*self); }\n"
                "struct Tok { i64 id; }\n"
                "impl Drop for Tok { void drop(*self) { } }\n"
                "struct Pair { Tok left; Tok right; }\n"
                "enum Slot { Full(Tok); Empty; }\n"
                "void take(Tok t) { }\n"
                "i64 peek(&Tok t) { return t.id; }\n"
                "Tok mk(i64 id) { Tok t; t.id = id; return move t; }\n"
                "i64 branch(bool f) { Tok t = mk(1); if (f) { take(t); } return peek(&t); }\n"
                "i64 looped(i64 n) { Tok t = mk(1); while (n > 0) { take(t); n -= 1; } return 0; }\n"
                "i64 broke() { Tok t = mk(1); while (true) { take(t); break; } return peek(&t); }\n"
                "i64 deferred() { Tok t = mk(1); defer peek(&t); take(t); return 0; }\n"
                "i64 maybe_init(bool f) { Tok t; if (f) { t = mk(1); } return peek(&t); }\n"
                "i64 field(Pair p) { take(move p.left); return peek(&p.left); }\n"
                "i64 selected(bool f) { Tok t = mk(1); Tok u = f ? t : mk(2); return peek(&t) + peek(&u); }\n"
                "i64 bound(Slot s) { match s { Full(move x) : { take(x); return peek(&x); }, Empty : { return 0; } } }\n"
                "struct Bag { Pair* data; }\n"
                "impl Bag { Pair __index_get(*self, i64 i) { return self.data[i]; } }\n"
                "i64 element(Bag b) { take(move b[0].left); return peek(&b[0].right); }\n"
                "i64 loop_field(i64 n) { Pair p; p.right = mk(1); while (n > 0) { take(move p.left); n -= 1; } return 0; }\n"
                "i64 read_tail(Slot s) { return (match s { Full(move x) : x, Empty : { Tok k = mk(1); defer take(k); k; } }).id; }\n"
                "i64 read_branch(bool f) { Tok t = mk(1); i64 id = (f ? t : mk(2)).id; return peek(&t) + id; }\n"
                "i64 read_arm(Slot s, Tok t) { i64 id = (match s { Full(x) : t, Empty : mk(2) }).id; return peek(&t) + id; }\n"
                "struct Crate<T> { T* data; }\n"
                "impl<T> Crate<T> { T __index_get(*self, i64 i) { return self.data[i]; } }\n"
                "i64 generic_element(Crate<Tok> c) { take(c[0]); return 0; }\n"
                "i64 subscript(Tok t) { Pair ps[2]; ps[slot(t)].left = mk(1); return peek(&t); }\n"
                "struct Guard { Tok leaf; }\n"
                "impl Drop for Guard { void drop(*self) { } }\n"
                "Guard guard() { Guard g; g.leaf = mk(1); return g; }\n"
                "i64 rvalue_field(bool f) { take(guard().leaf); Tok u = f ? mk(2) : guard().leaf; return 0; }\n"
                "struct Rec { i64 n; Tok token; }\n"
                "i64 eat(Rec r) { return 1; }\n"
                "i64 controls(bool f) {\n"
                "    Tok t = mk(1);\n"
                "    if (f) { take(t); t = mk(2); }\n"
                "    Pair p; p.left = mk(3); p.right = mk(4);\n"
                "    take(move p.left);\n"
                "    p.left = mk(5);\n"
                "    Tok s = mk(6); i64 ids[2]; ids[slot(s)] += 1;\n"
                "    Tok r = mk(7); Tok rs[1]; rs[0] = mk(8); rs[slot(r)].id += 1;\n"
                "    Rec q; q.n = 0; q.token = mk(9); q.n += eat(move q); i64 qn = q.n;\n"
                "    return peek(&t) + peek(&p.left);\n"
                "}\n"
                "i64 slot(Tok t) { return 0; }\n"
                "i32 main() { return 0; }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(8, "use of possibly moved value 't'"),
                          (9, "use of possibly moved value 't'"),
                          (10, "use of moved value 't'"),
                          (11, "use of moved value 't'"),
                          (12, "use of possibly uninitialized value 't'"),
                          (13, "use of moved value 'p.left'"),
                          (14, "use of possibly moved value 't'"),
                          (15, "use of moved value 'x'"),
                          (18, "cannot move an element out of 'Bag' by indexing: the container still owns it; "
                               "use take, pop, swap_remove, or a reference"),
                          (19, "use of moved value 'p.left'"),
                          (20, "use of moved value 'k'"),
                          (21, "use of possibly moved value 't'"),
                          (22, "use of possibly moved value 't'"),
                          (25, "cannot move an element out of 'Crate<Tok>' by indexing: the container still owns it; "
                               "use take, pop, swap_remove, or a reference"),
                          (26, "use of moved value 't'"),
                          (30, "cannot move 'leaf' out of 'Guard' because it implements Drop"),
                          (30, "cannot move 'leaf' out of 'Guard' because it implements Drop")])

    def test_a_generic_body_is_move_checked_for_each_instantiation(self):
        # A value of type `T` or `GW<T>` is owned only once `T` is bound, so
        # each call is checked with its type arguments. A Copy instantiation of
        # the same body, and a body whose own check already rejects it, report
        # nothing new; a second call with the same owned type reports nothing again.
        # A generic call inside an instance is checked with its own binding, and
        # a recursive call is not checked again inside its own instance.
        text = ("trait Drop { void drop(*self); }\n"
                "struct Tok { i64 id; }\n"
                "impl Drop for Tok { void drop(*self) { } }\n"
                "struct GW<T> { T inner; }\n"
                "struct Crate<T> { T* data; }\n"
                "impl<T> Crate<T> { T __index_get(*self, i64 i) { return self.data[i]; } }\n"
                "void dup<T>(T a) { T b = a; T c = a; }\n"
                "void g<T>(GW<T> a) { GW<T> b = a; GW<T> c = a; }\n"
                "void b4<T>(Crate<T> c) { GW<T> w = { .inner = c[0] }; }\n"
                "void once<T>(T a) { T b = a; }\n"
                "void both<T>(Tok t, T a) { Tok u = t; Tok v = t; }\n"
                "Tok mk(i64 id) { Tok t; t.id = id; return move t; }\n"
                "void twice<T>(T a) { T b = a; T c = a; }\n"
                "void outer<T>(T a) { twice(a); }\n"
                "void fan<T>(T a, i64 n) { if (n > 0) { fan(a, n - 1); fan(a, n - 2); } }\n"
                "T back<T>(T a) { T b = a; T c = a; return move a; }\n"
                "i32 main() {\n"
                "    dup(mk(1)); dup(mk(2)); dup(3);\n"
                "    GW<Tok> w = { .inner = mk(4) }; g(w);\n"
                "    GW<i64> n = { .inner = 5 }; g(n);\n"
                "    Crate<Tok> c; b4(c); Crate<i64> d; b4(d);\n"
                "    once(mk(6)); both(mk(7), mk(8));\n"
                "    outer(mk(9)); outer(10); fan(mk(11), 40); fan(12, 40);\n"
                "    Tok r = back(mk(13)); i64 k = back(14);\n"
                "    return 0;\n"
                "}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(10, "use of moved value 't'"),
                          (6, "use of moved value 'a'"),
                          (7, "use of moved value 'a'"),
                          (8, "cannot move an element out of 'Crate<Tok>' by indexing: the container still owns it; "
                              "use take, pop, swap_remove, or a reference"),
                          (14, "use of moved value 'a'"),
                          (15, "use of moved value 'a'"),
                          (15, "use of moved value 'a'"),
                          (12, "use of moved value 'a'")])

    def test_an_assignment_in_a_generic_instance_is_move_checked(self):
        # `b = a` compares `T` with the bound `Tok`, so the instance's
        # bindings apply there as they do for `let` and `return`.
        text = ("trait Drop { void drop(*self); }\n"
                "struct Tok { i64 id; }\n"
                "impl Drop for Tok { void drop(*self) { } }\n"
                "Tok mk(i64 id) { Tok t; t.id = id; return move t; }\n"
                "void bad<T>(T a) { T b; b = a; T c = a; }\n"
                "i32 main() { bad(mk(1)); bad(2); return 0; }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(4, "use of moved value 'a'")])

    def test_a_type_named_like_a_type_parameter_does_not_loop_the_instance_check(self):
        # Binding `T` to `GW<T>`, where the inner `T` is the struct, would
        # substitute into itself without end.
        text = ("struct T { i64 n; }\n"
                "struct GW<X> { X inner; }\n"
                "void once<T>(T a) { T b = a; }\n"
                "i32 main() { T t = { .n = 1 }; GW<T> w = { .inner = t }; once(w); once(t); return 0; }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([item for item in diagnostics if item["severity"] == 1], [])

    def test_a_caller_type_named_like_a_callee_parameter_keeps_its_own_type(self):
        # In `two`, the bound of `B` is the caller's Copy struct `A`, which must
        # not read as the callee's `A` (bound to the owned `Tok`), so `two`
        # reports nothing.
        text = ("trait Drop { void drop(*self); }\n"
                "struct Tok { i64 id; }\nimpl Drop for Tok { void drop(*self) { } }\n"
                "struct A { i64 n; }\n"
                "void two<A, B>(A x, B y) { B p = y; B q = y; }\n"
                "i32 main() {\n Tok u = { .id = 2 };\n A a = { .n = 1 };\n"
                " two(move u, a);\n return 0;\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([item["message"] for item in diagnostics if item["severity"] == 1], [])

    def test_a_deep_pointer_type_argument_is_still_move_checked(self):
        # The name scan walks pointer layers to their leaf, so a bound with
        # many of them is still bound and its instance still checked.
        stars = "*" * 40
        text = ("trait Drop { void drop(*self); }\n"
                "struct Tok { i64 id; }\nimpl Drop for Tok { void drop(*self) { } }\n"
                "struct GW<X> { X inner; Tok tok; }\n"
                "void dup<T>(T a) { T b = a; T c = a; }\n"
                "i32 main() {\n GW<i64" + stars + "> w = { .inner = (i64" + stars + ")0, .tok = { .id = 1 } };\n"
                " dup(move w);\n return 0;\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics
                          if item["severity"] == 1],
                         [(4, "use of moved value 'a'")])

    def test_a_call_that_never_returns_ends_its_path(self):
        # The branch that moves `t` aborts, so the read after the `if` only
        # sees `t` intact. Without the abort the read is still rejected.
        text = ("trait Drop { void drop(*self); }\n"
                "struct Tok { i64 id; }\n"
                "impl Drop for Tok { void drop(*self) { } }\n"
                "void take(Tok t) { }\ni64 peek(&Tok t) { return t.id; }\n"
                "i64 stops(bool flag) {\n Tok t = { .id = 1 };\n"
                " if (flag) { take(t); abort(); }\n return peek(&t);\n}\n"
                "i64 falls(bool flag) {\n Tok t = { .id = 1 };\n"
                " if (flag) { take(t); }\n return peek(&t);\n}\n"
                "i64 shadowed(bool flag, void() abort) {\n Tok t = { .id = 1 };\n"
                " if (flag) { take(t); abort(); }\n return peek(&t);\n}\n"
                "void quiet() { }\n"
                "i64 main() { return stops(false) + falls(false) + shadowed(false, quiet); }\n"
                "void abort() { while (true) { } }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        # A callback parameter named `abort` returns, so it ends no path.
        self.assertEqual([item["range"]["start"]["line"] for item in diagnostics], [13, 18])

    def test_a_non_callable_local_shadows_a_global_function(self):
        # A local or parameter hides a global function of the same name, so
        # calling an integer or a struct value is rejected. A generic
        # parameter's value may still be called.
        text = ("i64 f(i64 x) { return x; }\n"
                "struct Record { i64 n; }\n"
                "i64 by_int(i64 f) { return f(1); }\n"
                "i64 by_struct(Record f) { return f(1); }\n"
                "i64 by_generic<F>(F f) { return f(1); }\n"
                "i32 main() { Record r = { .n = 1 }; return (i32)(by_int(2) + by_struct(r) + by_generic(f)); }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics
                          if item["severity"] == 1],
                         [(2, "'f' is not callable"), (3, "'f' is not callable")])

    def test_a_local_callable_is_checked_against_its_own_signature(self):
        # The parameter `f` shadows the function `f`, so its signature rules.
        text = ("void f(i64 a, i64 b) { }\n"
                "i64 run(void(str) f, i64([i64, i64]) g) {\n f(\"ok\");\n f();\n f(true);\n"
                " return g([1, 2]);\n}\n"
                "void print_it(str s) { }\ni64 add([i64, i64] p) { return p[0] + p[1]; }\n"
                "i64 main() { return run(print_it, add); }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(3, "function 'f' expected 1 arguments, got 0"),
                          (4, "mismatched argument type for parameter 1: expected str, got bool")])

    def test_an_unassigned_field_of_a_value_built_field_by_field_reads_as_zero(self):
        # Array elements are not zero-filled: a whole-array read needs each one,
        # though an element built field by field counts, and so does an array
        # field of a struct built field by field. An incomplete owned array
        # blocks a read of the value that holds it, not of a sibling field,
        # however deep it sits.
        text = ("trait Drop { void drop(*self); }\nstruct Text { i64 n; }\n"
                "impl Text { i64 len(&self) { return self.n; } }\nimpl Drop for Text { void drop(*self) { } }\n"
                "struct Opts { i64 n; Text items; }\n"
                "i64 built() {\n Opts o;\n o.n = 1;\n return o.items.len();\n}\n"
                "i64 empty() {\n Opts o;\n return o.items.len();\n}\n"
                "i64 element() {\n Text a[2];\n a[0] = { .n = 1 };\n return a[1].len();\n}\n"
                "i64 whole() {\n Text a[2];\n a[0] = { .n = 1 };\n Text b[2] = move a;\n return b[0].len();\n}\n"
                "i64 full() {\n Text a[2];\n a[0] = { .n = 1 };\n a[1] = { .n = 2 };\n Text b[2] = move a;\n return b[1].len();\n}\n"
                "i64 fields() {\n Opts a[1];\n a[0].n = 1;\n Opts b[1] = move a;\n return b[0].items.len();\n}\n"
                "struct Holder { i64 n; Text spare; Text items[2]; }\n"
                "i64 holder() {\n Holder h;\n h.n = 1;\n h.items[0] = { .n = 1 };\n Text moved[2] = move h.items;\n return moved[1].len();\n}\n"
                "i64 nested() {\n Holder h;\n h.n = 1;\n h.items[0] = { .n = 1 };\n Holder g = move h;\n return g.n;\n}\n"
                "i64 sibling() {\n Holder h;\n h.n = 1;\n return h.spare.len();\n}\n"
                "struct Shelf { i64 n; Holder inner; }\n"
                "i64 inner() {\n Shelf s;\n s.n = 1;\n Holder h = move s.inner;\n return h.n;\n}\n"
                "struct D8 { Holder x; } struct D7 { D8 x; } struct D6 { D7 x; } struct D5 { D6 x; }\n"
                "struct D4 { D5 x; } struct D3 { D4 x; } struct D2 { D3 x; } struct D1 { D2 x; }\n"
                "struct Tower { i64 n; D1 base; }\n"
                "i64 deep() {\n Tower t;\n t.n = 1;\n Tower u = move t;\n return u.n;\n}\n"
                "i64 main() { return built() + empty() + element() + whole() + full() + fields() + holder() + nested()\n"
                "  + sibling() + inner() + deep(); }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(12, "use of uninitialized value 'o'"),
                          (17, "use of uninitialized value 'a[1]'"),
                          (22, "use of 'a' before 'a[...]' is initialized"),
                          (43, "use of 'h.items' before 'h.items[...]' is initialized"),
                          (50, "use of 'h' before 'h.items[...]' is initialized"),
                          (62, "use of uninitialized value 's.inner'"),
                          (71, "use of 't' before 't.base' is initialized")])

    def test_a_computed_index_reads_a_field_no_element_moved(self):
        # A read through a computed index needs its field on every element,
        # so moving `.left` out of one element leaves `.right` readable.
        text = ("trait Drop { void drop(*self); }\nstruct Text { i64 n; }\n"
                "impl Drop for Text { void drop(*self) { } }\n"
                "impl Text { i64 inspect(&self) { return self.n; } }\n"
                "struct Pair { Text left; Text right; }\n"
                "Text mk(i64 i) { Text t; t.n = i; return move t; }\n"
                "i64 pick() { return 0; }\n"
                "i64 sibling() {\n Pair pairs[2];\n pairs[0].left = mk(1); pairs[0].right = mk(2);\n"
                " pairs[1].left = mk(3); pairs[1].right = mk(4);\n Text taken = move pairs[0].left;\n"
                " return pairs[pick()].right.inspect() + pairs[pick()].right.n;\n}\n"
                "i64 moved() {\n Pair pairs[2];\n pairs[0].left = mk(1); pairs[0].right = mk(2);\n"
                " pairs[1].left = mk(3); pairs[1].right = mk(4);\n Text taken = move pairs[0].left;\n"
                " return pairs[pick()].left.inspect();\n}\n"
                "i64 main() { return sibling() + moved(); }\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(19, "use of partially moved value 'pairs': 'pairs[0].left' was moved")])

    def test_returned_pointee_places_and_unrelated_c_results_are_not_local_escapes(self):
        # A result of the parameter's pointee type (`i64*` from `i64**`) is a
        # loaded value; any other pointer result may view the argument.
        text = ('extern "C" i64* pick(i64* base, i64** slots, i64 count);\n'
                'extern "C" i64* same(i64* value);\n'
                'extern "C" f64* reinterpret(i64* value);\n'
                'extern "C" &i64 view(i64* value);\n'
                'extern "C" void* slot_address(void** slot);\n'
                "struct Doc { i64 count; }\n"
                "i64* count_of(Doc* doc) { return &doc.count; }\n"
                "i64* first(i64* base) {\n i64* slot = base;\n return pick(base, &slot, 1);\n}\n"
                "i64* leak_call() {\n i64 local = 3;\n return same(&local);\n}\n"
                "Doc** leak_slot(Doc* doc) { return &doc; }\n"
                "f64* leak_cast() {\n i64 local = 3;\n return reinterpret(&local);\n}\n"
                "&i64 leak_ref() {\n i64 local = 3;\n return view(&local);\n}\n"
                "void* leak_address() {\n void* slot = (void*)0;\n return slot_address(&slot);\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual({item["range"]["start"]["line"] for item in diagnostics}, {13, 15, 18, 22, 26})
        self.assertTrue(all("does not outlive" in item["message"] for item in diagnostics))

    def test_references_do_not_escape_through_generics_containers_or_fields(self):
        # A `T` parameter carries a reference when `T` is one, a `Vec<&T>`
        # keeps what it is given, and a struct field keeps its referent.
        # A method with a shared receiver cannot keep its argument.
        text = ("struct Tok { i64 id; }\n"
                "struct View { &Tok r; }\n"
                "struct Bag<T> { T item; }\n"
                "impl<T> Bag<T> { void put(&mut self, T item) { self.item = item; } "
                "bool inspect(&self, T candidate) { return true; } }\n"
                "T same<T>(T x) { return x; }\n"
                "T left<T>(T a, T b) { return a; }\n"
                "&Tok through() {\n Tok t;\n return same(&t);\n}\n"
                "&Tok kept(&Tok p) {\n Tok t;\n return left(p, &t);\n}\n"
                "View field() {\n Tok t;\n View w;\n w.r = &t;\n return w;\n}\n"
                "i64 stored() {\n Bag<&Tok> refs;\n {\n Tok t;\n refs.put(&t);\n }\n return refs.item.id;\n}\n"
                "i64 aliased() {\n Bag<&Tok> refs;\n {\n Tok t;\n let r = &t;\n refs.put(r);\n }\n return refs.item.id;\n}\n"
                "i64 local() {\n Tok t;\n Bag<&Tok> refs;\n refs.put(&t);\n let r = same(&t);\n return refs.item.id + r.id + same(5);\n}\n"
                "bool inspected() {\n Bag<&Tok> refs;\n {\n Tok t;\n bool seen = refs.inspect(&t);\n }\n return true;\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(8, "returned reference does not outlive the function (it borrows a local "
                              "value; return a reference to a global or a reference parameter instead)"),
                          (18, "returned reference does not outlive the function (it borrows a local "
                               "value; return a reference to a global or a reference parameter instead)"),
                          (26, "reference to a block-local value escapes its scope"),
                          (35, "reference to a block-local value escapes its scope")])

    def test_a_slice_keeps_its_vec_borrowed_while_it_is_used(self):
        # `[T] s = v[a:b]` views the container's buffer, which a push may move.
        text = ("struct Buf { i64* data; i64 len; }\n"
                "impl Buf {\n [i64] __slice_get(&self, i64 start, i64 end) { [i64] s; return s; }\n"
                " void push(&mut self, i64 value) { self.len += 1; }\n}\n"
                "i64 kept() {\n Buf v;\n v.len = 0;\n [i64] s = v[:];\n"
                " v.push(2);\n return s[0];\n}\n"
                "i64 done() {\n Buf v;\n v.len = 0;\n [i64] s = v[0:1];\n"
                " i64 first = s[0];\n v.push(2);\n return first;\n}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(9, "cannot borrow 'v' as mutable because it is already borrowed as shared")])

    def test_explicit_generic_calls_raw_pointees_and_overwrites(self):
        # An explicit `same<&T>(...)` call keeps its argument's loan like an
        # inferred one, and a generic callee that only returns one argument
        # does not taint the others. A raw pointee's field is not bounded by
        # the pointer slot, but the slot itself is. A reference reassigned
        # before a container stores it no longer holds its first referent.
        text = (
                "struct Tok { i64 id; }\n"
                "struct Owner { Tok field; }\n"
                "struct Bag<T> { T item; }\n"
                "impl<T> Bag<T> { void put(&mut self, T item) { self.item = item; } }\n"
                "T same<T>(T x) { return x; }\n"
                "Owner global_owner;\n"
                "&Tok explicit_through() {\n"
                " Tok t;\n"
                " return same<&Tok>(&t);\n"
                "}\n"
                "i64 explicit_loan() {\n"
                " i64 n = 1;\n"
                " &i64 view = same<&i64>(&n);\n"
                " n = 2;\n"
                " return *view;\n"
                "}\n"
                "&Tok choose(&Tok good, &Tok ignored) { return same(good); }\n"
                "&Tok chosen(&Tok p) {\n"
                " Tok t;\n"
                " return choose(p, &t);\n"
                "}\n"
                "i64 pointee() {\n"
                " Bag<&Tok> bag;\n"
                " {\n"
                " Owner* raw = &global_owner;\n"
                " bag.put(&raw.field);\n"
                " }\n"
                " return 0;\n"
                "}\n"
                "i64 slot() {\n"
                " Bag<&Owner*> bag;\n"
                " {\n"
                " Owner* raw = &global_owner;\n"
                " bag.put(&raw);\n"
                " }\n"
                " return (*bag.item).field.id;\n"
                "}\n"
                "i64 overwritten() {\n"
                " Tok outer;\n"
                " Bag<&Tok> bag;\n"
                " {\n"
                " Tok t;\n"
                " &Tok r = &t;\n"
                " r = &outer;\n"
                " bag.put(r);\n"
                " }\n"
                " return 0;\n"
                "}\n")
        uri = self.open(text)
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertEqual([(item["range"]["start"]["line"], item["message"]) for item in diagnostics],
                         [(8, "returned reference does not outlive the function (it borrows a local "
                              "value; return a reference to a global or a reference parameter instead)"),
                          (13, "cannot assign to 'n' because it is borrowed"),
                          (35, "reference to a block-local value escapes its scope")])

    def test_shared_values_and_lock_blocks_resolve_to_user_declarations(self):
        repo = Path(__file__).resolve().parent.parent
        text = ("import std.sync;\n"
                "void add(&shared i64 total, i64 amount) {\n"
                " lock total { total += amount; }\n}\n"
                "i64 main() {\n shared i64 count = 0;\n add(&count, 2);\n"
                " i64 seen = 0;\n lock count { seen = count; }\n return seen;\n}\n")
        env = os.environ.copy()
        env["SILVER_SYSROOT"] = str(repo)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        legend = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}, "semanticTokens": semantic_capability()}}})["capabilities"][
            "semanticTokensProvider"]["legend"]
        session.send("initialized", {})
        uri = (self.root / "shared.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        self.assertEqual(session.result("textDocument/diagnostic", document)["items"], [])
        # Inside a lock block the locked name resolves to the user's declaration,
        # never to the locals the block lowers to.
        inside = {**document, "position": location(text, "total", text.index("lock total {") + 12)["start"]}
        declaration = location(text, "total")
        self.assertEqual(session.result("textDocument/definition", inside), {"uri": uri, "range": declaration})
        self.assertIn("total", session.result("textDocument/hover", inside)["contents"]["value"])
        self.assertNotIn("__lock", session.result("textDocument/hover", inside)["contents"]["value"])
        references = session.result("textDocument/references", {**inside, "context": {"includeDeclaration": True}})
        self.assertEqual(len(references), 3)
        renamed = session.result("textDocument/rename", {**document,
            "position": location(text, "count")["start"], "newName": "tally"})
        self.assertEqual(len(renamed["changes"][uri]), 4)
        symbols = json.dumps(session.result("textDocument/documentSymbol", document))
        self.assertNotIn("__lock", symbols)
        # The words are keywords, and the code they lower to adds no tokens.
        tokens = decode_tokens(session.result("textDocument/semanticTokens/full", document)["data"], legend)
        starts = [(line, character) for line, character, *_ in tokens]
        self.assertEqual(starts, sorted(set(starts)))
        kinds = {(line, character): kind for line, character, _, kind, _ in tokens}
        for word, start in [("shared", text.index("shared i64 count")), ("lock", text.index("lock count")),
                            ("shared", text.index("shared i64 total")), ("lock", text.index("lock total"))]:
            at = position(text, start)
            self.assertEqual(kinds[(at["line"], at["character"])], "keyword", word)
        inside = position(text, text.index("seen = count") + len("seen = "))
        self.assertEqual(kinds[(inside["line"], inside["character"])], "variable")
        items = session.result("textDocument/completion", {**document,
            "position": position(text, text.index("seen = count") + len("seen = "))})["items"]
        self.assertFalse(any(item["label"].startswith("__lock") for item in items))
        # The formatter lays out the sugar like any other block.
        params = {**document, "options": {"tabSize": 1, "insertSpaces": True}}
        self.assertEqual(apply_edits(text, session.result("textDocument/formatting", params)),
                         text.replace("{ total += amount; }", "{\n  total += amount;\n }")
                         .replace("{ seen = count; }", "{\n  seen = count;\n }"))
        # An `as` alias is its own declaration, apart from an outer local with
        # its name; a locked name right after `{` is still highlighted.
        alias = ("import std.sync;\n"
                 "i64 main() {\n i64 x = 0;\n shared i64 m = 1;\n lock m as x { x += 1; }\n"
                 " lock m /* again */{m += x;}\n return x;\n}\n")
        alias_uri = (self.root / "alias.ag").as_uri()
        alias_document = {"textDocument": {"uri": alias_uri}}
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": alias_uri, "languageId": "silver", "version": 1, "text": alias}})
        self.assertEqual(session.result("textDocument/diagnostic", alias_document)["items"], [])
        body = position(alias, alias.index("x += 1"))
        self.assertEqual(session.result("textDocument/definition", {**alias_document, "position": body}),
                         {"uri": alias_uri, "range": location(alias, "x", alias.index("as x") + 3)})
        outer = session.result("textDocument/rename", {**alias_document,
            "position": location(alias, "x")["start"], "newName": "y"})["changes"][alias_uri]
        self.assertEqual(apply_edits(alias, outer), alias.replace("i64 x", "i64 y").replace("+= x", "+= y")
                         .replace("return x", "return y"))
        inner = session.result("textDocument/rename", {**alias_document, "position": body,
            "newName": "value"})["changes"][alias_uri]
        self.assertEqual(apply_edits(alias, inner), alias.replace("as x { x += 1", "as value { value += 1"))
        # A comment after the place leaves the place's lookups intact.
        for start in [alias.index("lock m /*") + 5, alias.index("m += x")]:
            self.assertEqual(session.result("textDocument/definition",
                                            {**alias_document, "position": position(alias, start)}),
                             {"uri": alias_uri, "range": location(alias, "m", alias.index("shared i64 m") + 11)})
        tokens = decode_tokens(session.result("textDocument/semanticTokens/full", alias_document)["data"], legend)
        kinds = {(line, character): kind for line, character, _, kind, _ in tokens}
        for start in [alias.index("as x") + 3, alias.index("x += 1"), alias.index("m += x")]:
            at = position(alias, start)
            self.assertEqual(kinds.get((at["line"], at["character"])), "variable", alias[start:start + 6])
        # Locking a place again inside its own block, or moving the value out
        # of the block, is reported where it happens.
        misuse = ("import std.sync;\nimport std.mem.vec;\nstruct Pool { shared Vec<i64> items; }\n"
                  "void drain(&Pool pool) {\n lock pool.items as a { lock pool.items as b { } }\n}\n")
        moved = misuse.replace("lock pool.items as a { lock pool.items as b { } }",
                               "lock pool.items as items { Vec<i64> mine = items; }")
        # A tuple, a match arm, or a variant payload consumes the value too.
        in_tuple = moved.replace("Vec<i64> mine = items;", "[Vec<i64>, i64] pair = [items, 0];")
        in_match = moved.replace("Vec<i64> mine = items;",
                                 "i64 k = 0; Vec<i64> mine = match k { 0: items, _: items };")
        in_variant = moved.replace("Vec<i64> mine = items;", "Wrap w = Wrap.Some(items);").replace(
            "struct Pool", "enum Wrap { Some(Vec<i64>); Empty; } struct Pool")
        indexed = ("import std.sync;\nimport std.mem.vec; import std.string;\n"
                   "struct Pool { shared Vec<String> items; }\nvoid drain(&Pool pool) {\n"
                   " lock pool.items as items { String first = move items[0]; }\n}\n")
        # The guard of `lock state.get()` points into `state` until the block ends.
        owner = ("import std.sync;\nimport std.mem.arc;\ni64 main() {\n"
                 " Arc<Mutex<i64>> state = Arc<Mutex<i64>>.new(Mutex<i64>.new(1));\n"
                 " lock state.get() as count { state.drop(); count = 2; }\n return 0;\n}\n")
        # A match arm cannot take a locked enum's payload out of the block.
        payload = misuse.replace("struct Pool { shared Vec<i64> items; }",
                                 "enum Bin { Full(Vec<i64>); Empty; } struct Pool { shared Bin items; }").replace(
            "lock pool.items as a { lock pool.items as b { } }",
            "lock pool.items as items { Vec<i64> mine = match items { Full(owned): owned, Empty: Vec<i64>.new() }; }")
        payload_move = payload.replace("Full(owned)", "Full(move owned)")
        # `lock get(&owner)` and `lock view` (with `view = &owner`) keep `owner` borrowed.
        through_call = ("import std.sync;\nstruct Owner { Mutex<i64> cell; }\n"
                        "&Mutex<i64> get(&Owner owner) { return &owner.cell; }\nvoid consume(Owner _o) { }\n"
                        "i64 main() { Owner owner = { .cell = Mutex<i64>.new(1) };"
                        " lock get(&owner) as value { consume(move owner); value = 2; } return 0; }\n")
        through_view = through_call.replace("lock get(&owner) as value",
                                            "&Mutex<i64> view = &owner.cell; lock view as value")
        # Only a `Vec<Task<T>>` joins the tasks pushed into it when it drops.
        forgetful = ("struct Forgetful { i64 count; }\nimpl Forgetful { void push(&mut self, Task<void> _t) { } }\n"
                     "void read(&i64 _v) { }\n"
                     "i64 main() {\n i64 value = 1; Forgetful bag; bag.push(launch read(&value)); return 0;\n}\n")
        # A generic body that uses its `T` directly is wrong for a shared `T`.
        generic = ("import std.sync;\n\n\nT twice<T>(T a) {\n return a + a;\n}\n"
                   "i64 main() {\n shared i64 total = 1;\n Mutex<i64> other = twice(move total);\n return 0;\n}\n")
        # A field a task borrows cannot be moved or dropped before the task joins.
        field = ("import std.mem.vec;\nstruct Holder { Vec<i64> items; }\ni64 size(&Vec<i64> values) { return values.len(); }\n"
                 "i64 keep(Vec<i64> values) { return values.len(); }\n"
                 "i64 pass(Holder h) { Task<i64> t = launch size(&h.items); i64 n = keep(h.items); return n + wait t; }\n")
        returned = field.replace("i64 n = keep(h.items); return n + wait t;", "return h.items;").replace(
            "i64 pass(Holder h) { Task<i64> t", "Vec<i64> pass(Holder h) { Task<i64> _t")
        dropped = field.replace("i64 n = keep(h.items);", "h.items.drop(); i64 n = 0;")
        for version, (source, message) in enumerate([
                (misuse, "`pool.items` is already locked by an enclosing lock block; locking it again would deadlock"),
                (moved, "cannot move 'items' out of its lock block: the shared value still owns it; clone it instead"),
                (in_tuple, "cannot move 'items' out of its lock block: the shared value still owns it; clone it instead"),
                (in_match, "cannot move 'items' out of its lock block: the shared value still owns it; clone it instead"),
                (in_variant, "cannot move 'items' out of its lock block: the shared value still owns it; "
                             "clone it instead"),
                (indexed, "cannot move 'items[...]' out of its lock block: the shared value still owns it; "
                          "clone it instead"),
                (owner, "cannot drop 'state' inside a lock block on it: the lock guard points into it\nnote: locked here"),
                (payload, "cannot move 'owned' out of its lock block: the shared value still owns it; clone it instead"),
                (payload_move, "cannot move 'owned' out of its lock block: the shared value still owns it; "
                               "clone it instead"),
                (through_call, "cannot move out of 'owner' because it is borrowed\nnote: locked here"),
                (through_view, "cannot move out of 'owner' because it is borrowed\nnote: locked here"),
                (forgetful, "a launch that borrows 'value' can only be pushed into a local `Vec<Task<T>>`, "
                            "whose drop joins its tasks; `bag` is not one"),
                (field, "cannot move out of 'h.items' because it is borrowed\n"
                        "note: borrowed by a task launched here"),
                (returned, "cannot move out of 'h.items' because it is borrowed\n"
                        "note: borrowed by a task launched here"),
                (dropped, "cannot drop 'h.items' because it is borrowed by a launched task\n"
                          "note: borrowed by a task launched here")], 2):
            session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": version},
                "contentChanges": [{"text": source}]})
            errors = {(item["message"], item["range"]["start"]["line"])
                      for item in session.result("textDocument/diagnostic", alias_document)["items"]}
            self.assertIn((message, 4), errors)
        session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": 19},
            "contentChanges": [{"text": generic}]})
        errors = {(item["message"], item["range"]["start"]["line"])
                  for item in session.result("textDocument/diagnostic", alias_document)["items"]}
        self.assertIn(("generic call requires 'Mutex<i64> + Mutex<i64>', but no overload exists "
                       "for that operator", 8), errors)
        # A `#[safe]` struct is Send only when every type argument is.
        session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": 20},
            "contentChanges": [{"text": "import std.mem.rc;\n#[safe]\nstruct Triple<A, B, C> { A a; B b; C* c; }\n"
                                "void take(Triple<i64, i64, Rc<i64>> _t) {}\n"
                                "i64 main() {\n Triple<i64, i64, Rc<i64>> t;\n"
                                " Task<void> worker = launch take(move t);\n wait worker;\n return 0;\n}\n"}]})
        messages = [item["message"] for item in session.result("textDocument/diagnostic", alias_document)["items"]]
        self.assertIn("launch argument of type Triple<i64, i64, Rc<i64>> is not Send: "
                      "Rc<T> carries a shared non-atomic reference count", messages)
        # A launch is judged by the overload type checking chose, not the
        # first one with its name and arity.
        overloads = ("import std.mem.rc;\ni64 f(&i64 v) { return *v; }\ni64 f(&Rc<i64> _v) { return 0; }\n"
                     "i64 work(i64 v) { return v; }\ni64 work(&i64 v) { return *v; }\n"
                     "i64 main() {\n i64 x = 1;\n Rc<i64> r = Rc<i64>.new(1);\n"
                     " Task<i64> plain = launch work(21);\n Task<i64> fine = launch f(&x);\n"
                     " Task<i64> bad = launch f(&r);\n return wait plain + wait fine + wait bad;\n}\n")
        session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": 21},
            "contentChanges": [{"text": overloads}]})
        errors = [(item["message"], item["range"]["start"]["line"])
                  for item in session.result("textDocument/diagnostic", alias_document)["items"]]
        self.assertEqual(errors, [("launch argument of type &Rc<i64> is not Send: "
                                   "Rc<T> carries a shared non-atomic reference count", 10)])
        # A launch argument is the binding in scope there, not an outer one
        # with its name.
        shadowed = ("import std.mem.rc;\ni64 peek<T>(&T _v) { return 0; }\ni64 own(i64 v) { return v; }\n"
                    "i64 bad() {\n i64 x = 1;\n { Rc<i64> x = Rc<i64>.new(2); return wait launch peek(&x); }\n}\n"
                    "i64 fine() {\n Rc<i64> x = Rc<i64>.new(2);\n"
                    " { i64 x = 1; return wait launch peek(&x) + wait launch own(x); }\n}\n")
        session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": 22},
            "contentChanges": [{"text": shadowed}]})
        errors = [(item["message"], item["range"]["start"]["line"])
                  for item in session.result("textDocument/diagnostic", alias_document)["items"]]
        self.assertEqual(errors, [("launch argument of type &Rc<i64> is not Send: "
                                   "Rc<T> carries a shared non-atomic reference count", 5)])
        # A reference parameter takes only an explicit borrow.
        bare = ("i64 read(&i64 v) { return *v; }\n&i64 pick(&i64 v) { return v; }\n"
                "i64 main() {\n i64 x = 1;\n Task<i64> a = launch read(x);\n"
                " Task<i64> b = launch read(pick(&x));\n return wait a + wait b;\n}\n")
        session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": 23},
            "contentChanges": [{"text": bare}]})
        errors = [(item["message"], item["range"]["start"]["line"])
                  for item in session.result("textDocument/diagnostic", alias_document)["items"]]
        self.assertEqual(errors, [
            ("launch passes `x` to a reference parameter without `&`: declare it `shared`, "
             "or move it into the task through a by-value parameter", 4),
            ("a borrowed launch argument must be `&place`, `&mut place`, or a reference variable", 5)])
        # Each source and the (message, line) errors it must report, exactly.
        for version, (source, expected) in enumerate([
                # A worker pool declared with `let` is a Vec<Task<T>> too.
                ("import std.mem.vec;\ni64 read(&i64 v) { return *v; }\ni64 main() {\n i64 value = 3;\n"
                 " let pool = Vec<Task<i64>>.new();\n pool.push(launch read(&value));\n return 0;\n}\n", []),
                # Writing a field a task reads is a conflict.
                ("struct Owner { i64 field; }\ni64 read(&i64 v) { return *v; }\ni64 main() {\n"
                 " Owner owner; owner.field = 1; Task<i64> t = launch read(&owner.field);\n"
                 " owner.field = 2;\n return wait t;\n}\n",
                 [("cannot assign to 'owner.field' because it is borrowed", 4)]),
                # A borrowed global's own type decides Send for a generic `&T`.
                ("import std.mem.rc;\nRc<i64> counter;\nvoid peek<T>(&T _v) { }\ni64 main() {\n"
                 " Task<void> t = launch peek(&counter);\n wait t;\n return 0;\n}\n",
                 [("launch argument of type &Rc<i64> is not Send: Rc<T> carries a shared non-atomic reference count", 4)]),
                # Only the borrowed field crosses into the task, not its whole owner.
                ("struct State { i64 count; i64* data; }\nState state;\nvoid peek<T>(&T _v) { }\ni64 main() {\n"
                 " wait launch peek(&state.count);\n wait launch peek(&state.data);\n return 0;\n}\n",
                 [("launch argument of type &i64* is not Send: raw pointer types are not Send: move owned "
                   "values (Box/Vec) or pass a Channel across threads", 5)]),
                # A generic body that locks its `T` needs a bound and a shared argument.
                ("import std.sync;\nvoid touch<T>(&T value) { lock value { } }\ni64 main() {\n i64 plain = 1;\n"
                 " touch(&plain);\n return 0;\n}\n",
                 [("`value` is `T`, not shared: declare it `shared T` to lock it", 1)]),
                # A reference parameter takes only its own pointee type.
                ("import std.sync;\nvoid bump(&shared i64 c) { lock c { c += 1; } }\ni64 main() {\n i64 plain = 0;\n"
                 " bump(&plain);\n return 0;\n}\n",
                 [("no matching overload for 'bump', given i64*, expected one of: bump(&Mutex<i64>)", 4)]),
                # A reference to a narrower number cannot stand in for a wider one.
                ("void put(&mut i64 out) { *out = 1; }\ni64 main() {\n i32 small = 0;\n put(&mut small);\n"
                 " return 0;\n}\n",
                 [("no matching overload for 'put', given i32*, expected one of: put(&mut i64)", 3)]),
                # A `let` value needs `&` like any other local.
                ("void mutate(&mut i64 v) { *v += 1; }\ni64 start() { return 0; }\ni64 main() {\n"
                 " let value = start();\n Task<void> task = launch mutate(value);\n wait task;\n return 0;\n}\n",
                 [("no matching overload for 'mutate', given i64, expected one of: mutate(&mut i64)", 4)]),
                # A borrowed call result is not a place the launch can track.
                ("i64 read(&i64 v) { return *v; }\ni64 pick(&i64 v) { return *v; }\ni64 main() {\n i64 x = 1;\n"
                 " Task<i64> t = launch read(&pick(&x));\n return wait t;\n}\n",
                 [("a borrowed launch argument must be `&place`, `&mut place`, or a reference variable", 4)]),
                # A generic `&Vec<T>` is judged by its concrete `T`.
                ("import std.mem.vec;\nimport std.mem.rc;\ni64 count<T>(&Vec<T> values) { return values.len(); }\n"
                 "i64 main() {\n Vec<Rc<i64>> values = Vec<Rc<i64>>.new();\n Task<i64> t = launch count(&values);\n"
                 " return wait t;\n}\n",
                 [("launch argument of type &Vec<Rc<i64>> is not Send: Rc<T> carries a shared non-atomic "
                   "reference count", 5)]),
                # A generic body cannot move its locked `T` out either.
                ("import std.sync;\nimport std.mem.vec;\nvoid take<T>(&Mutex<T> m) { lock m as value { T mine = value; } }\n"
                 "i64 main() {\n Mutex<Vec<i64>> state = Mutex<Vec<i64>>.new(Vec<i64>.new());\n take(&state);\n"
                 " return 0;\n}\n",
                 [("cannot move 'value' out of its lock block: the shared value still owns it; clone it instead", 2)]),
                # Launches in methods are checked like launches in functions.
                ("import std.mem.rc;\nvoid inspect(&Rc<i64> _r) { }\nstruct Runner { i64 n; }\nimpl Runner {\n"
                 " void go(&self) {\n  Rc<i64> rc = Rc<i64>.new(1);\n  Task<void> t = launch inspect(&rc);\n"
                 "  wait t;\n }\n}\n",
                 [("launch argument of type &Rc<i64> is not Send: Rc<T> carries a shared non-atomic "
                   "reference count", 6)]),
                ("void bump(&mut i64 v) { *v += 1; }\nstruct Runner { i64 n; }\nimpl Runner {\n i64 go(&self) {\n"
                 "  i64 value = 1;\n  Task<void> t = launch bump(&mut value);\n  value = 5;\n  wait t;\n"
                 "  return value;\n }\n}\n",
                 [("cannot assign to 'value' because it is borrowed", 6)]),
                # Explicit type arguments do not hide a launch's borrows.
                ("void worker<T>(&mut T value, T add) { *value = *value + add; }\ni64 main() {\n i64 value = 1;\n"
                 " Task<void> t = launch worker<i64>(&mut value, 1);\n value = 2;\n wait t;\n return 0;\n}\n",
                 [("cannot assign to 'value' because it is borrowed", 4)]),
                # An inferred `let` is judged by its initializer's type.
                ("import std.mem.vec;\ni64 count<T>(&Vec<T> values) { return values.len(); }\ni64 main() {\n"
                 " let values = Vec<i64>.new();\n Task<i64> t = launch count(&values);\n return wait t;\n}\n", []),
                ("import std.mem.vec;\nimport std.mem.rc;\ni64 count<T>(&Vec<T> values) { return values.len(); }\n"
                 "i64 main() {\n let values = Vec<Rc<i64>>.new();\n Task<i64> t = launch count(&values);\n"
                 " return wait t;\n}\n",
                 [("launch argument of type &Vec<Rc<i64>> is not Send: Rc<T> carries a shared non-atomic "
                   "reference count", 5)]),
                # A method's parameters are checked too.
                ("import std.mem.rc;\nvoid worker(Rc<i64> _r) { }\nstruct Runner { i64 n; }\nimpl Runner {\n"
                 " void go(&self, Rc<i64> value) {\n  Task<void> t = launch worker(move value);\n  wait t;\n }\n}\n",
                 [("launch argument of type Rc<i64> is not Send: Rc<T> carries a shared non-atomic "
                   "reference count", 5)]),
                # A field read through a reference passes only that field.
                ("import std.mem.rc;\nstruct Holder { Rc<i64> r; i64 n; }\ni64 twice(i64 x) { return x * 2; }\n"
                 "i64 doubled(&Holder h) {\n Task<i64> t = launch twice(h.n);\n return wait t;\n}\n", []),
                # A field of an inferred `let` is judged by the initializer's type.
                ("import std.mem.rc;\nstruct Holder { Rc<i64> r; i64 n; }\n"
                 "Holder make_holder() { Holder h; h.r = Rc<i64>.new(1); h.n = 2; return h; }\n"
                 "i64 take(Rc<i64> _r) { return 0; }\ni64 main() {\n let holder = make_holder();\n"
                 " Task<i64> t = launch take(holder.r);\n return wait t;\n}\n",
                 [("launch argument of type Rc<i64> is not Send: Rc<T> carries a shared non-atomic "
                   "reference count", 6)]),
                # A field read through an inferred reference passes only that field.
                ("import std.mem.rc;\nstruct Holder { Rc<i64> r; i64 n; }\nHolder g_holder;\n"
                 "&Holder get_holder() { return &g_holder; }\ni64 twice(i64 x) { return x * 2; }\n"
                 "i64 main() {\n let h = get_holder();\n Task<i64> t = launch twice(h.n);\n return wait t;\n}\n", []),
                # A task that writes through `&mut` needs a mutable loan.
                ("void bump(&mut i64 v) { *v += 1; }\ni64 main() {\n i64 x = 0;\n Task<void> t = launch bump(&x);\n"
                 " wait t;\n return x;\n}\n",
                 [("a launch argument for a `&mut` parameter must be `&mut place` or a `&mut` reference "
                   "variable", 3)]),
                # Passing a borrowed local to a `&T` parameter reads it; it does not move it.
                ("import std.mem.vec;\ni64 inspect(&Vec<i64> data) { return data.len(); }\ni64 main() {\n"
                 " Vec<i64> data = Vec<i64>.new();\n Task<i64> t = launch inspect(&data);\n"
                 " i64 n = inspect(data);\n return wait t + n;\n}\n", []),
                # A plain call names no overload, so a by-value overload still counts as a move.
                ("import std.mem.vec;\ni64 consume(Vec<i64> value) { i64 n = value.len(); value.drop(); return n; }\n"
                 "i64 consume(&Vec<i64> value) { return value.len(); }\ni64 inspect(&Vec<i64> data) { return data.len(); }\n"
                 "i64 main() {\n Vec<i64> data = Vec<i64>.new();\n Task<i64> t = launch inspect(&data);\n"
                 " i64 n = consume(data);\n return wait t + n;\n}\n",
                 [("cannot move out of 'data' because it is borrowed", 7)]),
                # A `&mut` parameter needs `&mut place`; a plain argument is
                # rejected before it could write through a task's loan.
                ("import std.mem.vec;\ni64 inspect(&Vec<i64> data) { return data.len(); }\n"
                 "void mutate(&mut Vec<i64> data) { data.push(1); }\ni64 main() {\n Vec<i64> data = Vec<i64>.new();\n"
                 " Task<i64> t = launch inspect(&data);\n mutate(data);\n return wait t;\n}\n",
                 [("no matching overload for 'mutate', given Vec<i64>, expected one of: mutate(&mut Vec<i64>)", 6)]),
                ("import std.mem.vec;\ni64 inspect(&Vec<i64> data) { return data.len(); }\n"
                 "void mutate(&mut Vec<i64> data) { data.push(1); }\ni64 main() {\n Vec<i64> data = Vec<i64>.new();\n"
                 " Task<i64> t = launch inspect(&data);\n mutate(&mut data);\n return wait t;\n}\n",
                 [("cannot borrow 'data' as mutable because it is already borrowed as shared", 6)]),
                # A method's `&T` parameter borrows a plain argument too.
                ("import std.mem.vec;\nstruct Reader { i64 base; }\nimpl Reader {\n"
                 " i64 read(&self, &Vec<i64> data) { return self.base + data.len(); }\n}\n"
                 "i64 inspect(&Vec<i64> data) { return data.len(); }\ni64 main() {\n Reader r;\n r.base = 1;\n"
                 " Vec<i64> data = Vec<i64>.new();\n Task<i64> t = launch inspect(&data);\n"
                 " i64 n = r.read(data);\n return wait t + n;\n}\n", []),
                # The call is judged by the function type checking calls, the first `&` one here.
                ("import std.mem.vec;\ni64 peek(&Vec<i64> data) { return data.len(); }\n"
                 "i64 inspect(&Vec<i64> _data) { return 1; }\ni64 inspect(&mut Vec<i64> _data) { return 2; }\n"
                 "i64 main() {\n Vec<i64> data = Vec<i64>.new();\n Task<i64> t = launch peek(&data);\n"
                 " i64 n = inspect(data);\n return wait t + n;\n}\n", []),
                # A method is judged by its receiver's type, not another type's method of that name.
                ("import std.mem.vec;\nstruct Reader { i64 base; }\nstruct Taker { i64 base; }\nimpl Reader {\n"
                 " i64 read(&self, &Vec<i64> data) { return self.base + data.len(); }\n}\nimpl Taker {\n"
                 " i64 read(&self, Vec<i64> data) { i64 n = data.len(); data.drop(); return n; }\n}\n"
                 "i64 inspect(&Vec<i64> data) { return data.len(); }\ni64 main() {\n Reader r;\n r.base = 1;\n"
                 " Vec<i64> data = Vec<i64>.new();\n Task<i64> t = launch inspect(&data);\n"
                 " i64 n = r.read(data);\n return wait t + n;\n}\n", []),
                # A method's lock guard is checked too.
                ("import std.sync;\nvoid consume(Mutex<i64> _m) { }\nstruct Runner { i64 n; }\nimpl Runner {\n"
                 " void go(&self) {\n  Mutex<i64> state = Mutex<i64>.new(1);\n"
                 "  lock state as value { consume(move state); value = 2; }\n }\n}\n",
                 [("cannot move out of 'state' because it is borrowed", 6)]),
                # A locked enum's payload cannot be passed on by value.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value { Full(text): consume(text), Empty: consume(String.new()) }; }\n"
                 " return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 7)]),
                # A local named like a locked payload owns its own value.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n  Full(text): { String text = String.from_str(\"b\"); consume(move text); },\n"
                 "  Empty: consume(String.new()) }; }\n return 0;\n}\n", []),
                # The shadow ends with its block.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n"
                 "  Full(text): { { String text = String.from_str(\"b\"); text.drop(); } consume(text); },\n"
                 "  Empty: consume(String.new()) }; }\n return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 8)]),
                # A match on a locked payload binds locked payloads too.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "enum Outer { Wrap(Bin); Nothing; }\ni64 main() {\n String s = String.from_str(\"a\");\n"
                 " shared Outer state = Outer.Wrap(Bin.Full(move s));\n lock state as value { match value {\n"
                 "  Wrap(inner): match inner { Full(text): consume(text), Empty: consume(String.new()) },\n"
                 "  Nothing: consume(String.new()) }; }\n return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 9)]),
                # A consumed match result holds its arms' payloads.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value {\n"
                 "  [String, i64] r = match value { Full(text): [text, 0], Empty: [String.new(), 1] };\n"
                 "  r[0].drop();\n }\n return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 8)]),
                # So is a statement match's result, which is dropped.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value {\n  match value { Full(text): [text, 0], Empty: [String.new(), 1] };\n }\n"
                 " return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 8)]),
                # A macro's local shadows a locked name only inside the macro.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "macro i64 scratch() { String text = String.new(); text.drop(); return 0; }\ni64 main() {\n"
                 " String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n  Full(text): { i64 _z = @scratch(); consume(text); },\n"
                 "  Empty: consume(String.new()) }; }\n return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 9)]),
                # A nested match's own binding is not the locked payload it shadows.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid consume(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n  Full(text): { String c = String.from_str(\"c\");"
                 " Bin other = Bin.Full(move c);\n   String r = match other { Full(move text): text, Empty: String.new() };"
                 " r.drop(); },\n  Empty: consume(String.new()) }; }\n return 0;\n}\n", []),
                # An inner integer match's binding shadows the locked payload.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\ni64 main() {\n"
                 " String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n  Full(payload): match 0 { payload: payload },\n"
                 "  Empty: 0 }; }\n return 0;\n}\n", []),
                # A block's own local leaves the locked payload's type intact after it.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\ni64 main() {\n"
                 " String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n  Full(text): { { i64 text = 0; }\n"
                 "   let moved = text; },\n  Empty: {} }; }\n return 0;\n}\n",
                 [("cannot move 'text' out of its lock block: the shared value still owns it; clone it instead", 8)]),
                # A by-value method consumes a locked payload.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\n"
                 "void eat(String s) { s.drop(); }\nimpl String { void consume(self) { eat(self); } }\ni64 main() {\n"
                 " String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n  Full(payload): payload.consume(),\n"
                 "  Empty: {} }; }\n return 0;\n}\n",
                 [("cannot move 'payload' out of its lock block: the shared value still owns it; clone it instead", 9)]),
                # A borrowing overload keeps a locked payload in place; the by-value one moves it.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nimpl String {\n"
                 " i64 inspect(&self) { return self.len(); }\n"
                 " i64 inspect(self, i64 tag) { i64 n = self.len() + tag; self.drop(); return n; }\n}\ni64 main() {\n"
                 " String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n i64 seen = 0;\n"
                 " lock state as value { match value {\n  Full(payload): { seen = payload.inspect(); },\n"
                 "  Empty: { seen = 0; } }; }\n lock state as value { match value {\n"
                 "  Full(payload): { seen = payload.inspect(1); },\n  Empty: { seen = 0; } }; }\n return seen;\n}\n",
                 [("cannot move 'payload' out of its lock block: the shared value still owns it; clone it instead", 15)]),
                # Between overloads of one arity, the argument types choose the receiver mode.
                ("import std.sync;\nimport std.string;\nstruct Tag { i64 t; }\nimpl String {\n"
                 " i64 inspect(&self, Tag tag) { return tag.t; }\n"
                 " i64 inspect(self, i64 n) { self.drop(); return n; }\n}\ni64 main() {\n"
                 " shared String state = String.from_str(\"a\");\n Tag tag = { .t = 0 };\n i64 r = 0;\n"
                 " lock state as value { r = value.inspect(tag); }\n"
                 " lock state as value { r = value.inspect(1); }\n return r;\n}\n",
                 [("cannot move 'value' out of its lock block: the shared value still owns it; clone it instead", 12)]),
                # A conditional's result can be the locked value.
                ("import std.sync;\nimport std.string;\ni64 main() {\n shared String state = String.from_str(\"a\");\n"
                 " bool choose = true;\n lock state as value {\n  String out = choose ? value : String.new();\n"
                 "  out.drop();\n }\n return 0;\n}\n",
                 [("cannot move 'value' out of its lock block: the shared value still owns it; clone it instead", 6)]),
                # A loop header's local shadows the locked payload only inside the loop.
                ("import std.sync;\nimport std.string;\nenum Bin { Full(String); Empty; }\nvoid eat(String s) { s.drop(); }\n"
                 "i64 main() {\n String s = String.from_str(\"a\");\n shared Bin state = Bin.Full(move s);\n"
                 " lock state as value { match value {\n"
                 "  Full(payload): { for (i64 payload = 0; payload < 1; payload += 1) { } eat(payload); },\n"
                 "  Empty: {} }; }\n return 0;\n}\n",
                 [("cannot move 'payload' out of its lock block: the shared value still owns it; clone it instead", 8)]),
                # Writing through an index changes a value a task borrows.
                ("import std.mem.vec;\ni64 inspect(&Vec<i64> data) { return data.len(); }\ni64 main() {\n"
                 " Vec<i64> data = Vec<i64>.new();\n data.push(1);\n Task<i64> t = launch inspect(&data);\n"
                 " data[0] = 2;\n data[0] += 1;\n return wait t;\n}\n",
                 [("cannot assign to 'data' because it is borrowed", 6),
                  ("cannot assign to 'data' because it is borrowed", 7)]),
                # An inferred tuple's elements must be Send to borrow it into a task.
                ("struct Bad { i64* p; }\n[Bad, i64] make_pair() { Bad b; return [b, 1]; }\n"
                 "[i64, i64] make_plain() { return [1, 2]; }\ni64 peek<T>(&T value) { return 0; }\ni64 main() {\n"
                 " let pair = make_pair();\n let plain = make_plain();\n Task<i64> t = launch peek(&pair);\n"
                 " Task<i64> u = launch peek(&plain);\n return wait t + wait u;\n}\n",
                 [("launch argument of type &[Bad, i64] is not Send: field 'p' of 'Bad': raw pointer types are not Send: move owned values (Box/Vec) or pass a Channel across threads", 7)]),
                # A reference to a shared value borrows it; its initializer is not a value to wrap.
                ("import std.sync;\ni64 main() {\n shared i64 m = 0;\n &shared i64 r = &m;\n lock r { r += 1; }\n"
                 " return 0;\n}\n", [])], 24):
            session.send("textDocument/didChange", {"textDocument": {"uri": alias_uri, "version": version},
                "contentChanges": [{"text": source}]})
            errors = [(item["message"].split("\n")[0].split(" (help:")[0], item["range"]["start"]["line"])
                      for item in session.result("textDocument/diagnostic", alias_document)["items"]
                      if item.get("severity", 1) == 1]
            self.assertEqual(errors, expected, source)
        # Using a shared value outside a lock names the fix.
        session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": text.replace(" i64 seen = 0;", " i64 seen = count + 1;")}]})
        messages = [item["message"] for item in session.result("textDocument/diagnostic", document)["items"]]
        self.assertTrue(any("lock count { ... }" in message for message in messages), messages)

    def test_push_lambda_diagnostics_report_real_errors_and_clear_after_edits(self):
        original = ('i32 main() {\n i32 value = 4;\n'
                    ' let shadow = (i32 value) => value + 1;\n'
                    ' let captured = (i32 argument) => argument + value;\n'
                    ' i32(i32) identity = (argument) => argument;\n'
                    ' return shadow(captured(identity(2)));\n}\n')
        uri = (self.root / "push-lambdas.ag").as_uri()
        unknown = original.replace("=> argument;", "=> argument + missing_local;")
        capture = original.replace("=> argument;", "=> argument + value;")
        cases = [(original, None, None),
                 (unknown, "unknown identifier 'missing_local'", "missing_local"),
                 (capture, "a capturing lambda cannot be stored in a function pointer; use an inferred binding",
                  "(argument) => argument + value"),
                 (original, None, None)]
        for version, (text, message, token) in enumerate(cases, 1):
            if version == 1:
                self.session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": version, "text": text}})
            else:
                self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                    "contentChanges": [{"text": text}]})
            with self.subTest(version=version):
                for word, use, declaration in [("value", text.index("=> value"), text.index("let shadow")),
                                               ("value", text.index("argument + value"), text.index("i32 value =")),
                                               ("argument", text.index("=> argument", text.index("identity =")), text.index("identity ="))]:
                    self.assertEqual(self.session.result("textDocument/definition", self.at(uri, text, word, use)),
                                     {"uri": uri, "range": location(text, word, declaration)})
                published = self.session.published(uri, version)
                self.assertEqual(published["version"], version)
                errors = [item for item in published["diagnostics"] if item["severity"] == 1]
                expected = [] if message is None else [{"range": location(text, token), "severity": 1,
                                                       "source": "silver", "message": message}]
                self.assertEqual(errors, expected)

    def test_push_diagnostics_report_core_type_errors_and_clear_after_fixes(self):
        # The editor shares `agc check`'s expression checker, so a core type
        # error it once filtered out now reaches the document.
        valid = ('struct Counter { i32 n; }\n'
                 'impl Counter { void bump(Counter* self, i32 by) { self.n = self.n + by; } }\n'
                 'i32 total(Counter* c) { c.bump(1); return c.n; }\n')
        uri = (self.root / "push-core-types.ag").as_uri()
        cases = [(valid, []),
                 (valid.replace("c.bump(1)", 'c.bump("one")'),
                  ["no matching overload for 'bump', given str, expected one of: bump(Counter*, i32)"]),
                 (valid.replace("c.bump(1)", "c.reset()"), ["unknown method 'reset' on type Counter"]),
                 # A trait Counter does not implement cannot supply `reset`.
                 ('trait Reset { void reset(*self) { } }\nstruct Other { i32 n; }\n'
                  'impl Reset for Other { }\n' + valid.replace("c.bump(1)", "c.reset()"),
                  ["unknown method 'reset' on type Counter"]),
                 # An impl for a primitive is not a blanket impl.
                 ('trait Reset { void reset(*self) { } }\nimpl Reset for i32 { }\n'
                  + valid.replace("c.bump(1)", "c.reset()"),
                  ["unknown method 'reset' on type Counter"]),
                 # An implemented trait's default body is an impl method.
                 ('trait Reset { void reset(*self) { } }\nimpl Reset for Counter { }\n'
                  + valid.replace("c.bump(1)", "c.reset()"), []),
                 # A generic trait's default takes the impl's type arguments.
                 ('trait Echo<T> { T echo(&self, T x) { return x; } }\nimpl Echo<i32> for Counter { }\n'
                  + valid.replace("c.bump(1)", "i32 e = c.echo(c.n)"), []),
                 ('trait Echo<T> { T echo(&self, T x) { return x; } }\nimpl Echo<i32> for Counter { }\n'
                  + valid.replace("c.bump(1)", 'c.echo("one")'),
                  ["no matching overload for 'echo', given str, expected one of: echo(&Counter, i32)"]),
                 # A local named like the type parameter stays a value.
                 ('trait Marker<T> { i64 number(&self) { i64 T = 7; return T; } }\n'
                  'impl Marker<i32> for Counter { }\n'
                  + valid.replace("c.bump(1)", "i64 m = c.number()"), []),
                 # Every overload of a default the impl lacks is copied.
                 ('trait Pair { i64 pick(&self, i64 a) { return a; }\n'
                  ' i64 pick(&self, i64 a, i64 b) { return a + b; } }\nimpl Pair for Counter { }\n'
                  + valid.replace("c.bump(1)", "i64 m = c.pick(1) + c.pick(2, 3)"), []),
                 # `X self` and `X* self` override `Self self` and `*self`.
                 ('trait Fallback { i64 show(Self self) { return self.fallback(); }\n'
                  ' i64 peek(*self) { return self.fallback(); } }\n'
                  'impl Fallback for Counter { i64 show(Counter self) { return 1; }\n'
                  ' i64 peek(Counter* self) { return 2; } }\n'
                  + valid.replace("c.bump(1)", "i64 m = c.show() + c.peek()"), []),
                 # The impl's type, written out or as a trait argument, matches it too.
                 ('trait Join { i64 join(&self, Counter other) { return self.fallback(); } }\n'
                  'impl Join for Counter { i64 join(&self, Counter other) { return 1; } }\n'
                  'trait Meet<T> { i64 meet(&self, T other) { return self.fallback(); } }\n'
                  'impl Meet<Counter> for Counter { i64 meet(&self, Counter other) { return 2; } }\n'
                  + valid.replace("c.bump(1)", "i64 m = c.join(*c) + c.meet(*c)"), []),
                 # Trait arguments apply before the impl's type reads as `Self`.
                 ('trait Reach<T> { i64 reach(&self, T other) { return self.fallback(); } }\n'
                  'impl Reach<Counter*> for Counter { i64 reach(&self, Counter* other) { return 3; } }\n'
                  'struct T { i64 n; }\n'
                  'trait Hold<T> { i64 hold(&self, T x) { return self.fallback(); } }\n'
                  'impl Hold<i64> for T { i64 hold(&self, i64 x) { return x; } }\n'
                  + valid.replace("c.bump(1)", "i64 m = c.reach(c)"), []),
                 # A parameter named like the type parameter stays a value.
                 ('trait Same<T> { i64 same(&self, i64 T) { return T; } }\n'
                  'impl Same<i32> for Counter { }\n'
                  + valid.replace("c.bump(1)", "i64 m = c.same(4)"), []),
                 # An impl overload replaces only the default with its parameter types.
                 ('trait Both<T> { T both(&self, T x) { return x; }\n'
                  ' i64 both(&self, str s) { return 9; } }\n'
                  'impl Both<i64> for Counter { i64 both(&self, i64 x) { return x + 1; } }\n'
                  + valid.replace("c.bump(1)", 'i64 m = c.both(1) + c.both("s")'), []),
                 # A struct stored inside itself has no finite size.
                 ('struct Loop { i64 n; Loop inner; }\n' + valid,
                  ["struct 'Loop' contains itself by value; use a pointer"]),
                 # Pointers end the search, and a type parameter is not the
                 # global type it shadows.
                 ('struct Holder<T> { T* data; }\n'
                  'struct Outer<T> { Holder<Holder<T>> value; }\n'
                  'struct T { Wrap<i64> value; }\nstruct Wrap<T> { T value; }\n'
                  'struct Ref<T> { Wrap<T*> field; }\n' + valid, []),
                 # Defaults come from the cfg-active trait of that name.
                 ('#[cfg(os.windows)]\ntrait Reset { void other(*self) { } }\n'
                  '#[cfg(os.linux)]\ntrait Reset { void reset(*self) { } }\n'
                  'impl Reset for Counter { }\n'
                  + valid.replace("c.bump(1)", "c.reset()"), []),
                 (valid.replace("return c.n;", "return;"),
                  ["return type mismatch: expected i32, found void"]),
                 (valid, [])]
        for version, (text, messages) in enumerate(cases, 1):
            if version == 1:
                self.session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": version, "text": text}})
            else:
                self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                    "contentChanges": [{"text": text}]})
            with self.subTest(version=version):
                published = self.session.published(uri, version)
                self.assertEqual(published["version"], version)
                errors = [item["message"] for item in published["diagnostics"] if item["severity"] == 1]
                self.assertEqual(errors, messages)

    def test_lambda_diagnostics_use_unsaved_imported_methods_and_invalidate_dependencies(self):
        disk = 'struct Gauge { i32 value; }\nimpl Gauge { i32 read(&self) { return self.value; } }\n'
        helper_path = self.root / "gauge.ag"
        helper_path.write_text(disk)
        helper_uri = helper_path.as_uri()
        text = ('import gauge;\ni64 main() {\n Gauge gauge;\n'
                ' let read = (&Gauge item) => item.read();\n return read(&gauge);\n}\n')
        uri = (self.root / "imported-lambda.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}}}})
        session.send("initialized", {})
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        overlay = "// Unsaved method signature and location.\n" + disk.replace("i32 read", "i64 read")
        broken = overlay.replace("return self.value;", (
            'i64(i32) compute = (i32 value) => value + missing_method;\n'
            ' return compute(self.value);')) + 'i32 broken() { return missing_imported; }\n'
        removed = broken.replace("i64 read", "i64 renamed")
        previous = None
        for version, helper in enumerate((disk, overlay, broken, removed, disk)):
            if version == 1:
                session.send("textDocument/didOpen", {"textDocument": {
                    "uri": helper_uri, "languageId": "silver", "version": version, "text": helper}})
            elif version in (2, 3):
                session.send("textDocument/didChange", {"textDocument": {"uri": helper_uri, "version": version},
                    "contentChanges": [{"text": helper}]})
            elif version == 4:
                session.send("textDocument/didClose", {"textDocument": {"uri": helper_uri}})
            report = session.result("textDocument/diagnostic", {**document,
                **({"previousResultId": previous} if previous is not None else {})})
            with self.subTest(version=version):
                # Equal findings keep their result id.
                is_changed = version in (0, 3, 4)
                self.assertEqual(report["kind"], "full" if is_changed else "unchanged")
                self.assertEqual(report["resultId"] != previous, is_changed)
                parameter = self.at(uri, text, "item.read")
                expected_parameter = {"uri": uri, "range": location(text, "item")}
                self.assertEqual(session.result("textDocument/definition", parameter), expected_parameter)
                method = self.at(uri, text, "read();")
                expected_method = None if version == 3 else {"uri": helper_uri, "range": location(helper, "read")}
                self.assertEqual(session.result("textDocument/definition", method), expected_method)
                if version != 3:
                    return_type = "i32" if version in (0, 4) else "i64"
                    self.assertIn(return_type + " read", session.result("textDocument/hover", method)["contents"]["value"])
                self.assertEqual(session.result("textDocument/diagnostic", {**document,
                    "previousResultId": report["resultId"]}), {"kind": "unchanged", "resultId": report["resultId"]})
                self.assertEqual(session.result("textDocument/definition", parameter), expected_parameter)
                self.assertEqual(session.result("textDocument/definition", method), expected_method)
                imported = session.result("textDocument/diagnostic", {"textDocument": {"uri": helper_uri}})
                tokens = ("missing_method", "missing_imported") if version in (2, 3) else ()
                self.assertCountEqual([item for item in imported["items"] if item["severity"] == 1], [{
                    "range": location(helper, token), "severity": 1, "source": "silver",
                    "message": f"unknown identifier '{token}'"} for token in tokens])
                expected = [] if version != 3 else [
                    {"range": location(text, "item.read()"), "severity": 1,
                     "source": "silver", "message": "unknown method 'read' on type Gauge"}]
                self.assertEqual([item for item in report.get("items", []) if item["severity"] == 1], expected)
            previous = report["resultId"]

    def test_unopened_files_imports_and_unsaved_overlay(self):
        text = "import helper;\ni32 main() { return answer(42); }\n"
        uri = self.open(text)
        helper = (self.root / "helper.ag").as_uri()
        params = self.at(uri, text, "answer")
        definition = self.session.result("textDocument/definition", params)
        self.assertEqual(definition["uri"], helper)
        refs = self.session.result("textDocument/references", {**params, "context": {"includeDeclaration": True}})
        self.assertEqual({item["uri"] for item in refs}, {uri, helper, (self.root / "other.ag").as_uri()})
        edit = self.session.result("textDocument/rename", {**params, "newName": "compute"})
        self.assertEqual(set(edit["changes"]), {item["uri"] for item in refs})
        symbols = self.session.result("workspace/symbol", {"query": "ANS"})
        self.assertEqual([(item["name"], item["location"]["uri"]) for item in symbols], [("answer", helper)])
        changed = "// shifted\n// shifted again\n/// Unsaved answer.\ni32 answer(i32 value) { return value + 1; }\n"
        self.open(changed, "helper.ag")
        definition = self.session.result("textDocument/definition", params)
        self.assertEqual(definition["range"]["start"]["line"], 3)
        self.assertIn("Unsaved answer.", self.session.result("textDocument/hover", params)["contents"]["value"])
        self.session.send("textDocument/didClose", {"textDocument": {"uri": helper}})
        definition = self.session.result("textDocument/definition", params)
        self.assertEqual(definition["range"]["start"]["line"], 1)
        self.assertEqual(self.session.diagnostics[helper]["diagnostics"], [])

    def test_utf16_incremental_changes_are_atomic_and_versioned(self):
        text = 'i32 main() { str label = "😀é"; i32 count = 1; return count; }\r\n'
        uri = self.open(text)
        split_surrogate = location(text, "😀")["start"]
        split_surrogate = {**split_surrogate, "character": split_surrogate["character"] + 1}
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [
            {"range": {"start": split_surrogate, "end": split_surrogate}, "text": "x"},
        ]})
        original = self.at(uri, text, "count", text.index("return"))
        self.assertEqual(self.session.result("textDocument/definition", original)["range"], location(text, "count"))
        self.assertEqual(self.session.published(uri, 1)["version"], 1)
        changes = [{"range": location(text, "😀"), "text": "λ"}]
        updated = text.replace("😀", "λ")
        changes.append({"range": location(updated, "1"), "text": "22"})
        updated = updated.replace("= 1", "= 22")
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": changes})
        params = self.at(uri, updated, "count", updated.index("return"))
        self.assertEqual(self.session.result("textDocument/definition", params)["range"], location(updated, "count"))
        self.assertEqual(self.session.published(uri, 2)["version"], 2)
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 1}, "contentChanges": [{"text": ""}]})
        self.assertIsNotNone(self.session.result("textDocument/hover", params))
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 3}, "contentChanges": [
            {"text": "i32 broken;"}, {"range": {"start": {"line": 9, "character": 0}, "end": {"line": 0, "character": 0}}, "text": ""},
        ]})
        self.assertIsNotNone(self.session.result("textDocument/hover", params))
        self.assertEqual(self.session.published(uri, 2)["version"], 2)
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 3}, "contentChanges": [{"text": ""}]})
        self.assertEqual(self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}}), [])

    def test_signature_parameter_labels_negotiate_exact_utf16_offsets(self):
        # The comment puts a surrogate pair before the second label.
        text = ('struct Point { i32 x; }\n'
                'impl Point { i32 plus(&self, i32 amount) { return self.x + amount; } '
                'i32 read(&self) { return self.x; } }\n'
                'i32 add(i32 left, i32 right) { return left + right; }\n'
                'T choose<T>(T left, T right) { return left; }\n'
                'struct Box<T> { T value; }\n'
                'i32 unbox(Box<i32> value, i32 fallback) { return fallback; }\n'
                'i32 apply(i32(i32, i32) operation, i32 value) { return value; }\n'
                'i32 tagged(str value /* 😀 */, i32 tail) { return tail; }\n'
                'i32 empty() { return 0; }\n'
                'i32 main() { Point point; Box<i32> boxed; '
                'add(add(1, 2), point.plus(3)); choose<i32>(4, 5); '
                'unbox(boxed, 6); apply(add, 7); tagged("", 8); '
                'point.read(); add(((1 + 2)), 3); return empty(); }\n')
        uri = (self.root / 'signature-labels.ag').as_uri()
        cases = [
            ('point.plus(3)', 'add', ['i32 left', 'i32 right'], 1),
            ('2), point', 'add', ['i32 left', 'i32 right'], 1),
            ('3));', 'plus', ['i32 amount'], 0),
            ('5);', 'choose', ['T left', 'T right'], 1),
            ('6);', 'unbox', ['Box<i32> value', 'i32 fallback'], 1),
            ('7);', 'apply', ['i32(i32, i32) operation', 'i32 value'], 1),
            ('8);', 'tagged', ['str value', 'i32 tail'], 1),
            ('1 + 2', 'add', ['i32 left', 'i32 right'], 0),
            ('point.read()', 'read', [], 0),
            ('empty();', 'empty', [], 0),
        ]
        for support in (True, False, ..., 'true', 1, {}):
            with self.subTest(label_offset_support=support):
                session = Session(self.binary, self.root)
                self.addCleanup(session.close)
                information = {'documentationFormat': ['markdown']}
                if support is not ...:
                    information['parameterInformation'] = {'labelOffsetSupport': support}
                session.result('initialize', {'processId': None, 'rootUri': self.root.as_uri(), 'capabilities': {
                    'textDocument': {'signatureHelp': {'signatureInformation': information}}}})
                session.send('initialized', {})
                session.send('textDocument/didOpen', {'textDocument': {
                    'uri': uri, 'languageId': 'silver', 'version': 1, 'text': text}})
                for marker, name, expected, active in cases:
                    with self.subTest(call=name, marker=marker):
                        offset = text.index(marker, text.index('i32 main()'))
                        if not expected:
                            offset += len(marker.split('(')[0]) + 1
                        result = session.result('textDocument/signatureHelp', {
                            'textDocument': {'uri': uri}, 'position': position(text, offset)})
                        signature = result['signatures'][0]
                        label = signature['label']
                        self.assertIn(name + ('<T>' if name == 'choose' else '') + '(', label)
                        self.assertEqual(signature['documentation']['kind'], 'markdown')
                        self.assertEqual(result['activeParameter'], active)
                        labels = [item['label'] for item in signature['parameters']]
                        if support is True:
                            ranges = []
                            for parameter in expected:
                                start = label.index(parameter)
                                end = start + len(parameter)
                                ranges.append([len(label[:start].encode('utf-16-le')) // 2,
                                               len(label[:end].encode('utf-16-le')) // 2])
                            self.assertEqual(labels, ranges)
                            encoded = label.encode('utf-16-le')
                            self.assertEqual([encoded[start * 2:end * 2].decode('utf-16-le')
                                              for start, end in labels], expected)
                            if name == 'tagged':
                                self.assertIn('😀', label)
                                self.assertNotEqual(labels[1][0], label.index('i32 tail'))
                        else:
                            for parameter_label in labels:
                                self.assertIn(parameter_label, label)
                            self.assertEqual(labels, expected)


    def test_call_hints_ignore_comments_between_callee_and_arguments(self):
        calls = ['named /*comment*/ (1)', 'named/*comment*/(1)',
                 'named<i32>/*comment*/(1)', 'named/*comment*/<i32>(1)',
                 'named/*before*/<i32>/*after*/(1)', 'named // line comment\n (1)']
        for index, call in enumerate(calls):
            with self.subTest(call=call):
                text = ('T named<T>(T value) { return value; }\n'
                        'i32 main() { return ' + call + '; }\n')
                uri = self.open(text, f'comment-call-{index}.ag')
                document = {'textDocument': {'uri': uri}}
                argument = text.index('1)')
                result = self.session.result('textDocument/signatureHelp', {
                    **document, 'position': position(text, argument + 1)})
                self.assertIsNotNone(result)
                self.assertEqual(result['signatures'][0]['label'], 'T named<T>(T value)')
                self.assertEqual(result['activeParameter'], 0)
                self.assertEqual(self.session.result('textDocument/inlayHint', {
                    **document, 'range': {'start': position(text, 0), 'end': position(text, len(text))}}),
                    [{'position': position(text, argument), 'kind': 2,
                      'paddingRight': True, 'label': 'value:'}])

    def test_completion_signature_and_structural_features(self):
        text = ("/* first line\n second line */\nstruct Point { i32 x; }\n"
                "impl Point { i32 plus(&self, i32 amount) { return self.x + amount; } }\n"
                "i32 add(i32 left, i32 right) { return left + right; }\n"
                "i32 main() {\n Point point;\n let inferred = 4;\n return add(add(1, 2), point.plus(3));\n}\n")
        uri = self.open(text)
        member = text.index("plus(3)")
        completion = self.session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(text, member)})
        self.assertEqual({item["label"] for item in completion["items"]}, {"x", "plus"})
        outer = text.index("point.plus(3)")
        signature = self.session.result("textDocument/signatureHelp", {"textDocument": {"uri": uri}, "position": position(text, outer)})
        self.assertIn("add", signature["signatures"][0]["label"])
        self.assertEqual(signature["activeParameter"], 1)
        method = text.index("3));")
        signature = self.session.result("textDocument/signatureHelp", {"textDocument": {"uri": uri}, "position": position(text, method)})
        self.assertEqual([item["label"] for item in signature["signatures"][0]["parameters"]], ["i32 amount"])
        self.assertEqual(signature["activeParameter"], 0)
        tokens = self.session.result("textDocument/semanticTokens/full", {"textDocument": {"uri": uri}})["data"]
        self.assertEqual(len(tokens) % 5, 0)
        self.assertEqual(tokens[:10], [0, 0, 13, 13, 0, 1, 0, 15, 13, 0])
        folds = self.session.result("textDocument/foldingRange", {"textDocument": {"uri": uri}})
        self.assertIn({"startLine": 0, "startCharacter": 0, "endLine": 1, "endCharacter": 15, "kind": "comment"}, folds)
        selected = self.session.result("textDocument/selectionRange", {"textDocument": {"uri": uri}, "positions": [position(text, member)]})
        self.assertEqual(selected[0]["range"], location(text, "plus", member))
        self.assertIn("parent", selected[0])
        hints = self.session.result("textDocument/inlayHint", {"textDocument": {"uri": uri}, "range": {"start": position(text, 0), "end": position(text, len(text))}})
        self.assertTrue(any(item["position"] == location(text, "inferred")["end"] and item["label"].startswith(": i") for item in hints), hints)
        self.assertTrue(any(item["label"] == "amount:" and item["position"] == position(text, method) for item in hints), hints)
        outline = self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        point = next(item for item in outline if item["name"] == "Point")
        self.assertEqual(point["children"][0]["name"], "x")
        self.assertLess(point["range"]["start"]["character"], point["selectionRange"]["start"]["character"])

    def test_trait_document_symbols_nest_trait_method_without_duplicating_impl(self):
        text = ("trait Read { i32 read(&self); }\n"
                "struct Meter { i32 value; }\n"
                "impl Read for Meter { i32 read(&self) { return self.value; } }\n")
        uri = self.open(text, "trait-outline.ag")
        document = {"textDocument": {"uri": uri}}
        outline = self.session.result("textDocument/documentSymbol", document)
        read_trait = next(item for item in outline if item["name"] == "Read")
        meter = next(item for item in outline if item["name"] == "Meter")
        trait_methods = [item for item in read_trait["children"] if item["name"] == "Read.read"]
        fields = [item for item in meter["children"] if item["name"] == "value"]
        self.assertEqual(len(trait_methods), 1)
        self.assertFalse(any(item["name"] == "Read.read" for item in outline))
        self.assertEqual(trait_methods[0]["selectionRange"], location(text, "read"))
        self.assertEqual(len(fields), 1)
        self.assertFalse(any(item["name"] == "value" for item in outline))
        self.assertEqual(fields[0]["selectionRange"], location(text, "value"))
        impl_read = [item for item in outline if item["name"] == "Meter.read"]
        self.assertEqual(len(impl_read), 1)
        self.assertFalse(any(item["name"] == "Meter.read" for item in meter["children"]))
        self.assertEqual(impl_read[0]["selectionRange"], location(text, "read", text.index("impl Read")))
        self.assertEqual([item["name"] for item in outline], ["Read", "Meter", "Meter.read"])

        flat = Session(self.binary, self.root)
        self.addCleanup(flat.close)
        flat.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
        flat.send("initialized", {})
        flat.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        flat_symbols = flat.result("textDocument/documentSymbol", document)
        read_symbols = [item for item in flat_symbols if item["name"] == "read"]
        self.assertEqual([(item["containerName"], item["location"]["range"]) for item in read_symbols], [
            ("Read", location(text, "read")),
            ("Meter", location(text, "read", text.index("impl Read"))),
        ])

    def test_lint_does_not_treat_generic_type_arguments_as_parameters(self):
        text = ("struct Marker {}\n"
                "struct Pair<T, U> { T first; U second; }\n"
                "i32 inspect(Pair<Marker, i32>* pair, i32 unused_named) { return pair.second; }\n")
        uri = self.open(text, "generic-parameter-lint.ag")
        diagnostics = self.session.published(uri, 1)["diagnostics"]
        self.assertFalse(any(item["message"].startswith("unused parameter 'Marker'") for item in diagnostics), diagnostics)
        unused = [item for item in diagnostics if item["message"] ==
                  "unused parameter 'unused_named' (help: prefix with _ to ignore: '_unused_named')"]
        self.assertEqual(len(unused), 1, diagnostics)
        self.assertEqual(unused[0]["range"], location(text, "unused_named"))
        self.assertEqual(unused[0]["severity"], 2)

    def test_parameter_hints_distinguish_names_from_expressions(self):
        text = ('i32 named(i32 value) { return value; }\n'
                'i32 borrowed(&i32 value) { return *value; }\n'
                'i32 mutable(&mut i32 value) { return *value; }\n'
                'i32 main() {\n i32 value = 2;\n'
                ' named(value); named(value + 1); named(value * 2);\n'
                ' named((value)); named(((value + 1)));\n'
                ' borrowed(&value); borrowed(&(value)); mutable(&mut value);\n'
                ' named(move value); named(/*😀*/ value /*same*/);\n'
                ' named(1); named(named(2)); return 0;\n}\n')
        uri = self.open(text)
        document = {"textDocument": {"uri": uri}}
        hints = self.session.result("textDocument/inlayHint", {**document, "range": {
            "start": position(text, 0), "end": position(text, len(text))}})
        expected = [text.index('value + 1'), text.index('value * 2'),
                    text.index('((value + 1))'), text.index('1);', text.index(' named(1)')),
                    text.index('named(2)'), text.index('2));')]
        self.assertEqual(hints, [{"position": position(text, at), "kind": 2,
                                 "paddingRight": True, "label": "value:"} for at in expected])
        begin = text.index('value + 1')
        end = begin + len('value + 1')
        self.assertEqual(self.session.result("textDocument/inlayHint", {**document, "range": {
            "start": position(text, begin), "end": position(text, end)}}), [hints[0]])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": text.replace('value + 1', 'value')}]})
        updated = text.replace('value + 1', 'value')
        after = self.session.result("textDocument/inlayHint", {**document, "range": {
            "start": position(updated, 0), "end": position(updated, len(updated))}})
        self.assertEqual([item["position"] for item in after],
                         [position(updated, updated.index(word)) for word in ['value * 2', '1);', 'named(2)', '2));']])

    def test_parameter_hints_skip_calls_that_do_not_parse(self):
        declarations = ('i32 f(i32 a, i32 b) { return a + b; }\n'
                        'i32 g(i32 x) { return x; }\n')
        for index, expression in enumerate(('f([1), g(2)', 'f({1], g(2)', 'f([1), 9')):
            with self.subTest(expression=expression):
                text = declarations + 'i32 main() { ' + expression + '; return g(3); }\n'
                uri = self.open(text, f'malformed-call-{index}.ag')
                hints = self.session.result('textDocument/inlayHint', {
                    'textDocument': {'uri': uri}, 'range': {
                        'start': position(text, 0), 'end': position(text, len(text))}})
                self.assertEqual(hints, [{'position': position(text, text.index('3)')),
                                         'kind': 2, 'paddingRight': True, 'label': 'x:'}])

    def test_folding_honors_line_only_clients_and_range_limits(self):
        text = ('i32 main() {\n if (true) {\n  return 1;\n }\n return 0;\n}\n'
                '/* comment\n body\n */ i32 after() { return 2; }\n'
                'i32 short_block() {\n return 3; }\n')
        uri = self.open(text)
        full = self.session.result("textDocument/foldingRange", {"textDocument": {"uri": uri}})
        self.assertIn({"startLine": 0, "startCharacter": 11, "endLine": 5, "endCharacter": 1}, full)
        self.assertIn({"startLine": 6, "startCharacter": 0, "endLine": 8, "endCharacter": 3, "kind": "comment"}, full)
        for line_only, limit in ((True, None), (True, 1), (True, 0), (False, 1), (False, -1)):
            with self.subTest(line_only=line_only, limit=limit):
                session = Session(self.binary, self.root)
                self.addCleanup(session.close)
                options = {"lineFoldingOnly": line_only}
                if limit is not None:
                    options["rangeLimit"] = limit
                session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
                    "textDocument": {"foldingRange": options}}})
                session.send("initialized", {})
                session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": 1, "text": text}})
                folds = session.result("textDocument/foldingRange", {"textDocument": {"uri": uri}})
                if limit is not None and limit >= 0:
                    self.assertEqual(len(folds), limit)
                if line_only and (limit is None or limit > 0):
                    self.assertEqual(folds[0], {"startLine": 0, "endLine": 4})
                    self.assertTrue(all("startCharacter" not in fold and "endCharacter" not in fold for fold in folds))
                if line_only and limit is None:
                    self.assertIn({"startLine": 1, "endLine": 2}, folds)
                    self.assertIn({"startLine": 6, "endLine": 7, "kind": "comment"}, folds)
                    self.assertTrue(all(fold["startLine"] < fold["endLine"] for fold in folds))
                    self.assertFalse(any(fold["startLine"] == 9 for fold in folds))
                if not line_only:
                    self.assertEqual(folds, full if limit == -1 else full[:limit])

    def test_selection_ranges_validate_the_entire_utf16_position_batch(self):
        text = 'i32 main() {\n /* 😀 */ return 7;\n}\n'
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}}
        valid = position(text, text.index("7"))
        selections = self.session.result("textDocument/selectionRange", {**params, "positions": [valid, valid]})
        self.assertEqual(len(selections), 2)
        self.assertEqual(selections[0], selections[1])
        self.assertEqual(selections[0]["range"], location(text, "7"))
        for invalid in (None, {}, [valid, {"line": 1, "character": 5}],
                        [valid, {"line": 100, "character": 0}],
                        [valid, {"line": -1, "character": 0}], [valid, {"line": 0}]):
            with self.subTest(positions=invalid):
                response = self.session.request("textDocument/selectionRange", {**params, "positions": invalid})
                self.assertEqual(response.get("error", {}).get("code"), -32602, response)
        self.assertEqual(self.session.result("textDocument/selectionRange", {**params, "positions": []}), [])
        self.assertEqual(self.session.result("textDocument/selectionRange", {**params, "positions": [valid]}), selections[:1])

    def test_import_path_completion_uses_module_paths_and_replaces_the_full_segment(self):
        (self.root / "nested").mkdir()
        (self.root / "nested" / "model.ag").write_text("i32 nested_value() { return 1; }\n")
        repo = Path(__file__).resolve().parent.parent
        env = os.environ.copy()
        env["SILVER_SYSROOT"] = str(repo)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
        session.send("initialized", {})

        text = "// 😀 header\r\nimport helSuffix;\r\n"
        uri = (self.root / "paths.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        items = session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("helSuffix") + 3)})["items"]
        self.assertIn("helper", {item["label"] for item in items}, items)
        helper = next(item for item in items if item["label"] == "helper")
        self.assertEqual(helper["textEdit"], {"range": location(text, "helSuffix"), "newText": "helper"})
        self.assertTrue(all(item["kind"] == 9 for item in items))
        self.assertNotIn("answer", {item["label"] for item in items})

        nested = "import nested.mo;\n"
        nested_uri = (self.root / "nested-path.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": nested_uri, "languageId": "silver", "version": 1, "text": nested}})
        nested_items = session.result("textDocument/completion", {"textDocument": {"uri": nested_uri},
            "position": position(nested, len(nested) - 2)})["items"]
        self.assertIn("model", {item["label"] for item in nested_items}, nested_items)
        model = next(item for item in nested_items if item["label"] == "model")
        self.assertEqual(model["textEdit"]["newText"], "model")
        self.assertEqual(model["textEdit"]["range"], location(nested, "mo"))
        self.assertTrue(all(item["kind"] == 9 for item in nested_items))

        stdlib = "import std.opt;\n"
        stdlib_uri = (self.root / "stdlib-path.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": stdlib_uri, "languageId": "silver", "version": 1, "text": stdlib}})
        std_items = session.result("textDocument/completion", {"textDocument": {"uri": stdlib_uri},
            "position": position(stdlib, len(stdlib) - 2)})["items"]
        self.assertIn("optional", {item["label"] for item in std_items}, std_items)
        optional = next(item for item in std_items if item["label"] == "optional")
        self.assertEqual(optional["textEdit"]["newText"], "optional")
        self.assertEqual(optional["textEdit"]["range"], location(stdlib, "opt"))
        self.assertTrue(all(item["kind"] == 9 for item in std_items))

        for index, fragment in enumerate(("", "std.", "std.str")):
            current = "import " + fragment
            current_uri = (self.root / f"unfinished-path-{index}.ag").as_uri()
            session.send("textDocument/didOpen", {"textDocument": {
                "uri": current_uri, "languageId": "silver", "version": 1, "text": current}})
            choices = session.result("textDocument/completion", {"textDocument": {"uri": current_uri},
                "position": position(current, len(current))})["items"]
            expected = "helper" if index == 0 else "string"
            self.assertIn(expected, {item["label"] for item in choices}, choices)
            self.assertTrue(all(item["kind"] == 9 for item in choices))

        overlay_uri = (self.root / "nested" / "only_overlay.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": overlay_uri, "languageId": "silver", "version": 1,
            "text": "i32 overlay_value() { return 1; }\n"}})
        current = "import nested.only_;"
        current_uri = (self.root / "overlay-path.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": current_uri, "languageId": "silver", "version": 1, "text": current}})
        params = {"textDocument": {"uri": current_uri}, "position": position(current, current.index(";"))}
        choices = session.result("textDocument/completion", params)["items"]
        self.assertIn("only_overlay", {item["label"] for item in choices})
        session.send("textDocument/didClose", {"textDocument": {"uri": overlay_uri}})
        self.assertNotIn("only_overlay", {item["label"] for item in session.result("textDocument/completion", params)["items"]})

    def test_import_completion_uses_absolute_compiler_search_roots(self):
        std = self.root / "std"
        std.mkdir()
        (std / "io.ag").write_text("")
        (std / "custom.ag").write_text("i32 custom_answer() { return 1; }\n")
        with tempfile.TemporaryDirectory(prefix="silver-source-outside-cwd-") as outside:
            session = Session(self.binary, self.root)
            self.addCleanup(session.close)
            session.result("initialize", {"processId": None, "workspaceFolders": [], "capabilities": {}})
            session.send("initialized", {})
            text = "import std.cus;"
            uri = (Path(outside) / "main.ag").as_uri()
            session.send("textDocument/didOpen", {"textDocument": {
                "uri": uri, "languageId": "silver", "version": 1, "text": text}})
            items = session.result("textDocument/completion", {"textDocument": {"uri": uri},
                "position": position(text, text.index(";"))})["items"]
            item = next(item for item in items if item["label"] == "custom")
            self.assertEqual(apply_edits(text, [item["textEdit"]]), "import std.custom;")

    def test_selective_import_completion_offers_only_unselected_public_exports(self):
        module = ("i32 answer(i32 value) { return value; }\n"
                  "i32 extra() { return 2; }\n"
                  "private i32 hidden() { return 3; }\n")
        (self.root / "exports.ag").write_text(module)
        text = "import exports { answer as calculate, ex };\n"
        uri = self.open(text)
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("ex };") + 2)})["items"]
        self.assertIn("extra", {item["label"] for item in items}, items)
        candidate = next(item for item in items if item["label"] == "extra")
        self.assertEqual(candidate["textEdit"], {
            "range": location(text, "ex", text.index("ex };")), "newText": "extra"})
        self.assertNotIn("answer", {item["label"] for item in items})
        self.assertNotIn("calculate", {item["label"] for item in items})
        self.assertNotIn("hidden", {item["label"] for item in items})
        self.assertEqual(candidate["insertTextFormat"], 1)
        self.assertNotIn("${", candidate["textEdit"]["newText"])

        later = "import exports { ex, extra as taken };\n"
        later_uri = self.open(later, "later-selection.ag")
        later_items = self.session.result("textDocument/completion", {"textDocument": {"uri": later_uri},
            "position": position(later, later.index("ex,") + 2)})["items"]
        self.assertNotIn("extra", {item["label"] for item in later_items})

        for index, occupied in enumerate(("answer as extra, ex", "ex, answer as extra")):
            alias_collision = "import exports { " + occupied + " };\n"
            collision_uri = self.open(alias_collision, f"selection-alias-collision-{index}.ag")
            offset = alias_collision.index("ex };") + 2 if index == 0 else alias_collision.index("ex,") + 2
            collision_items = self.session.result("textDocument/completion", {
                "textDocument": {"uri": collision_uri}, "position": position(alias_collision, offset)})["items"]
            self.assertNotIn("extra", {item["label"] for item in collision_items})

        alias_text = "import exports { answer as cal };\n"
        alias_uri = self.open(alias_text, "alias-import.ag")
        aliases = self.session.result("textDocument/completion", {"textDocument": {"uri": alias_uri},
            "position": position(alias_text, len(alias_text) - 3)})["items"]
        self.assertEqual(aliases, [])

        incomplete_as = "import exports { answer a };\n"
        incomplete_uri = self.open(incomplete_as, "incomplete-as.ag")
        as_items = self.session.result("textDocument/completion", {"textDocument": {"uri": incomplete_uri},
            "position": position(incomplete_as, incomplete_as.index("a };") + 1)})["items"]
        self.assertIn("as", {item["label"] for item in as_items}, as_items)
        as_item = next(item for item in as_items if item["label"] == "as")
        self.assertEqual(as_item["kind"], 14)
        self.assertEqual(as_item["insertTextFormat"], 1)
        no_alias = "import exports { answer as };\n"
        no_alias_uri = self.open(no_alias, "no-alias-completion.ag")
        aliases = self.session.result("textDocument/completion", {"textDocument": {"uri": no_alias_uri},
            "position": position(no_alias, no_alias.index("as };") + len("as "))})["items"]
        self.assertEqual(aliases, [])

        selected_text = "import exports { answer };\ni32 main() { return ans; }\n"
        selected_uri = self.open(selected_text, "selected-import.ag")
        selected = self.session.result("textDocument/completion", {"textDocument": {"uri": selected_uri},
            "position": position(selected_text, selected_text.index("ans;") + 3)})["items"]
        self.assertIn("answer", {item["label"] for item in selected}, selected)
        answer = next(item for item in selected if item["label"] == "answer")
        self.assertFalse(answer.get("additionalTextEdits"))

    def test_import_completion_context_survives_repeated_snapshot_changes(self):
        source = "i32 first() { return 1; }\ni32 second() { return 2; }\n"
        source_uri = self.open(source, "repeat_exports.ag")
        for version in range(1, 33):
            text = f"import repeat_exports {{ first as item_{version}, se }};\n"
            uri = self.open(text, "repeat-import.ag", version=version)
            items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
                "position": position(text, text.index("se };") + 2)})["items"]
            self.assertEqual([item["label"] for item in items], ["second"])
            self.assertEqual(items[0]["textEdit"]["newText"], "second")
            self.assertEqual(self.session.result("textDocument/definition", self.at(uri, text, "first")),
                             {"uri": source_uri, "range": location(source, "first")})

    def test_keyword_and_type_completions_have_plain_text_kinds_and_respect_context(self):
        text = "i32 main() { return ca; }\n"
        uri = self.open(text)
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("ca;") + 2)})["items"]
        self.assertIn("cast", {item["label"] for item in items}, items)
        cast = next(item for item in items if item["label"] == "cast")
        self.assertEqual(cast["kind"], 14)
        self.assertEqual(cast["insertTextFormat"], 1)
        type_text = "i32 main() {  return 0; }\n"
        type_uri = self.open(type_text, "type-keywords.ag")
        types = self.session.result("textDocument/completion", {"textDocument": {"uri": type_uri},
            "position": position(type_text, type_text.index("{ ") + 2)})["items"]
        by_label = {item["label"]: item for item in types}
        for name in ("c32", "c64", "c80", "Vec", "Optional"):
            self.assertIn(name, by_label)
            self.assertEqual(by_label[name]["kind"], 7)
            self.assertEqual(by_label[name]["insertTextFormat"], 1)

        for index, source in enumerate(("i32 main() { // ca\n return 0; }",
                                        'i32 main() { str value = "ca"; return 0; }',
                                        "struct Point { i32 field; } i32 main(Point p) { return p.ca; }",
                                        "import ca;")):
            with self.subTest(source=source):
                context_uri = self.open(source, f"keyword-context-{index}.ag")
                offset = source.index("ca") + (1 if index == 0 else 2)
                context = self.session.result("textDocument/completion", {"textDocument": {"uri": context_uri},
                    "position": position(source, offset)})["items"]
                self.assertEqual(context, [])

        snippets = Session(self.binary, self.root)
        self.addCleanup(snippets.close)
        snippets.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"completion": {"completionItem": {"snippetSupport": True}}}}})
        snippets.send("initialized", {})
        snippet_uri = (self.root / "snippet-keywords.ag").as_uri()
        snippets.send("textDocument/didOpen", {"textDocument": {
            "uri": snippet_uri, "languageId": "silver", "version": 1, "text": text}})
        snippet_items = snippets.result("textDocument/completion", {"textDocument": {"uri": snippet_uri},
            "position": position(text, text.index("ca;") + 2)})["items"]
        self.assertIn("cast", {item["label"] for item in snippet_items}, snippet_items)
        self.assertEqual(next(item for item in snippet_items if item["label"] == "cast")["insertTextFormat"], 1)
        type_uri = (self.root / "snippet-types.ag").as_uri()
        snippets.send("textDocument/didOpen", {"textDocument": {
            "uri": type_uri, "languageId": "silver", "version": 1, "text": type_text}})
        snippet_types = snippets.result("textDocument/completion", {"textDocument": {"uri": type_uri},
            "position": position(type_text, type_text.index("{ ") + 2)})["items"]
        for name in ("c32", "c64", "c80", "Vec", "Optional"):
            self.assertIn(name, {item["label"] for item in snippet_types}, snippet_types)
            self.assertEqual(next(item for item in snippet_types if item["label"] == name)["insertTextFormat"], 1)

    def test_auto_import_completion_applies_primary_and_import_edits_and_resolves(self):
        (self.root / "provider.ag").write_text("i32 answer() { return 42; }\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": (self.root / "provider.ag").as_uri(), "type": 1}]})
        variants = [
            ("i32 main() { return ans(); }\n", "\n"),
            ("// header\n\ni32 main() { return ans(); }\n", "\n"),
            ("// header\r\ni32 main() { return ans(); }\r\n", "\r\n"),
        ]
        for index, (text, newline) in enumerate(variants):
            with self.subTest(index=index):
                uri = self.open(text, f"auto-import-{index}.ag")
                items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
                    "position": position(text, text.index("ans()") + 3)})["items"]
                self.assertIn("answer", {item["label"] for item in items}, items)
                answer = next(item for item in items if item["label"] == "answer" and item["data"].get("module") == "provider")
                self.assertEqual(answer["kind"], 3)
                self.assertEqual(answer["textEdit"]["range"], location(text, "ans"))
                self.assertTrue(answer["additionalTextEdits"])
                updated = apply_edits(text, [answer["textEdit"], *answer["additionalTextEdits"]])
                self.assertTrue(updated.startswith("import provider;" + newline), updated)
                self.assertIn("return answer()", updated)
                self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
                    "contentChanges": [{"text": updated}]})
                self.session.send("textDocument/didClose", {"textDocument": {"uri": uri}})
                self.session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": 3, "text": updated}})
                self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
                self.assertEqual(self.session.published(uri, 3)["diagnostics"], [])
                definition = self.session.result("textDocument/definition", self.at(uri, updated, "answer", updated.index("return")))
                self.assertEqual(definition["uri"], (self.root / "provider.ag").as_uri())
                again = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
                    "position": position(updated, updated.index("return answer") + len("return answer"))})["items"]
                selected = next(item for item in again if item["label"] == "answer")
                self.assertNotIn("additionalTextEdits", selected)

    def test_auto_import_at_file_start_combines_edits_without_overlap(self):
        exported = "struct ExportedType { i32 value; }\n"
        source_uri = self.open(exported, "types.ag")
        text = "Expo item;\n"
        uri = self.open(text)
        result = self.session.result("textDocument/completion", {
            "textDocument": {"uri": uri}, "position": position(text, 4)})
        item = next(item for item in result["items"] if item["label"] == "ExportedType")
        self.assertFalse(item.get("additionalTextEdits"))
        self.assertEqual(item["textEdit"], {"range": location(text, "Expo"),
                                           "newText": "import types;\nExportedType"})
        updated = apply_edits(text, [item["textEdit"]])
        self.assertEqual(updated, "import types;\nExportedType item;\n")
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        definition = self.session.result("textDocument/definition", self.at(uri, updated, "ExportedType"))
        self.assertEqual(definition, {"uri": source_uri, "range": location(exported, "ExportedType")})

    def test_single_character_prefix_includes_auto_imports_after_indexing(self):
        self.session.result("workspace/symbol", {"query": "answer"})
        text = "i32 main() { return a(1); }\n"
        uri = self.open(text)
        first = self.session.result("textDocument/completion", {
            "textDocument": {"uri": uri}, "position": position(text, text.index("a(1)") + 1)})
        self.assertTrue(any(item["label"] == "answer" and item.get("additionalTextEdits")
                            for item in first["items"]))
        updated = text.replace("a(1)", "ans(1)")
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        complete = self.session.result("textDocument/completion", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("ans(1)") + 3)})
        self.assertTrue(any(item["label"] == "answer" and item.get("additionalTextEdits")
                            for item in complete["items"]))

    def test_completion_returns_ranked_top_hundred_and_requeries_truncated_lists(self):
        declarations = "\n".join(f"i32 candidate_{index:03d}() {{ return {index}; }}" for index in range(180))
        text = declarations + "\ni32 candidate() { return 0; }\ni32 main() { return candidate; }\n"
        uri = self.open(text, "bounded-completions.ag")
        self.session.result("workspace/symbol", {"query": "candidate"})
        params = {"textDocument": {"uri": uri}, "position": position(text, text.rindex("candidate") + len("candidate"))}
        result = self.session.result("textDocument/completion", params)
        self.assertEqual(len(result["items"]), 100)
        self.assertTrue(result["isIncomplete"])
        self.assertEqual(result["items"][0]["label"], "candidate")
        self.assertEqual([item["sortText"] for item in result["items"]],
                         sorted(item["sortText"] for item in result["items"]))
        updated = text[:text.rindex("candidate")] + "candidate_179; }\n"
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        narrowed = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(updated, updated.rindex("candidate_179") + len("candidate_179"))})
        self.assertFalse(narrowed["isIncomplete"])
        self.assertEqual([item["label"] for item in narrowed["items"]], ["candidate_179"])

    def test_completion_responds_with_available_data_while_indexing_continues(self):
        with tempfile.TemporaryDirectory(prefix="silver-completion-pending-") as directory:
            root = Path(directory)
            for index in range(64):
                (root / f"provider_{index}.ag").write_text(f"i32 exported_{index}() {{ return {index}; }}\n")
            # Indexing std takes long enough to complete while it runs.
            env = {**self.clean_env(), "SILVER_SYSROOT": str(Path(__file__).resolve().parent.parent)}
            session = Session(self.binary, root, env=env)
            self.addCleanup(session.close)
            session.result("initialize", {"processId": None, "rootUri": root.as_uri(), "capabilities": {}})
            text = "i32 main() { ret; }\n"
            uri = (root / "main.ag").as_uri()
            session.send("initialized", {})
            session.send("textDocument/didOpen", {"textDocument": {
                "uri": uri, "languageId": "silver", "version": 1, "text": text}})
            params = {"textDocument": {"uri": uri}, "position": position(text, text.index("ret;") + 3)}
            first = session.result("textDocument/completion", params)
            self.assertTrue(first["isIncomplete"])
            self.assertIn("return", {item["label"] for item in first["items"]})
            indexed = session.result("workspace/symbol", {"query": "exported_"})
            self.assertEqual(len(indexed), 64)
            refreshed_text = "i32 main() { return exported_; }\n"
            refreshed_uri = (root / "main.ag").as_uri()
            session.send("textDocument/didChange", {"textDocument": {"uri": refreshed_uri, "version": 2},
                              "contentChanges": [{"text": refreshed_text}]})
            refreshed = session.result("textDocument/completion", {
                "textDocument": {"uri": refreshed_uri},
                "position": position(refreshed_text, refreshed_text.index("exported_") + len("exported_"))})
            self.assertEqual({item["label"] for item in refreshed["items"]},
                             {f"exported_{index}" for index in range(64)})

    def test_import_triggers_are_contextual_and_replace_existing_segments(self):
        triggers = self.capabilities["completionProvider"]["triggerCharacters"]
        self.assertTrue({".", " ", "{", ",", "@"}.issubset(triggers))
        for index, (text, character, label) in enumerate((
                ("import ", " ", "helper"),
                ("import helper {", "{", "answer"),
                ("import helper { answer as calculate,", ",", None))):
            with self.subTest(text=text):
                uri = self.open(text, f"import-trigger-{index}.ag")
                result = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
                    "position": position(text, len(text)), "context": {"triggerKind": 2, "triggerCharacter": character}})
                if label is not None:
                    self.assertIn(label, {item["label"] for item in result["items"]})
                self.assertFalse(any(item["label"] == "return" for item in result["items"]))
        for index, text in enumerate(("i32 main() { ", "i32 main() {", "i32 call(i32 value,")):
            character = (" ", "{", ",")[index]
            uri = self.open(text, f"code-trigger-{index}.ag")
            self.assertEqual(self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
                "position": position(text, len(text)), "context": {"triggerKind": 2, "triggerCharacter": character}})["items"], [])
        text = "import std.string;\n"
        uri = self.open(text, "replace-module-start.ag")
        env_root = self.stdlib_root or Path(__file__).resolve().parent.parent / "std"
        session = Session(self.binary, self.root, env=dict(os.environ, SILVER_SYSROOT=str(env_root.parent)))
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
        session.send("initialized", {})
        session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
        choices = session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("string"))})["items"]
        item = next(item for item in choices if item["label"] == "slice")
        self.assertEqual(item["textEdit"]["range"], location(text, "string"))
        self.assertEqual(apply_edits(text, [item["textEdit"]]), "import std.slice;\n")

    def test_auto_import_candidates_preserve_distinct_sources_and_reject_bad_bindings(self):
        (self.root / "alpha.ag").write_text("i32 answer() { return 1; }\nprivate i32 secret() { return 2; }\n")
        (self.root / "beta.ag").write_text("i32 answer() { return 3; }\ni32 other() { return 4; }\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": (self.root / name).as_uri(), "type": 1} for name in ("alpha.ag", "beta.ag")]})
        text = ("struct Box { i32 answer; }\n"
                "i32 main(Box box, i32 local) { return ans + local + box.answer; }\n")
        uri = self.open(text)
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("ans +") + 3)})["items"]
        answers = [item for item in items if item["label"] == "answer" and item["data"].get("module") in ("alpha", "beta")]
        self.assertEqual(len(answers), 2)
        details = [item.get("detail") or item.get("labelDetails", {}).get("detail") for item in answers]
        self.assertEqual(len(set(details)), 2)
        self.assertTrue(all(isinstance(detail, str) for detail in details), answers)
        self.assertTrue(any("alpha" in detail for detail in details))
        self.assertTrue(any("beta" in detail for detail in details))
        self.assertTrue(all(item.get("additionalTextEdits") for item in answers))
        self.assertNotIn("secret", {item["label"] for item in items})
        self.assertNotIn("other", {item["label"] for item in items})
        self.assertNotIn("local", {item["label"] for item in items})

        for index, detail in enumerate(details):
            selection_text = "i32 main() { return ans(); }\n"
            selection_uri = self.open(selection_text, f"provider-selection-{index}.ag")
            choices = self.session.result("textDocument/completion", {"textDocument": {"uri": selection_uri},
                "position": position(selection_text, selection_text.index("ans()") + 3)})["items"]
            selected = next(item for item in choices if item["label"] == "answer"
                            and (item.get("detail") or item.get("labelDetails", {}).get("detail")) == detail)
            imported_text = apply_edits(selection_text, [selected["textEdit"], *selected["additionalTextEdits"]])
            expected_provider = "alpha" if "alpha" in detail else "beta"
            self.assertIn(f"import {expected_provider};", imported_text)
            self.session.send("textDocument/didChange", {"textDocument": {"uri": selection_uri, "version": 2},
                "contentChanges": [{"text": imported_text}]})
            self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": selection_uri}})
            definition = self.session.result("textDocument/definition", self.at(
                selection_uri, imported_text, "answer", imported_text.index("return")))
            self.assertEqual(definition["uri"], (self.root / f"{expected_provider}.ag").as_uri())

        member = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("box.answer") + len("box."))})["items"]
        self.assertEqual({item["label"] for item in member}, {"answer"})
        self.assertFalse(any(item.get("additionalTextEdits") for item in member))

        collision_text = "i32 answer() { return 8; }\ni32 main() { return ans; }\n"
        collision_uri = self.open(collision_text, "auto-import-collision.ag")
        collision = self.session.result("textDocument/completion", {"textDocument": {"uri": collision_uri},
            "position": position(collision_text, collision_text.index("ans;") + 3)})["items"]
        self.assertFalse(any(item["label"] == "answer" and item.get("additionalTextEdits") for item in collision))
        local_collision = "i32 main() { i32 answer = 0; return ans; }\n"
        local_uri = self.open(local_collision, "auto-import-local-collision.ag")
        local_items = self.session.result("textDocument/completion", {"textDocument": {"uri": local_uri},
            "position": position(local_collision, local_collision.index("ans;") + 3)})["items"]
        self.assertFalse(any(item["label"] == "answer" and item.get("additionalTextEdits") for item in local_items))

        private_text = "i32 main() { return sec; }\n"
        private_uri = self.open(private_text, "auto-import-private.ag")
        private = self.session.result("textDocument/completion", {"textDocument": {"uri": private_uri},
            "position": position(private_text, private_text.index("sec;") + 3)})["items"]
        self.assertNotIn("secret", {item["label"] for item in private})

    def test_auto_import_completion_preserves_overloads_from_one_provider(self):
        (self.root / "overloads.ag").write_text(
            "i32 lookup(i32 key) { return key; }\n"
            "i32 lookup(str key, bool strict) { return 2; }\n")
        text = "import overloads;\ni32 main() { return loo; }\n"
        uri = self.open(text, "overload-completion.ag")
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("loo;") + 3)})["items"]
        lookups = [item for item in items if item["label"] == "lookup"]
        self.assertEqual(len(lookups), 2, items)
        self.assertEqual(len({item["data"].get("symbol") for item in lookups}), 2)

    def test_auto_import_completion_tracks_open_source_modules_and_close_restores_disk_state(self):
        provider = self.root / "overlay.ag"
        provider.write_text("i32 disk_only() { return 1; }\n")
        overlay = "i32 overlay_only() { return 2; }\n"
        overlay_uri = provider.as_uri()
        self.session.send("textDocument/didOpen", {"textDocument": {
            "uri": overlay_uri, "languageId": "silver", "version": 1, "text": overlay}})
        text = "i32 main() { return over; }\n"
        uri = self.open(text)
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("over;") + 4)})["items"]
        self.assertIn("overlay_only", {item["label"] for item in items}, items)
        candidate = next(item for item in items if item["label"] == "overlay_only")
        updated = apply_edits(text, [candidate["textEdit"], *candidate["additionalTextEdits"]])
        self.assertIn("import overlay;", updated)
        self.session.send("textDocument/didClose", {"textDocument": {"uri": overlay_uri}})
        closed_text = text.replace("over;", "disk;")
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": closed_text}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        restored = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(closed_text, closed_text.index("disk;") + 4)})["items"]
        self.assertIn("disk_only", {item["label"] for item in restored})
        self.assertNotIn("overlay_only", {item["label"] for item in restored})

    def test_startup_preloads_std_and_transitive_manifest_packages(self):
        external = tempfile.TemporaryDirectory(prefix="silver-lsp-packages-")
        self.addCleanup(external.cleanup)
        packages = Path(external.name)
        for name in ("dep", "leaf", "sysroot/std"):
            (packages / name).mkdir(parents=True)
        app = self.root / "app"
        (app / "src").mkdir(parents=True)
        (self.root / "silver.toml").write_text(
            'name = "root"\nversion = "1"\n[bin."app"]\nmanifest = "app"\n'
            f'[dependencies.dep]\nmanifest = "{os.path.relpath(packages / "dep", self.root)}"\n')
        (app / "silver.toml").write_text(
            'name = "app"\nversion = "1"\n[bin."app"]\nentry = "src/main.ag"\n')
        (app / "src/main.ag").write_text('i32 main() { return 0; }\n')
        (packages / "dep/silver.toml").write_text(
            'name = "dep"\nversion = "1"\n[lib."dep"]\nentry = "dep_api.ag"\n'
            '[dependencies.leaf]\nmanifest = "../leaf"\n')
        (packages / "leaf/silver.toml").write_text(
            'name = "leaf"\nversion = "1"\n[lib."leaf"]\nentry = "leaf_api.ag"\n'
            '[dependencies.cycle]\nmanifest = "../dep"\n')
        dep = packages / "dep/dep_api.ag"
        leaf = packages / "leaf/leaf_api.ag"
        dep.write_text('import leaf_api;\ni32 dep_value() { return leaf_value(); }\n')
        leaf_text = 'i32 leaf_value() { return 7; }\n'
        leaf.write_text(leaf_text)
        standard = packages / "sysroot/std/cached.ag"
        standard.write_text('i32 warm_std_value() { return 8; }\n')
        session = self.folder_session([self.root], env=dict(os.environ, SILVER_SYSROOT=str(packages / "sysroot")))
        symbols = session.result("workspace/symbol", {"query": "leaf_value"})
        self.assertEqual([item["location"]["uri"] for item in symbols], [leaf.as_uri()])
        # A query of the graph drains startup preloading before the backing files disappear.
        for source, name in ((leaf, "leaf_value"), (standard, "warm_std_value")):
            source.unlink()
            cached = session.result("textDocument/documentSymbol", {"textDocument": {"uri": source.as_uri()}})
            self.assertEqual([item["name"] for item in cached], [name])
        text = 'import dep_api;\ni32 main() { return dep_value(); }\n'
        uri = (app / "src/main.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        target = session.result("textDocument/definition", {"textDocument": {"uri": uri},
            "position": position(text, text.index("dep_value"))})
        self.assertEqual(target, {"uri": dep.as_uri(), "range": location(dep.read_text(), "dep_value")})
        session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": standard.as_uri(), "type": 3}]})
        self.assertEqual(session.result("textDocument/documentSymbol", {"textDocument": {"uri": standard.as_uri()}}), [])
        self.assertFalse(any(message.get("method") == "window/logMessage" for message in session.notifications))

    def test_manifest_changes_rebuild_package_scope_and_recover_from_invalid_input(self):
        external = tempfile.TemporaryDirectory(prefix="silver-lsp-manifest-change-")
        self.addCleanup(external.cleanup)
        packages = Path(external.name)
        for name in ("old", "new"):
            directory = packages / name
            directory.mkdir()
            (directory / "silver.toml").write_text(
                f'name = "{name}"\nversion = "1"\n[lib."{name}"]\nentry = "api.ag"\n')
            (directory / "api.ag").write_text(f'i32 {name}_package_value() {{ return 1; }}\n')
        manifest = self.root / "silver.toml"
        def configure(name):
            manifest.write_text('name = "project"\nversion = "1"\n'
                                f'[dependencies.package]\nmanifest = "{os.path.relpath(packages / name, self.root)}"\n')
        configure("old")
        session = self.folder_session([self.root])
        self.assertEqual(len(session.result("workspace/symbol", {"query": "old_package_value"})), 1)
        configure("new")
        session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": manifest.as_uri(), "type": 2}]})
        self.assertEqual(session.result("workspace/symbol", {"query": "old_package_value"}), [])
        self.assertEqual(len(session.result("workspace/symbol", {"query": "new_package_value"})), 1)
        manifest.write_text('name =\n')
        session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": manifest.as_uri(), "type": 2}]})
        self.assertEqual(session.result("workspace/symbol", {"query": "new_package_value"}), [])
        self.assertTrue(any(message.get("method") == "window/logMessage"
                            and str(manifest) in message["params"]["message"] for message in session.notifications))
        configure("old")
        session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": manifest.as_uri(), "type": 2}]})
        self.assertEqual(len(session.result("workspace/symbol", {"query": "old_package_value"})), 1)
        uri = (packages / "loose.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1,
            "text": "i32 remain_open() { return 0; }\n"}})
        session.send("workspace/didChangeWorkspaceFolders", {"event": {
            "added": [], "removed": [{"uri": self.root.as_uri(), "name": self.root.name}]}})
        self.assertEqual(session.result("workspace/symbol", {"query": "old_package_value"}), [])
        self.assertEqual(len(session.result("workspace/symbol", {"query": "remain_open"})), 1)

    def test_nested_manifest_discovers_external_packages_during_preload(self):
        external = tempfile.TemporaryDirectory(prefix="silver-lsp-nested-package-")
        self.addCleanup(external.cleanup)
        dependency = Path(external.name) / "library"
        dependency.mkdir()
        (dependency / "silver.toml").write_text(
            'name = "dependency"\nversion = "1"\n[lib."dependency"]\nentry = "api.ag"\n')
        api = dependency / "api.ag"
        api.write_text('i32 nested_package_value() { return 4; }\n')
        project = self.root / "nested"
        project.mkdir()
        entry = Path(external.name) / "outside_entry.ag"
        entry.write_text('i32 external_entry_value() { return 5; }\n')
        (project / "silver.toml").write_text(
            'name = "nested"\nversion = "1"\n'
            f'[bin."nested"]\nentry = "{os.path.relpath(entry, project)}"\n'
            f'[dependencies.library]\nmanifest = "{os.path.relpath(dependency, project)}"\n')
        session = self.folder_session([self.root])
        symbols = session.result("workspace/symbol", {"query": "nested_package_value"})
        self.assertEqual([item["location"]["uri"] for item in symbols], [api.as_uri()])
        symbols = session.result("workspace/symbol", {"query": "external_entry_value"})
        self.assertEqual([item["location"]["uri"] for item in symbols], [entry.as_uri()])

    def test_open_file_discovers_parent_manifest_without_workspace_folders(self):
        project = self.root / ("a" * 100) / ("b" * 100)
        source = project / "src"
        source.mkdir(parents=True)
        (project / "silver.toml").write_text(
            'name = "project"\nversion = "1"\n[lib."project"]\nentry = "src/api.ag"\n')
        api = source / "api.ag"
        api_text = 'i32 boot_value() { return 9; }\n'
        api.write_text(api_text)
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": None, "capabilities": {}})
        session.send("initialized", {})
        text = 'i32 main() { return boot_v(); }\n'
        uri = (source / "main.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        session.result("workspace/symbol", {"query": "boot_value"})
        result = session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("boot_v") + 6)})
        selected = next(item for item in result["items"] if item["label"] == "boot_value")
        updated = apply_edits(text, [selected["textEdit"], *selected["additionalTextEdits"]])
        self.assertTrue(updated.startswith('import api;\n'))
        symbols = session.result("workspace/symbol", {"query": "boot_value"})
        self.assertEqual([item["location"]["uri"] for item in symbols], [api.as_uri()])
        session.send("textDocument/didClose", {"textDocument": {"uri": uri}})
        self.assertEqual(session.result("workspace/symbol", {"query": "boot_value"}), [])

    def test_auto_import_discovers_source_sysroot_std_modules_outside_the_workspace(self):
        sysroot_temp = tempfile.TemporaryDirectory(prefix="silver-lsp-sysroot-")
        self.addCleanup(sysroot_temp.cleanup)
        sysroot = Path(sysroot_temp.name)
        std = sysroot / "std"
        std.mkdir()
        provider = std / "custom.ag"
        provider.write_text("i32 unique_std_value() { return 9; }\n")
        env = os.environ.copy()
        env["SILVER_SYSROOT"] = str(sysroot)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(),
            "capabilities": {"textDocument": {"publishDiagnostics": {"versionSupport": True}}}})
        session.send("initialized", {})

        text = "i32 main() { return uniq(); }\n"
        uri = (self.root / "sysroot-import.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        session.result("workspace/symbol", {"query": "unique_std_value"})
        items = session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("uniq()") + 4)})["items"]
        self.assertIn("unique_std_value", {item["label"] for item in items}, items)
        answer = next(item for item in items if item["label"] == "unique_std_value")
        self.assertEqual(answer["kind"], 3)
        self.assertEqual(answer["textEdit"]["range"], location(text, "uniq"))
        updated = apply_edits(text, [answer["textEdit"], *answer["additionalTextEdits"]])
        self.assertTrue(updated.startswith("import std.custom;\n"), updated)
        session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(session.published(uri, 2)["diagnostics"], [])
        definition = session.result("textDocument/definition", {
            "textDocument": {"uri": uri},
            "position": position(updated, updated.index("unique_std_value", updated.index("return")))})
        self.assertEqual(definition, {"uri": provider.as_uri(), "range": location(provider.read_text(), "unique_std_value")})

    def test_auto_import_resolve_preserves_source_edits_and_rejects_stale_revisions(self):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"completion": {"completionItem": {"resolveSupport": {
                "properties": ["detail", "documentation"]}}}}}})
        session.send("initialized", {})
        (self.root / "deferred_provider.ag").write_text("/// Deferred answer.\ni32 answer() { return 42; }\n")
        session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": (self.root / "deferred_provider.ag").as_uri(), "type": 1}]})
        text = "i32 main() { return ans(); }\n"
        uri = (self.root / "deferred.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        params = {"textDocument": {"uri": uri}, "position": position(text, text.index("ans()") + 3)}
        items = session.result("textDocument/completion", params)["items"]
        self.assertIn("answer", {item["label"] for item in items}, items)
        answer = next(item for item in items if item["label"] == "answer" and item["data"].get("module") == "deferred_provider")
        edits = {key: answer.get(key) for key in ("textEdit", "additionalTextEdits", "data") if key in answer}
        resolved = session.result("completionItem/resolve", answer)
        self.assertEqual({key: resolved.get(key) for key in edits}, edits)
        self.assertIn("Deferred answer.", resolved["documentation"]["value"])
        stale_source = dict(answer)
        changed = text.replace("ans", "answer")
        session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": changed}]})
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(session.request("completionItem/resolve", stale_source)["error"]["code"], -32801)

        current = session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(changed, changed.index("answer()") + len("answer"))})["items"]
        self.assertIn("answer", {item["label"] for item in current}, current)
        source_stale = next(item for item in current if item["label"] == "answer" and item["data"].get("module") == "deferred_provider")

        provider_uri = (self.root / "deferred_provider.ag").as_uri()
        provider = "/// Deferred answer.\ni32 answer() { return 42; }\n"
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": provider_uri, "languageId": "silver", "version": 1, "text": provider}})
        session.send("textDocument/didChange", {"textDocument": {"uri": provider_uri, "version": 2},
            "contentChanges": [{"text": provider.replace("42", "43")}]})
        self.assertEqual(session.request("completionItem/resolve", source_stale)["error"]["code"], -32801)

    def test_auto_import_real_stdlib_string_allows_member_overloads(self):
        repo = Path(__file__).resolve().parent.parent
        stdlib = self.stdlib_root or repo / "std"
        env = dict(os.environ, SILVER_SYSROOT=str(stdlib.parent))
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(),
            "capabilities": {"textDocument": {"publishDiagnostics": {"versionSupport": True}}}})
        session.send("initialized", {})
        session.result("workspace/symbol", {"query": "String"})
        for index, header in enumerate(("", "import std.mem.vec;\n")):
            text = header + 'i32 main() { Str value = String.from_str("silver"); return 0; }\n'
            uri = (self.root / f"real-string-{index}.ag").as_uri()
            session.send("textDocument/didOpen", {"textDocument": {
                "uri": uri, "languageId": "silver", "version": 1, "text": text}})
            result = session.result("textDocument/completion", {
                "textDocument": {"uri": uri}, "position": position(text, text.index("Str value") + 3)})
            strings = [item for item in result["items"] if item["label"] == "String"
                       and item.get("data", {}).get("module") == "std.string"]
            self.assertEqual(len(strings), 1, "std.string.String must remain importable alongside Slice overloads")
            item = strings[0]
            updated = apply_edits(text, [item["textEdit"], *item.get("additionalTextEdits", [])])
            session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
                "contentChanges": [{"text": updated}]})
            session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
            self.assertFalse(any(d.get("severity") == 1 for d in session.published(uri, 2)["diagnostics"]))
            definition = session.result("textDocument/definition", {
                "textDocument": {"uri": uri}, "position": position(updated, updated.index("String value"))})
            self.assertEqual(definition["uri"], (stdlib / "string.ag").as_uri())

    def test_symlinked_source_modules_complete_paths_and_auto_imports(self):
        external = tempfile.TemporaryDirectory(prefix="silver-lsp-linked-")
        self.addCleanup(external.cleanup)
        target = Path(external.name) / "actual.ag"
        source = "i32 linked_answer() { return 1; }\n"
        target.write_text(source)
        link = self.root / "provider_link.ag"
        link.symlink_to(target)
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
        session.send("initialized", {})
        path_text = "import provider_l;"
        session.result("workspace/symbol", {"query": "linked_answer"})
        path_uri = (self.root / "linked-path.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": path_uri, "languageId": "silver", "version": 1, "text": path_text}})
        modules = session.result("textDocument/completion", {"textDocument": {"uri": path_uri},
            "position": position(path_text, path_text.index(";"))})["items"]
        self.assertIn("provider_link", {item["label"] for item in modules})
        text = "i32 main() { return linked_a(); }\n"
        uri = (self.root / "linked-use.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        items = session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("linked_a()") + len("linked_a"))})["items"]
        item = next(item for item in items if item["label"] == "linked_answer")
        updated = apply_edits(text, [item["textEdit"], *item["additionalTextEdits"]])
        self.assertTrue(updated.startswith("import provider_link;\n"))
        session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        definition = session.result("textDocument/definition", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("linked_answer"))})
        self.assertEqual(definition, {"uri": link.as_uri(), "range": location(source, "linked_answer")})

    def test_fuzzy_completion_ranking_replaces_the_whole_identifier_and_honors_scope(self):
        text = ('i32 get_data() { return 1; }\ni32 GatherDetails() { return 2; }\ni32 gd() { return 0; }\n'
                'i32 unrelated() { return 3; }\ni32 main() {\n i32 get_data = 4;\n { i32 gone_data = 1; }\n return gdSuffix;\n}\n')
        uri = self.open(text)
        cursor = text.index("gdSuffix") + 2
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(text, cursor)})["items"]
        candidates = {item["label"]: item for item in items}
        self.assertIn("get_data", candidates)
        self.assertIn("GatherDetails", candidates)
        self.assertNotIn("gone_data", candidates)
        self.assertNotIn("unrelated", candidates)
        local = candidates["get_data"]
        self.assertEqual(local["kind"], 6)
        self.assertEqual(local["textEdit"], {"range": location(text, "gdSuffix"), "newText": "get_data"})
        self.assertEqual(local["insertTextFormat"], 1)
        self.assertLess(candidates["gd"]["sortText"], local["sortText"])
        self.assertEqual(sum(item["label"] == "get_data" for item in items), 1)
        updated = apply_edits(text, [local["textEdit"]])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": updated}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        errors = [item for item in self.session.published(uri, 2)["diagnostics"] if item["severity"] == 1]
        self.assertEqual(errors, [])
        workspace = self.session.result("workspace/symbol", {"query": "gd"})
        self.assertEqual({item["name"] for item in workspace}, {"gd", "get_data", "GatherDetails"})
        self.assertEqual(workspace[0]["name"], "gd")
        exact = self.session.result("workspace/symbol", {"query": "get_data"})
        self.assertEqual(exact[0]["name"], "get_data")

    def test_completion_snippets_and_deferred_details_preserve_edits_and_reject_stale_items(self):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        capabilities = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {"textDocument": {
            "completion": {"completionItem": {"snippetSupport": True, "documentationFormat": ["markdown"],
                "resolveSupport": {"properties": ["detail", "documentation"]}}}}}})["capabilities"]
        self.assertTrue(capabilities["completionProvider"]["resolveProvider"])
        session.send("initialized", {})
        text = ('/// Add two values.\ni32 add_values(i32 left, i32 right) { return left + right; }\n'
                'struct Point {}\nimpl Point { i32 plus(&self, i32 amount) { return amount; } }\n'
                'i32 main() { Point p; p.pl; return av; }\n')
        uri = (self.root / "snippet.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "version": 1, "text": text}})
        items = session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(text, text.index("return av") + len("return av"))})["items"]
        item = next(item for item in items if item["label"] == "add_values")
        self.assertNotIn("detail", item)
        self.assertNotIn("documentation", item)
        self.assertEqual(item["insertTextFormat"], 2)
        self.assertEqual(item["textEdit"]["newText"], "add_values(${1:left}, ${2:right})$0")
        resolved = session.result("completionItem/resolve", item)
        self.assertIn("i32 left", resolved["detail"])
        self.assertEqual(resolved["documentation"], {"kind": "markdown", "value": "Add two values."})
        self.assertEqual({key: value for key, value in resolved.items() if key not in ("detail", "documentation")}, item)
        method = session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(text, text.index("p.pl") + 4)})["items"]
        self.assertEqual(next(item for item in method if item["label"] == "plus")["textEdit"]["newText"], "plus(${1:amount})$0")
        called = text.replace("return av;", "return av(1, 2);")
        session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": called}]})
        reply = session.request("completionItem/resolve", item)
        self.assertEqual(reply["error"]["code"], -32801)
        items = session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(called, called.index("av(1") + 2)})["items"]
        existing = next(item for item in items if item["label"] == "add_values")
        self.assertEqual(existing["textEdit"]["newText"], "add_values")
        self.assertEqual(existing["insertTextFormat"], 1)
        for version, call in enumerate(("av /* preserve comment */\n(1, 2)", "av<i32>(1, 2)"), start=3):
            continued = text.replace("return av;", f"return {call};")
            session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version}, "contentChanges": [{"text": continued}]})
            items = session.result("textDocument/completion", {"textDocument": {"uri": uri}, "position": position(continued, continued.index("return av") + len("return av"))})["items"]
            self.assertEqual(next(item for item in items if item["label"] == "add_values")["textEdit"]["newText"], "add_values")
        self.assertEqual(session.request("completionItem/resolve", {"label": "bad", "data": {}})["error"]["code"], -32602)

    def test_import_quickfix_applies_to_current_source_and_resolves_diagnostics(self):
        self.assertEqual(self.capabilities["codeActionProvider"]["codeActionKinds"],
                         ["quickfix", "refactor.extract", "refactor.rewrite"])
        text = '// keep header\r\ni32 main() { return answer(7); }\r\n'
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}, "range": location(text, "answer"), "context": {"diagnostics": []}}
        actions = self.session.result("textDocument/codeAction", params)
        self.assertEqual([action["title"] for action in actions], ["Import answer from helper"])
        self.assertEqual(actions[0]["kind"], "quickfix")
        edits = actions[0]["edit"]["changes"][uri]
        updated = apply_edits(text, edits)
        self.assertEqual(updated, 'import helper;\r\n' + text)
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": updated}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(self.session.published(uri, 2)["diagnostics"], [])
        self.assertEqual(self.session.result("textDocument/definition", self.at(uri, updated, "answer")),
                         {"uri": (self.root / "helper.ag").as_uri(), "range": {"start": {"line": 1, "character": 4}, "end": {"line": 1, "character": 10}}})
        params["range"] = location(updated, "answer")
        self.assertEqual(self.session.result("textDocument/codeAction", params), [])

    def test_import_quickfix_rejects_collisions_private_symbols_and_wrong_module_paths(self):
        (self.root / "hidden.ag").write_text('private i32 secret() { return 1; }')
        (self.root / "clash.ag").write_text('i32 wanted() { return 1; }\ni32 existing() { return 0; }')
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": (self.root / name).as_uri(), "type": 1} for name in ("hidden.ag", "clash.ag")]})
        text = 'i32 existing() { return 1; }\ni32 main() { return wanted() + secret(); }'
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}, "range": {"start": position(text, 0), "end": position(text, len(text))}, "context": {"diagnostics": []}}
        self.assertEqual(self.session.result("textDocument/codeAction", params), [])
        params["context"]["only"] = ["refactor"]
        refactors = self.session.result("textDocument/codeAction", params)
        self.assertEqual([action for action in refactors if action["kind"] == "quickfix"], [])
        params["context"]["only"] = "quickfix"
        self.assertEqual(self.session.request("textDocument/codeAction", params)["error"]["code"], -32602)
        (self.root / "sub").mkdir()
        (self.root / "sub" / "helper.ag").write_text('i32 local_only() { return 0; }')
        uri = self.open('i32 main() { return answer(1); }', "sub/main.ag")
        actions = self.session.result("textDocument/codeAction", {"textDocument": {"uri": uri},
            "range": location('i32 main() { return answer(1); }', "answer"), "context": {"diagnostics": []}})
        self.assertEqual(actions, [])

    def test_import_suggestions_reject_conflicting_types_in_new_dependencies(self):
        sources = {"left.ag": "struct Collision { i32 left; }\n",
                   "right.ag": "struct Collision { i32 right; }\n",
                   "provider.ag": "import left;\nimport right;\ni32 wanted() { return 1; }\n"}
        for name, source in sources.items():
            (self.root / name).write_text(source)
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": (self.root / name).as_uri(), "type": 1} for name in sources]})
        text = "i32 main() { return wanted(); }\n"
        uri = self.open(text, "dependency-collision.ag")
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("wanted") + len("wanted"))})["items"]
        self.assertFalse(any(item["label"] == "wanted" for item in items))
        actions = self.session.result("textDocument/codeAction", {"textDocument": {"uri": uri},
            "range": location(text, "wanted"), "context": {"diagnostics": []}})
        self.assertEqual(actions, [])

        callables = self.root / "callables"
        callables.mkdir()
        raw = callables / "raw.ag"
        linux = callables / "os_linux.ag"
        provider = callables / "provider.ag"
        raw.write_text("i64 sys_openat(i64 path) { return path; }\n")
        linux.write_text("i64 sys_openat(str path) { return 0; }\n")
        provider.write_text("import raw;\nimport os_linux;\ni64 sys_openat(bool path) { return 0; }\ni32 wanted() { return 1; }\nstruct String {}\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": path.as_uri(), "type": 1} for path in (raw, linux, provider)]})

        text = "import callables.raw;\ni64 existing() { return sys_openat(1); }\ni32 main() { return wanted(); }\n"
        uri = self.open(text, "callable-overlap.ag")
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("wanted") + len("wanted"))})["items"]
        wanted = next(item for item in items if item["label"] == "wanted"
                      and item.get("data", {}).get("module") == "callables.provider")
        updated = apply_edits(text, [wanted["textEdit"], *wanted.get("additionalTextEdits", [])])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        self.assertEqual(self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("wanted()"))})["uri"],
            provider.as_uri())
        self.assertFalse(any(d.get("severity") == 1 for d in self.session.published(uri, 2)["diagnostics"]))

        text = "import callables.raw;\ni64 existing() { return sys_openat(1); }\ni32 main() { return wanted(); }\n"
        uri = self.open(text, "callable-overlap-quickfix.ag")
        actions = self.session.result("textDocument/codeAction", {"textDocument": {"uri": uri},
            "range": location(text, "wanted"), "context": {"diagnostics": []}})
        action = next(action for action in actions if action["title"] == "Import wanted from callables.provider")
        updated = apply_edits(text, action["edit"]["changes"][uri])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("wanted()"))})["uri"],
            provider.as_uri())
        self.assertFalse(any(d.get("severity") == 1 for d in self.session.published(uri, 2)["diagnostics"]))

        text = ("import callables.raw;\n"
                "i32 main() { sys_openat(1); return want() + missing(); }\n")
        uri = self.open(text, "callable-overlap-unresolved-positive.ag")
        self.assertEqual(self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri},
            "position": position(text, text.index("sys_openat(1)") + len("sys_openat"))})["uri"],
            raw.as_uri())
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("want()") + len("want"))})["items"]
        wanted = next(item for item in items if item["label"] == "wanted"
                      and item.get("data", {}).get("module") == "callables.provider")
        updated = apply_edits(text, [wanted["textEdit"], *wanted.get("additionalTextEdits", [])])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        self.assertEqual(self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("wanted()"))})["uri"],
            provider.as_uri())
        self.assertTrue(any("missing" in d.get("message", "")
                            for d in self.session.published(uri, 2)["diagnostics"]))

        quickfix_text = ("import callables.raw;\n"
                         "i32 main() { sys_openat(1); return wanted() + missing(); }\n")
        uri = self.open(quickfix_text, "callable-overlap-unresolved-positive-quickfix.ag")
        actions = self.session.result("textDocument/codeAction", {"textDocument": {"uri": uri},
            "range": location(quickfix_text, "wanted"), "context": {"diagnostics": []}})
        action = next(action for action in actions
                      if action["title"] == "Import wanted from callables.provider")
        updated = apply_edits(quickfix_text, action["edit"]["changes"][uri])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("wanted()"))})["uri"],
            provider.as_uri())

        text = "i32 main() { String value; return 0; }\n"
        uri = self.open(text, "callable-overlap-string.ag")
        items = self.session.result("textDocument/completion", {"textDocument": {"uri": uri},
            "position": position(text, text.index("String") + len("String"))})["items"]
        string = next(item for item in items if item["label"] == "String"
                      and item.get("data", {}).get("module") == "callables.provider")
        updated = apply_edits(text, [string["textEdit"], *string.get("additionalTextEdits", [])])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": updated}]})
        self.assertEqual(self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri}, "position": position(updated, updated.index("String value"))})["uri"],
            provider.as_uri())
        self.assertFalse(any(d.get("severity") == 1 for d in self.session.published(uri, 2)["diagnostics"]))

    def test_import_suggestions_reject_callable_overloads_that_make_existing_calls_ambiguous(self):
        callables = self.root / "integer_overloads"
        callables.mkdir()
        raw = callables / "raw.ag"
        provider = callables / "provider.ag"
        raw.write_text("u32 open_at(u32 path) { return path; }\n")
        provider.write_text("import raw;\nu64 open_at(u64 path) { return path; }\ni32 wanted() { return 1; }\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": path.as_uri(), "type": 1} for path in (raw, provider)]})

        text = ("import integer_overloads.raw;\n"
                "u32 main() { open_at(1); return want() + missing(); }\n")
        uri = self.open(text, "unsafe-callable-overlap.ag")
        resolved = self.session.result("textDocument/definition", {
            "textDocument": {"uri": uri},
            "position": position(text, text.index("open_at(1)") + len("open_at"))})
        self.assertEqual(resolved["uri"], raw.as_uri())
        params = {"textDocument": {"uri": uri},
                  "position": position(text, text.index("want()") + len("want"))}
        items = self.session.result("textDocument/completion", params)["items"]
        self.assertFalse(any(item["label"] == "wanted" for item in items), items)
        actions = self.session.result("textDocument/codeAction", {"textDocument": {"uri": uri},
            "range": location(text, "want"), "context": {"diagnostics": []}})
        self.assertFalse(any(action["title"] == "Import wanted from integer_overloads.provider"
                             for action in actions), actions)

        control = ("import integer_overloads.raw;\nimport integer_overloads.provider;\n"
                   "u32 main() { open_at(1); return wanted(); }\n")
        control_uri = self.open(control, "manual-callable-import-control.ag", version=1)
        report = self.session.published(control_uri, 1)
        self.assertEqual(report["version"], 1)
        errors = [item for item in report["diagnostics"] if item["severity"] == 1]
        self.assertTrue(any("open_at" in item["message"] and "ambiguous" in item["message"]
                            for item in errors), errors)

        unresolved = ("import integer_overloads.raw;\nimport integer_overloads.provider;\n"
                      "u32 main() { open_at(1); return wanted() + missing(); }\n")
        unresolved_uri = self.open(unresolved, "unresolved-callable-import-control.ag")
        unresolved_errors = [item for item in self.session.published(unresolved_uri, 1)["diagnostics"]
                             if item["severity"] == 1]
        self.assertTrue(any("missing" in item["message"] for item in unresolved_errors), unresolved_errors)

    def test_import_quickfix_preserves_multiple_choices_and_finds_types_in_unsaved_modules(self):
        self.open('i32 choose() { return 1; }', "first.ag")
        self.open('i32 choose() { return 2; }', "second.ag")
        text = 'i32 main() { return choose(); }'
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}, "range": location(text, "choose"), "context": {"diagnostics": []}}
        actions = self.session.result("textDocument/codeAction", params)
        self.assertEqual({action["title"] for action in actions}, {"Import choose from first", "Import choose from second"})
        self.assertTrue(all(not action.get("isPreferred", False) for action in actions))
        self.open('struct Point { i32 x; }', "point.ag")
        text = 'i32 main() { Point value; value.x = 3; return value.x; }'
        uri = self.open(text, version=2)
        params.update(textDocument={"uri": uri}, range=location(text, "Point"))
        actions = self.session.result("textDocument/codeAction", params)
        self.assertEqual([action["title"] for action in actions], ["Import Point from point"])
        updated = apply_edits(text, actions[0]["edit"]["changes"][uri])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 3}, "contentChanges": [{"text": updated}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(self.session.published(uri, 3)["diagnostics"], [])

    def test_import_quickfix_uses_versions_and_excludes_legacy_clients(self):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        caps = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {"workspace": {"workspaceEdit": {"documentChanges": True}},
            "textDocument": {"codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}}}})["capabilities"]
        self.assertIn("codeActionProvider", caps)
        session.send("initialized", {})
        text = 'i32 main() { return answer(1); }'
        uri = (self.root / "versioned-action.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "version": 7, "text": text}})
        params = {"textDocument": {"uri": uri}, "range": location(text, "answer"), "context": {"diagnostics": [], "only": ["quickfix"]}}
        action = session.result("textDocument/codeAction", params)[0]
        self.assertEqual(action["edit"]["documentChanges"][0]["textDocument"], {"uri": uri, "version": 7})
        legacy = Session(self.binary, self.root)
        self.addCleanup(legacy.close)
        self.assertNotIn("codeActionProvider", legacy.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})["capabilities"])
        legacy.send("initialized", {})
        self.assertEqual(legacy.request("textDocument/codeAction", params)["error"]["code"], -32601)

    def test_document_links_follow_active_imports_unsaved_modules_and_disk_precedence(self):
        (self.root / "sub").mkdir()
        local = self.root / "sub" / "helper.ag"
        local.write_text('i32 answer(i32 value) { return value; }')
        self.open('i32 value() { return 1; }', "fresh.ag")
        text = ('// 😀 module links\r\nimport helper { answer as read };\r\nimport fresh;\r\n'
                '#[cfg(windows)] import missing_windows;\r\nimport missing;\r\ni32 main() { return read(1); }\r\n')
        uri = self.open(text, "sub/main.ag")
        links = self.session.result("textDocument/documentLink", {"textDocument": {"uri": uri}})
        self.assertEqual(links, [{"range": location(text, "helper"), "target": local.as_uri(), "tooltip": "Open module helper"},
                                 {"range": location(text, "fresh"), "target": (self.root / "fresh.ag").as_uri(), "tooltip": "Open module fresh"}])
        self.session.send("textDocument/didClose", {"textDocument": {"uri": (self.root / "fresh.ag").as_uri()}})
        links = self.session.result("textDocument/documentLink", {"textDocument": {"uri": uri}})
        self.assertEqual(len(links), 1)
        self.assertEqual(links[0]["target"], local.as_uri())
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        caps = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})["capabilities"]
        self.assertFalse(caps["documentLinkProvider"]["resolveProvider"])
        session.send("initialized", {})
        session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "version": 1, "text": text}})
        links = session.result("textDocument/documentLink", {"textDocument": {"uri": uri}})
        self.assertEqual(links, [{"range": location(text, "helper"), "target": local.as_uri()}])

    def test_diagnostics_stay_owned_by_document_and_close_clears(self):
        first = self.open("i32 main() { return missing_value; }", "first.ag")
        diagnostics = self.session.published(first, 1)["diagnostics"]
        self.assertTrue(diagnostics)
        second = self.open("i32 second() { return 0; }", "second.ag")
        self.session.published(second, 1)
        self.assertEqual(self.session.diagnostics[first]["diagnostics"], diagnostics)
        self.session.send("textDocument/didClose", {"textDocument": {"uri": first}})
        self.assertEqual(self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": first}}), [])
        self.assertEqual(self.session.diagnostics[first]["diagnostics"], [])

    def test_incomplete_code_keeps_local_completion_and_signature_help(self):
        text = "i32 add(i32 left, i32 right) { return left + right; }\ni32 main() { i32 local = 1; return add(local, "
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}, "position": position(text, len(text))}
        signature = self.session.result("textDocument/signatureHelp", params)
        self.assertEqual(signature["activeParameter"], 1)
        completion = self.session.result("textDocument/completion", params)
        self.assertIn("local", {item["label"] for item in completion["items"]})
        self.assertEqual(self.session.result("textDocument/definition", self.at(uri, text, "local", text.index("return add")))["range"], location(text, "local"))

    def test_superseded_completions_are_abandoned(self):
        text = "i32 helper(i32 v) { return v; }\n\ni32 main() { helper(1); }\n"
        uri = self.open(text)
        position = location(text, "helper", text.index("helper(1)"))["start"]
        params = {"textDocument": {"uri": uri}, "position": position}
        # Pipeline several keystroke-rate requests; only the newest may be answered.
        for request_id in range(500, 505):
            self.session.send("textDocument/completion", params, request_id=request_id)
        responses = [self.session.wait_response(request_id, "completion")
                     for request_id in range(500, 505)]
        answered = [response for response in responses if "result" in response]
        abandoned = [response for response in responses if "error" in response]
        self.assertEqual(len(answered), 1, responses)
        self.assertEqual([response["error"]["code"] for response in abandoned], [-32802] * 4)
        # ServerCancelled carries retriggerRequest so clients re-send instead of failing.
        self.assertEqual([response["error"].get("data") for response in abandoned], [{"retriggerRequest": True}] * 4)
        self.assertIn("items", answered[0]["result"])

    def test_sequential_completions_are_not_abandoned(self):
        text = "i32 helper(i32 v) { return v; }\n\ni32 main() { helper(1); }\n"
        uri = self.open(text)
        params = {"textDocument": {"uri": uri},
                  "position": location(text, "helper", text.index("helper(1)"))["start"]}
        for _ in range(3):
            result = self.session.result("textDocument/completion", params)
            self.assertIn("items", result)

    def test_extract_variable_refactor(self):
        text = ("i32 add(i32 a, i32 b) { return a + b; }\n\n"
                "i32 main() {\n    i32 total = add(1, 2) + add(3, 4);\n    return total;\n}\n")
        uri = self.open(text)
        self.assertEqual(self.capabilities["codeActionProvider"]["codeActionKinds"],
                         ["quickfix", "refactor.extract", "refactor.rewrite"])
        start = text.index("add(1, 2)")
        selection = {"start": position(text, start), "end": position(text, start + len("add(1, 2)"))}
        actions = self.session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri}, "range": selection,
            "context": {"diagnostics": [], "only": ["refactor.extract"]}})
        self.assertEqual([action["kind"] for action in actions], ["refactor.extract"])
        self.assertEqual(actions[0]["title"], "Extract to variable")
        updated = apply_edits(text, actions[0]["edit"]["changes"][uri])
        self.assertEqual(updated, text.replace(
            "    i32 total = add(1, 2) + add(3, 4);",
            "    let extracted = add(1, 2);\n    i32 total = extracted + add(3, 4);"))

    def test_extract_variable_skips_quickfix_only_requests(self):
        text = "i32 main() {\n    i32 total = 1 + 2;\n    return total;\n}\n"
        uri = self.open(text)
        start = text.index("1 + 2")
        actions = self.session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": {"start": position(text, start), "end": position(text, start + 5)},
            "context": {"diagnostics": [], "only": ["quickfix"]}})
        self.assertEqual([action for action in actions if action["kind"].startswith("refactor")], [])

    def test_code_lens_reports_reference_counts(self):
        text = "i32 helper(i32 v) { return v; }\n\ni32 main() { return helper(1) + helper(2); }\n"
        uri = self.open(text)
        self.assertEqual(self.capabilities["codeLensProvider"], {"resolveProvider": True})
        lenses = self.session.result("textDocument/codeLens", {"textDocument": {"uri": uri}})
        self.assertEqual([lens["range"] for lens in lenses],
                         [location(text, "helper"), location(text, "main")])
        titles = [self.session.result("codeLens/resolve", lens)["command"]["title"] for lens in lenses]
        self.assertEqual(titles, ["2 references", "0 references"])
        resolved = self.session.result("codeLens/resolve", lenses[0])["command"]
        self.assertEqual(resolved["command"], "editor.action.showReferences")
        self.assertEqual(resolved["arguments"][0], uri)
        self.assertEqual([entry["range"] for entry in resolved["arguments"][2]],
                         [location(text, "helper", text.index("helper(1)")),
                          location(text, "helper", text.index("helper(2)"))])

    def test_code_lens_resolve_rejects_stale_revision(self):
        text = "i32 helper() { return 1; }\n"
        uri = self.open(text)
        lens = self.session.result("textDocument/codeLens", {"textDocument": {"uri": uri}})[0]
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": "i32 extra() { return 2; }\n" + text}]})
        self.assertIsNone(self.session.result("codeLens/resolve", lens))

    def file_operation_session(self):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        capabilities = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(),
            "workspaceFolders": [{"uri": self.root.as_uri(), "name": self.root.name}],
            "capabilities": {"workspace": {"fileOperations": {"willRename": True},
                                           "workspaceEdit": {"documentChanges": True}}}})["capabilities"]
        session.send("initialized", {})
        return session, capabilities

    def test_file_rename_rewrites_imports(self):
        (self.root / "renamed_source.ag").write_text("i32 answer() { return 7; }\n")
        plain = "import renamed_source;\n\ni32 plain() { return answer(); }\n"
        selected = "import renamed_source { answer };\n\ni32 selected() { return answer(); }\n"
        aliased = "import renamed_source as src;\n\ni32 aliased() { return src.answer(); }\n"
        (self.root / "plain.ag").write_text(plain)
        (self.root / "selected.ag").write_text(selected)
        (self.root / "aliased.ag").write_text(aliased)
        session, capabilities = self.file_operation_session()
        self.assertEqual(capabilities["workspace"]["fileOperations"]["willRename"]["filters"][0]["pattern"]["glob"], "**/*.ag")
        self.assertEqual(capabilities["workspace"]["fileOperations"]["willRename"]["filters"][1],
                         {"scheme": "file", "pattern": {"glob": "**", "matches": "folder"}})
        edit = session.result("workspace/willRenameFiles", {"files": [
            {"oldUri": (self.root / "renamed_source.ag").as_uri(),
             "newUri": (self.root / "renamed_target.ag").as_uri()}]})
        changes = {change["textDocument"]["uri"]: change["edits"] for change in edit["documentChanges"]}
        for name, text in (("plain.ag", plain), ("selected.ag", selected), ("aliased.ag", aliased)):
            uri = (self.root / name).as_uri()
            self.assertEqual(changes[uri], [{"range": location(text, "renamed_source"), "newText": "renamed_target"}])
            self.assertEqual(apply_edits(text, changes[uri]), text.replace("renamed_source", "renamed_target"))

    def test_directory_rename_rewrites_nested_imports(self):
        (self.root / "pkg").mkdir()
        (self.root / "pkg" / "inner.ag").write_text("i32 inner() { return 1; }\n")
        text = "import pkg.inner;\n\ni32 use_inner() { return inner(); }\n"
        (self.root / "uses_pkg.ag").write_text(text)
        session, _ = self.file_operation_session()
        edit = session.result("workspace/willRenameFiles", {"files": [
            {"oldUri": (self.root / "pkg").as_uri(), "newUri": (self.root / "lib").as_uri()}]})
        changes = {change["textDocument"]["uri"]: change["edits"] for change in edit["documentChanges"]}
        uri = (self.root / "uses_pkg.ag").as_uri()
        self.assertEqual(changes[uri], [{"range": location(text, "pkg.inner"), "newText": "lib.inner"}])
        self.assertEqual(apply_edits(text, changes[uri]), text.replace("pkg.inner", "lib.inner"))

    def test_file_move_across_directories_rewrites_import(self):
        (self.root / "pkg").mkdir()
        (self.root / "shared").mkdir()
        (self.root / "pkg" / "helper.ag").write_text("i32 answer() { return 7; }\n")
        text = "import helper;\n\ni32 use_answer() { return answer(); }\n"
        (self.root / "pkg" / "main.ag").write_text(text)
        session, _ = self.file_operation_session()
        edit = session.result("workspace/willRenameFiles", {"files": [
            {"oldUri": (self.root / "pkg" / "helper.ag").as_uri(),
             "newUri": (self.root / "shared" / "helper.ag").as_uri()}]})
        changes = {change["textDocument"]["uri"]: change["edits"] for change in edit["documentChanges"]}
        uri = (self.root / "pkg" / "main.ag").as_uri()
        self.assertEqual(changes[uri], [{"range": location(text, "helper"), "newText": "shared.helper"}])

    def test_directory_move_rewrites_imports_from_the_new_home(self):
        (self.root / "pkg").mkdir()
        (self.root / "pkg" / "helper.ag").write_text("i32 answer() { return 7; }\n")
        text = "import pkg.helper;\n\ni32 use_answer() { return answer(); }\n"
        (self.root / "pkg" / "main.ag").write_text(text)
        session, _ = self.file_operation_session()
        edit = session.result("workspace/willRenameFiles", {"files": [
            {"oldUri": (self.root / "pkg").as_uri(), "newUri": (self.root / "lib").as_uri()}]})
        changes = {change["textDocument"]["uri"]: change["edits"] for change in edit["documentChanges"]}
        uri = (self.root / "pkg" / "main.ag").as_uri()
        self.assertEqual(changes[uri], [{"range": location(text, "pkg.helper"), "newText": "lib.helper"}])

    def test_file_move_skips_names_shadowed_by_a_nearer_file(self):
        (self.root / "pkg" / "shared").mkdir(parents=True)
        (self.root / "shared").mkdir()
        (self.root / "pkg" / "helper.ag").write_text("i32 answer() { return 7; }\n")
        (self.root / "pkg" / "shared" / "helper.ag").write_text("i32 answer() { return 9; }\n")
        text = "import helper;\n\ni32 use_answer() { return answer(); }\n"
        (self.root / "pkg" / "main.ag").write_text(text)
        session, _ = self.file_operation_session()
        edit = session.result("workspace/willRenameFiles", {"files": [
            {"oldUri": (self.root / "pkg" / "helper.ag").as_uri(),
             "newUri": (self.root / "shared" / "helper.ag").as_uri()}]})
        self.assertIsNone(edit)

    def test_file_rename_requires_client_capability(self):
        self.assertNotIn("fileOperations", self.capabilities["workspace"])
        response = self.session.request("workspace/willRenameFiles", {"files": []})
        self.assertEqual(response["error"]["code"], -32601)

    def test_rename_rejects_capture(self):
        text = "i32 main() { i32 first = 1; i32 second = 2; return first + second; }\n"
        uri = self.open(text)
        response = self.session.request("textDocument/rename", {**self.at(uri, text, "first", text.index("return")), "newName": "second"})
        self.assertEqual(response["error"]["code"], -32602)

    def test_rename_rejects_capture_of_imported_function_and_preserves_safe_uses(self):
        self.open("i32 imported(i32 value) { return value; }\n", "rename_capture_helper.ag")
        text = ("import rename_capture_helper;\n"
                "i32 before() { return imported(2); }\n"
                "i32 main() { i32 first = 1; return first + imported(2); }\n"
                "i32 after() { return imported(3); }\n")
        uri = self.open(text, "rename-capture-main.ag")
        first = self.at(uri, text, "first", text.index("return first"))
        capture = self.session.request("textDocument/rename", {**first, "newName": "imported"})
        self.assertIn("error", capture)
        self.assertEqual(capture["error"]["code"], -32602)

        renamed = self.session.result("textDocument/rename", {**first, "newName": "safe_local"})
        expected = [
            {"range": location(text, "first"), "newText": "safe_local"},
            {"range": location(text, "first", text.index("return first")), "newText": "safe_local"},
        ]
        self.assertEqual(renamed, {"changes": {uri: expected}})
        updated = apply_edits(text, renamed["changes"][uri])
        self.assertEqual(updated, text.replace("first", "safe_local"))
        self.assertEqual(updated.count("imported"), 3)

    def test_rename_to_imported_allows_predeclaration_and_outside_block_uses(self):
        self.open("i32 imported(i32 value) { return value; }\n", "rename_safe_helper.ag")
        text = ("import rename_safe_helper;\n"
                "i32 main() { i32 before = imported(1); { i32 first = 2; return first; } "
                "return imported(3); }\n")
        uri = self.open(text, "rename-capture-safe.ag")
        first = self.at(uri, text, "first")
        renamed = self.session.result("textDocument/rename", {**first, "newName": "imported"})
        expected = [
            {"range": location(text, "first"), "newText": "imported"},
            {"range": location(text, "first", text.index("return first")),
             "newText": "imported"},
        ]
        self.assertEqual(renamed, {"changes": {uri: expected}})
        updated = apply_edits(text, renamed["changes"][uri])
        self.assertEqual(updated, text.replace("first", "imported"))
        self.assertEqual(updated.count("imported("), 2)

    def test_generic_commas_comments_and_operators_do_not_shift_call_arguments(self):
        text = ("struct Pair<A, B> { A first; B second; }\n"
                "Pair<A, B> make<A, B>() { Pair<A, B> value; return value; }\n"
                "i32 consume(i32 first, i32 other) { return first + other; }\n"
                "i32 less(i32 left, i32 right) { return left < right ? left : right; }\n"
                "i32 shift(i32 value, i32 bits) { return value >> bits; }\n"
                "i32 main() {\n"
                " consume(make<Pair<i32, Pair<i32, i32>>, i32>() /* nested */ , 9);\n"
                " consume(make<void(i32, i32), [i32, i32]>() /* function and tuple types */, 9);\n"
                " consume(make<i32, i32>(), 9);\n"
                " consume(1 < 2 ? 3 : 4, 9);\n"
                " consume(8 >> 1, 9);\n"
                " return 0;\n}\n")
        uri = self.open(text, "generic-call-arguments.ag")
        document = {"textDocument": {"uri": uri}}
        hints = self.session.result("textDocument/inlayHint", {**document, "range": {
            "start": position(text, 0), "end": position(text, len(text))}})
        arguments = ("make<Pair<i32, Pair<i32, i32>>, i32>()",
                     "make<void(i32, i32), [i32, i32]>()",
                     "make<i32, i32>()", "1 < 2 ? 3 : 4", "8 >> 1")
        for argument in arguments:
            start = text.index(argument)
            probes = [(start + len(argument), 0), (text.index("9);", start), 1)]
            if argument.startswith("make<"):
                probes.append((text.index(",", start) + 1, 0))
            for offset, active in probes:
                with self.subTest(argument=argument, signature_position=position(text, offset)):
                    signature = self.session.result("textDocument/signatureHelp", {
                        **document, "position": position(text, offset)})
                    self.assertEqual(signature["activeParameter"], active)
                    self.assertEqual(signature["signatures"][0]["label"],
                                     "i32 consume(i32 first, i32 other)")

        expected = []
        for marker in arguments:
            start = text.index(marker)
            expected.append({"position": position(text, start), "kind": 2,
                             "paddingRight": True, "label": "first:"})
        for at in [match for match in range(len(text)) if text.startswith("9);", match)]:
            expected.append({"position": position(text, at), "kind": 2,
                             "paddingRight": True, "label": "other:"})
        self.assertCountEqual(hints, expected)

    def test_watched_files_refresh_closed_imports(self):
        text = "import helper;\ni32 main() { return answer(42); }\n"
        uri = self.open(text)
        params = self.at(uri, text, "answer")
        helper = self.root / "helper.ag"
        helper.write_text("// moved\n// again\ni32 answer(i32 value) { return value; }\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": helper.as_uri(), "type": 2}]})
        self.assertEqual(self.session.result("textDocument/definition", params)["range"]["start"]["line"], 2)
        helper.unlink()
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": helper.as_uri(), "type": 3}]})
        self.assertIsNone(self.session.result("textDocument/definition", params))

    def test_selective_import_alias_has_independent_rename_identity(self):
        text = "import helper { answer as calculate };\ni32 main() { return calculate(42); }\n"
        uri = self.open(text)
        params = self.at(uri, text, "calculate", text.index("return"))
        definition = self.session.result("textDocument/definition", params)
        self.assertEqual(definition["uri"], (self.root / "helper.ag").as_uri())
        edit = self.session.result("textDocument/rename", {**params, "newName": "compute"})
        self.assertEqual(set(edit["changes"]), {uri})
        self.assertEqual(len(edit["changes"][uri]), 2)
        signature = self.session.result("textDocument/signatureHelp", {"textDocument": {"uri": uri}, "position": position(text, text.index("42"))})
        self.assertEqual(signature["signatures"][0]["parameters"][0]["label"], "i32 value")

    def test_refactorings_refuse_edits_that_change_the_program(self):
        def refused(uri, text, name, new, start=0):
            response = self.session.request("textDocument/rename", {**self.at(uri, text, name, start), "newName": new})
            self.assertEqual(response.get("error", {}).get("code"), -32602, (name, new, response))
        # An import alias cannot take a name the file already uses.
        text = ("import helper { answer as calculate };\n"
                "i32 main() { i32 count = 1; return calculate(count); }\n")
        refused(self.open(text), text, "calculate", "count", text.index("return"))
        # A member may exist in another file that extends the type.
        (self.root / "shape.ag").write_text("struct Shape { i32 side; }\nimpl Shape { i32 area(&self) { return self.side; } }\n")
        (self.root / "extra.ag").write_text("import shape;\nimpl Shape { i32 size(&self) { return 2; } }\n")
        uri = (self.root / "shape.ag").as_uri()
        text = (self.root / "shape.ag").read_text()
        self.open(text, "shape.ag")
        refused(uri, text, "area", "size")
        # A trait outside the workspace fixes the names of its methods.
        with tempfile.TemporaryDirectory(prefix="silver-lsp-outside-") as outside:
            (Path(outside) / "std").mkdir()
            (Path(outside) / "std" / "shown.ag").write_text("trait Shown { i32 shown(&self); }\n")
            session = Session(self.binary, self.root, env={**self.clean_env(), "SILVER_SYSROOT": outside})
            self.addCleanup(session.close)
            session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
                "workspace": {"didChangeWatchedFiles": {"dynamicRegistration": True}}}})
            session.send("initialized", {})
            # The server watches files that are not open.
            asked = session.wait_notification("client/registerCapability")
            registration = asked["params"]["registrations"][0]
            self.assertEqual(registration["method"], "workspace/didChangeWatchedFiles")
            self.assertEqual([watcher["globPattern"] for watcher in registration["registerOptions"]["watchers"]],
                             ["**/*.ag", "**/silver.toml"])
            session.respond(asked["id"], None)
            text = "import std.shown;\nstruct Own {}\nimpl Shown for Own { i32 shown(&self) { return 1; } }\n"
            uri = self.open_in(session, text, "own.ag")
            response = session.request("textDocument/rename", {**self.at(uri, text, "shown", text.index("{ i32")), "newName": "print"})
            self.assertEqual(response.get("error", {}).get("code"), -32602, response)
        # Code that runs on a condition stays there, and a name must be free.
        text = ("bool touch() { return true; }\ni32 main() {\n    bool flag = false;\n    bool done = flag && touch();\n"
                "    i32 n = flag ? 1 + 1 : 2 + 2;\n    i32 plain = 3 + 3;\n    return n + plain;\n}\n")
        uri = self.open(text)
        def extract(expression, name):
            place = location(text, expression, text.index("done ="))
            return self.session.request("workspace/executeCommand", {
                "command": "silver.extractVariable", "arguments": [uri, place, name]})
        for expression, name in [("touch()", "touched"), ("1 + 1", "two"), ("2 + 2", "four"),
                                 ("3 + 3", "flag"), ("3 + 3", "return"), ("3 + 3", "")]:
            self.assertIn("error", extract(expression, name), (expression, name))
        self.assertIn("result", extract("3 + 3", "six"))

    def test_function_rename_and_references_exclude_import_module_paths(self):
        package = self.root / "pkg"
        package.mkdir()
        (package / "helper.ag").write_text("i32 answer(i32 value) { return value; }\n")
        for index, imported in enumerate(("helper", "pkg.helper", "pkg.helper { answer as calculate }")):
            text = f"import {imported};\ni32 helper() {{ return 1; }}\ni32 main() {{ return helper(); }}\n"
            uri = self.open(text, f"rename-path-{index}.ag")
            target = self.at(uri, text, "helper", text.index("i32 helper"))
            ranges = [location(text, "helper", text.index("i32 helper")),
                      location(text, "helper", text.index("return helper"))]
            with self.subTest(imported=imported, operation="references"):
                self.assertEqual(self.session.result("textDocument/references", {
                    **target, "context": {"includeDeclaration": True}}),
                    [{"uri": uri, "range": span} for span in ranges])
            with self.subTest(imported=imported, operation="rename"):
                renamed = self.session.result("textDocument/rename", {**target, "newName": "local_helper"})
                self.assertEqual(renamed, {"changes": {uri: [
                    {"range": span, "newText": "local_helper"} for span in ranges]}})
            with self.subTest(imported=imported, operation="module-references"):
                self.assertEqual(self.session.result("textDocument/references", {
                    **self.at(uri, text, "helper"), "context": {"includeDeclaration": True}}), [])

    def test_grouped_import_alias_rename_preserves_dotted_module_path(self):
        package = self.root / "pkg"
        package.mkdir()
        module = "i32 answer(i32 value) { return value; }\ni32 extra() { return 2; }\n"
        (package / "helper.ag").write_text(module)
        text = ("import pkg.helper { answer as calculate, extra };\n"
                "i32 helper() { return 1; }\ni32 main() { return calculate(helper()) + extra(); }\n")
        uri = self.open(text)
        for start in (0, text.index("return calculate")):
            with self.subTest(start=start):
                target = self.at(uri, text, "calculate", start)
                self.assertEqual(self.session.result("textDocument/definition", target), {
                    "uri": (package / "helper.ag").as_uri(), "range": location(module, "answer")})
                renamed = self.session.result("textDocument/rename", {**target, "newName": "compute"})
                self.assertEqual(renamed, {"changes": {uri: [
                    {"range": location(text, "calculate", at), "newText": "compute"}
                    for at in (0, text.index("return calculate"))]}})
                self.assertEqual(apply_edits(text, renamed["changes"][uri]), text.replace("calculate", "compute"))

    def test_type_qualified_enum_dot_calls_navigate_and_rename(self):
        model = "enum Choice { First(i32); Second(i32); }\ntype ChoiceAlias = Choice;\n"
        calls = ("Choice direct() { return Choice.First(1); }\n"
                 "Choice alias() { return ChoiceAlias.First(3); }\n")
        for imported in (False, True):
            model_uri = self.open(model, "choice.ag") if imported else None
            text = ("import choice;\n" if imported else model) + calls
            uri = self.open(text, "imported-choice.ag" if imported else "local-choice.ag")
            declaration_uri = model_uri or uri
            declaration_text = model if imported else text
            declaration = {"uri": declaration_uri, "range": location(declaration_text, "First")}
            expected = {declaration_uri: [{"range": declaration["range"], "newText": "Initial"}]}
            for call in ("Choice.First", "ChoiceAlias.First"):
                at = text.index(call) + len(call) - len("First")
                expected.setdefault(uri, []).append({"range": location(text, "First", at), "newText": "Initial"})
                with self.subTest(imported=imported, call=call):
                    target = self.at(uri, text, "First", at)
                    self.assertEqual(self.session.result("textDocument/definition", target), declaration)
                    self.assertEqual(self.session.result("textDocument/prepareRename", target)["range"], location(text, "First", at))
            with self.subTest(imported=imported, operation="rename"):
                renamed = self.session.result("textDocument/rename", {
                    **self.at(declaration_uri, declaration_text, "First"), "newName": "Initial"})
                self.assertEqual(renamed, {"changes": expected})
            self.session.send("textDocument/didClose", {"textDocument": {"uri": uri}})

    def test_type_qualified_static_dot_calls_preserve_value_receiver_targets(self):
        model = ("struct Type { i32 value; }\n"
                 "impl Type { Type make(i32 value) { Type result; result.value = value; return result; }\n"
                 " i32 read(&self) { return self.value; } }\ntype TypeAlias = Type;\n")
        model_uri = self.open(model, "factory.ag")
        text = ("import factory;\nType direct() { return Type.make(1); }\n"
                "Type alias() { return TypeAlias.make(3); }\n"
                "i32 read_value(Type value) { return value.read(); }\n")
        uri = self.open(text)
        ranges = []
        for call in ("Type.make", "TypeAlias.make"):
            at = text.index(call) + len(call) - len("make")
            ranges.append(location(text, "make", at))
            with self.subTest(call=call):
                target = self.at(uri, text, "make", at)
                self.assertEqual(self.session.result("textDocument/definition", target), {
                    "uri": model_uri, "range": location(model, "make")})
                renamed = self.session.result("textDocument/rename", {**target, "newName": "create"})
                self.assertEqual(apply_edits(model, renamed["changes"][model_uri]), model.replace("make", "create"))
        with self.subTest(operation="rename"):
            self.assertEqual(self.session.result("textDocument/rename", {
                **self.at(model_uri, model, "make"), "newName": "create"}), {"changes": {
                    model_uri: [{"range": location(model, "make"), "newText": "create"}],
                    uri: [{"range": span, "newText": "create"} for span in ranges]}})
        target = self.at(uri, text, "read", text.index("value.read"))
        self.assertEqual(self.session.result("textDocument/definition", target), {
            "uri": model_uri, "range": location(model, "read")})
        self.assertEqual(self.session.result("textDocument/rename", {**target, "newName": "fetch"}), {"changes": {
            model_uri: [{"range": location(model, "read"), "newText": "fetch"}],
            uri: [{"range": location(text, "read", text.index("value.read")), "newText": "fetch"}]}})

    def test_dot_receivers_follow_alias_context_without_guessing_value_types(self):
        model = ("struct Remote { i32 value; }\n"
                 "impl Remote { i32 read(&self) { return self.value; } }\n"
                 "type RemoteAlias = Remote;\ntype CycleA = CycleB;\ntype CycleB = CycleA;\n"
                 "Remote produce() { Remote value; return value; }\n")
        model_uri = self.open(model, "receiver_model.ag")
        text = ("import receiver_model { RemoteAlias as Selected, CycleA, produce };\n"
                "struct Other { i32 value; }\ntype Remote = Other;\n"
                "i32 valid(Selected value) { return value.read(); }\n"
                "i32 shadow(i32 Selected) { return Selected.read(); }\n"
                "i32 invalid(CycleA cycle) { return cycle.read() + missing.read() + produce.read(); }\n")
        uri = self.open(text)
        self.assertEqual(self.session.result("textDocument/definition", self.at(uri, text, "read")), {
            "uri": model_uri, "range": location(model, "read")})
        for receiver in ("Selected", "cycle", "missing", "produce"):
            with self.subTest(receiver=receiver):
                at = text.index(receiver + ".read") + len(receiver) + 1
                self.assertIsNone(self.session.result("textDocument/definition", self.at(uri, text, "read", at)))
                completions = self.session.result("textDocument/completion", {
                    "textDocument": {"uri": uri}, "position": position(text, at)})
                self.assertNotIn("read", {item["label"] for item in completions["items"]})

    def test_imported_primitive_members_and_types_shadowed_by_value_names(self):
        model = ("struct Item { i32 field; }\n"
                 "impl i32 { i32 twice(&self) { return *self * 2; } }\n")
        model_uri = self.open(model, "receiver_types.ag")
        text = "import receiver_types;\ni32 read(Item Item, i32 x) { return Item.field + x.twice(); }\n"
        uri = self.open(text)
        self.assertEqual(self.session.result("textDocument/typeDefinition", self.at(uri, text, "Item.field")), {
            "uri": model_uri, "range": location(model, "Item")})
        for receiver, member in (("Item", "field"), ("x", "twice")):
            with self.subTest(member=member):
                target = self.at(uri, text, member)
                self.assertEqual(self.session.result("textDocument/definition", target), {
                    "uri": model_uri, "range": location(model, member)})
                self.assertEqual(self.session.result("textDocument/references", {
                    **target, "context": {"includeDeclaration": False}}), [{
                        "uri": uri, "range": location(text, member)}])
                self.assertEqual(self.session.result("textDocument/rename", {
                    **target, "newName": "renamed"}), {"changes": {
                        model_uri: [{"range": location(model, member), "newText": "renamed"}],
                        uri: [{"range": location(text, member), "newText": "renamed"}]}})
                at = text.index(receiver + "." + member) + len(receiver) + 1
                completions = self.session.result("textDocument/completion", {
                    "textDocument": {"uri": uri}, "position": position(text, at)})
                self.assertIn(member, {item["label"] for item in completions["items"]})

    def test_generics_and_private_import_visibility(self):
        (self.root / "helper.ag").write_text("private i32 hidden() { return 1; }\ni32 answer(i32 value) { return value; }\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": (self.root / "helper.ag").as_uri(), "type": 2}]})
        text = "import helper;\nT identity<T>(T value) { return value; }\ni32 main() { return hidden(); }\n"
        uri = self.open(text)
        definition = self.session.result("textDocument/definition", self.at(uri, text, "T value"))
        self.assertEqual(definition["range"], location(text, "T", text.index("<")))
        self.assertEqual(self.session.result("textDocument/definition", self.at(uri, text, "T identity"))["range"], definition["range"])
        self.assertIsNone(self.session.result("textDocument/definition", self.at(uri, text, "hidden")))
        completions = self.session.result("textDocument/completion", self.at(uri, text, "hidden"))
        self.assertNotIn("hidden", {item["label"] for item in completions["items"]})

    def test_protocol_errors_and_string_request_ids(self):
        self.assertEqual(self.session.request("unknown/request", {})["error"]["code"], -32601)
        self.assertEqual(self.session.request("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})["error"]["code"], -32600)
        text = "i32 main() { return 0; }\n"
        uri = self.open(text)
        # The background check's publish would otherwise interleave with the raw reads below.
        self.session.published(uri, 1)
        self.session.send("textDocument/hover", self.at(uri, text, "main"), "request-string-id")
        response = self.session.messages.get(timeout=10)
        self.assertEqual(response["id"], "request-string-id")
        self.assertIn("main", response["result"]["contents"]["value"])
        self.session.send_raw(b'{"jsonrpc":')
        self.assertEqual(self.session.messages.get(timeout=10)["error"]["code"], -32700)
        self.session.send_raw(b'{"jsonrpc":"1.0","id":3,"method":"initialized"}')
        self.assertEqual(self.session.messages.get(timeout=10)["error"]["code"], -32600)
        invalid = self.at(uri, text, "main")
        invalid["position"]["character"] = 4.5
        self.assertEqual(self.session.request("textDocument/hover", invalid)["error"]["code"], -32602)

    def test_jsonrpc_params_must_be_structured_and_invalid_shutdown_does_not_stop_server(self):
        for value in [False, True, 42, "invalid", None]:
            with self.subTest(params=value):
                self.session.send_raw(json.dumps({"jsonrpc": "2.0", "id": "invalid-shutdown",
                                                 "method": "shutdown", "params": value}).encode())
                response = self.session.messages.get(timeout=10)
                self.assertEqual(response["error"]["code"], -32600)
                self.assertIsNone(response["id"])
                self.assertEqual(self.session.request("unknown/request", {})["error"]["code"], -32601)
        self.assertEqual(self.session.request("unknown/request", [1, False])["error"]["code"], -32601)
        self.assertIsNone(self.session.result("shutdown"))
        self.session.send("exit")
        self.assertEqual(self.session.process.wait(timeout=10), 0)

    def test_formatting_preserves_multiline_tokens_and_utf16_range(self):
        text = 'i32 main() { str text = "😀"; return 0; }  '
        uri = self.open(text)
        edits = self.session.result("textDocument/formatting", {"textDocument": {"uri": uri}, "options": {"tabSize": 4, "insertSpaces": True}})
        expected = 'i32 main() {\n    str text = "😀";\n    return 0;\n}\n'
        self.assertEqual(edits, [{"range": {"start": position(text, 0), "end": position(text, len(text))}, "newText": expected}])
        multiline = 'i32 main() { str text = "first  \n\n\nlast"; return 0; }\n'
        uri = self.open(multiline, "multiline.ag")
        params = {"textDocument": {"uri": uri}, "options": {"tabSize": 4, "insertSpaces": True}}
        formatted = apply_edits(multiline, self.session.result("textDocument/formatting", params))
        self.assertEqual(formatted, 'i32 main() {\n    str text = "first  \n\n\nlast";\n    return 0;\n}\n')
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": formatted}]})
        self.assertEqual(self.session.result("textDocument/formatting", params), [])

    def test_formatting_options_ranges_comments_and_incomplete_code(self):
        text = 'i32 first(){/* keep  \n  comment */return 1;}\r\ni32 second(){return 2;}\r\n'
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}, "options": {"tabSize": 2, "insertSpaces": True}}
        selection = {"start": position(text, 0), "end": position(text, text.index("i32 second"))}
        edits = self.session.result("textDocument/rangeFormatting", dict(params, range=selection))
        self.assertTrue(edits)
        for edit in edits:
            self.assertGreaterEqual((edit["range"]["start"]["line"], edit["range"]["start"]["character"]), (0, 0))
            self.assertLessEqual((edit["range"]["end"]["line"], edit["range"]["end"]["character"]), (2, 0))
        formatted = apply_edits(text, edits)
        self.assertEqual(formatted, 'i32 first() {\r\n  /* keep  \n  comment */ return 1;\r\n}\r\ni32 second(){return 2;}\r\n')
        tabs = self.session.result("textDocument/formatting", dict(params, options={"tabSize": 4, "insertSpaces": False}))
        self.assertIn('\r\n\treturn 2;\r\n', apply_edits(text, tabs))
        self.assertEqual(self.session.request("textDocument/formatting", dict(params, options={"tabSize": 0, "insertSpaces": True}))["error"]["code"], -32602)
        uri = self.open('i32 main(){return 0;}', "no-newline.ag")
        params["textDocument"]["uri"] = uri
        params["options"]["insertFinalNewline"] = False
        self.assertEqual(apply_edits('i32 main(){return 0;}', self.session.result("textDocument/formatting", params)), 'i32 main() {\n  return 0;\n}')
        uri = self.open('i32 main() {\nreturn 0;\n', "incomplete-format.ag")
        params["textDocument"]["uri"] = uri
        self.assertEqual(self.session.result("textDocument/formatting", params), [])
        detached = '/// Detached documentation.\n\ni32 main(){return 0;}'
        uri = self.open(detached, "detached-docs.ag")
        params["textDocument"]["uri"] = uri
        self.assertNotIn("Detached documentation", self.session.result("textDocument/hover", self.at(uri, detached, "main"))["contents"]["value"])
        formatted = apply_edits(detached, self.session.result("textDocument/formatting", params))
        self.assertEqual(formatted, '/// Detached documentation.\n\ni32 main() {\n  return 0;\n}')
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": formatted}]})
        self.assertNotIn("Detached documentation", self.session.result("textDocument/hover", self.at(uri, formatted, "main"))["contents"]["value"])

    def test_multi_range_formatting_merges_selections_and_validates_every_utf16_range(self):
        self.assertTrue(self.capabilities["documentRangeFormattingProvider"]["rangesSupport"])
        text = 'i32 first(){return 1;}\r\ni32 middle(){return 2;}\r\ni32 last(){str s="😀";return 3;}\r\n'
        uri = self.open(text)
        first = {"start": position(text, 0), "end": position(text, text.index("i32 middle"))}
        last = {"start": position(text, text.index("i32 last")), "end": position(text, len(text))}
        params = {"textDocument": {"uri": uri}, "options": {"tabSize": 2, "insertSpaces": True}, "ranges": [last, first, first]}
        edits = self.session.result("textDocument/rangesFormatting", params)
        self.assertEqual(apply_edits(text, edits), 'i32 first() {\r\n  return 1;\r\n}\r\ni32 middle(){return 2;}\r\ni32 last() {\r\n  str s = "😀";\r\n  return 3;\r\n}\r\n')
        self.assertEqual(edits, self.session.result("textDocument/rangesFormatting", dict(params, ranges=[first, last])))
        self.assertEqual(self.session.result("textDocument/rangesFormatting", dict(params, ranges=[])), [])
        split = position(text, text.index("😀")); split["character"] += 1
        invalid = self.session.request("textDocument/rangesFormatting", dict(params, ranges=[first, {"start": split, "end": split}]))
        self.assertEqual(invalid["error"]["code"], -32602)
        self.assertEqual(self.session.result("textDocument/hover", self.at(uri, text, "first"))["range"], location(text, "first"))
        indented = 'i32 first() {\r\n      return 1;\r\n}\r\n'
        uri = self.open(indented, "adjacent-ranges.ag")
        middle = {"line": 1, "character": 4}
        params.update(textDocument={"uri": uri}, ranges=[{"start": position(indented, 0), "end": middle},
            {"start": middle, "end": position(indented, len(indented))}])
        self.assertEqual(apply_edits(indented, self.session.result("textDocument/rangesFormatting", params)), 'i32 first() {\r\n  return 1;\r\n}\r\n')

    def test_will_save_wait_until_formats_document(self):
        text = "i32 main(){\nreturn 1;\n}\n"
        uri = self.open(text)
        edits = self.session.result("textDocument/willSaveWaitUntil",
                                    {"textDocument": {"uri": uri}, "reason": 1})
        self.assertEqual(apply_edits(text, edits), "i32 main() {\n    return 1;\n}\n")
        # A document that is already formatted needs no save-time edits.
        clean = "i32 main() {\n    return 1;\n}\n"
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": clean}]})
        self.assertEqual(self.session.result("textDocument/willSaveWaitUntil",
                                             {"textDocument": {"uri": uri}, "reason": 2}), [])

    def test_will_save_wait_until_rejects_invalid_parameters(self):
        response = self.session.request("textDocument/willSaveWaitUntil", {"reason": 1})
        self.assertEqual(response["error"]["code"], -32602)

    def test_on_type_formatting_indents_and_dedents_without_touching_literals(self):
        text = 'i32 main() {\nreturn 0;\n    }\n'
        uri = self.open(text)
        params = {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 9}, "ch": ";", "options": {"tabSize": 2, "insertSpaces": True}}
        edits = self.session.result("textDocument/onTypeFormatting", params)
        self.assertEqual(apply_edits(text, edits), 'i32 main() {\n  return 0;\n    }\n')
        params.update(position={"line": 2, "character": 5}, ch="}")
        self.assertEqual(apply_edits(text, self.session.result("textDocument/onTypeFormatting", params)), 'i32 main() {\nreturn 0;\n}\n')
        uri = self.open('i32 main() {\nstr s = "first\n  last";\n}', "literal-indent.ag")
        params.update(textDocument={"uri": uri}, position={"line": 2, "character": 3}, ch="\n")
        self.assertEqual(self.session.result("textDocument/onTypeFormatting", params), [])
        uri = self.open('i32 main() {\nstr s = "first\n  ', "incomplete-literal.ag")
        params.update(textDocument={"uri": uri}, position={"line": 2, "character": 2}, ch="\n")
        self.assertEqual(self.session.result("textDocument/onTypeFormatting", params), [])
        uri = self.open('i32 main() {\n', "typing.ag")
        params.update(textDocument={"uri": uri}, position={"line": 1, "character": 0}, ch="\n")
        self.assertEqual(apply_edits('i32 main() {\n', self.session.result("textDocument/onTypeFormatting", params)), 'i32 main() {\n  ')

    def test_disk_sources_reject_invalid_encoding_without_exposing_truncated_symbols(self):
        for name, content in [("invalid-utf8.ag", b'i32 leaked() { return 0; } //\xff'),
                              ("invalid-nul.ag", b'i32 leaked() { return 0; }\x00i32 hidden(){}')]:
            path = self.root / name
            path.write_bytes(content)
            reply = self.session.request("textDocument/documentSymbol", {"textDocument": {"uri": path.as_uri()}})
            self.assertEqual(reply["error"]["code"], -32602)
        text = 'i32 restored() { return 1; }'
        path = self.root / "restored.ag"
        path.write_text(text)
        uri = self.open(text, path.name)
        self.assertIsNotNone(self.session.result("textDocument/hover", self.at(uri, text, "restored")))
        path.write_bytes(b'i32 leaked() {} //\xf0')
        self.session.send("textDocument/didClose", {"textDocument": {"uri": uri}})
        reply = self.session.request("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(reply["error"]["code"], -32602)
        path.write_text(text)
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": uri, "type": 2}]})
        self.assertIsNotNone(self.session.result("textDocument/hover", self.at(uri, text, "restored")))

    def test_installed_sysroot_source_import(self):
        with tempfile.TemporaryDirectory(prefix="silver-lsp-review-sysroot-") as directory:
            sysroot = Path(directory)
            standard = sysroot / "include" / "silver" / "std"
            standard.mkdir(parents=True)
            source = standard / "sample.ag"
            source.write_text("i32 system_answer() { return 42; }\n")
            session = Session(self.binary, self.root, env=os.environ | {"SILVER_SYSROOT": str(sysroot)})
            try:
                session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
                session.send("initialized", {})
                text = "import std.sample;\ri32 main() { return system_answer(); }\r"
                uri = (self.root / "system.ag").as_uri()
                session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
                session.result("workspace/symbol", {"query": "system_answer"})
                definition = session.result("textDocument/definition", self.at(uri, text, "system_answer"))
                self.assertEqual(definition["uri"], source.as_uri())
                self.assertIn("i32 main", session.result("textDocument/hover", self.at(uri, text, "main"))["contents"]["value"])
            finally:
                session.close()
        if self.stdlib_root is not None:
            environment = os.environ.copy()
            environment.pop("SILVER_SYSROOT", None)
            session = Session(self.binary, self.root, env=environment)
            try:
                session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
                session.send("initialized", {})
                text = "import std.string;\ni32 main() { String message = String.new(); return 0; }\n"
                uri = (self.root / "installed.ag").as_uri()
                session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
                session.result("workspace/symbol", {"query": "String"})
                definition = session.result("textDocument/definition", self.at(uri, text, "String message"))
                self.assertEqual(definition["uri"], (self.stdlib_root / "string.ag").as_uri())
            finally:
                session.close()

    def test_counter_scope_does_not_escape_loop(self):
        text = "i32 main() { i32 i = 8; for (i32 i = 0; i < 2; i += 1) { @println(\"{}\", i); } return i; }\n"
        uri = self.open(text)
        params = self.at(uri, text, "i;", text.index("return"))
        self.assertEqual(self.session.result("textDocument/definition", params)["range"], location(text, "i", text.index("i = 8")))
        refs = self.session.result("textDocument/references", {**params, "context": {"includeDeclaration": True}})
        self.assertEqual(len(refs), 2)

    def test_cancelled_index_request_and_bounded_pipeline(self):
        # The cancelled request must not consume the whole workspace before a
        # later document request can run. Reusing an ID must not inherit a cancel.
        for index in range(160):
            (self.root / f"bulk{index}.ag").write_text("\n".join(
                f"i32 symbol{index}_{item}() {{ return {item}; }}" for item in range(24)))
        session = Session(self.binary, self.root)
        try:
            session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
            session.send("initialized", {})
            messages = [
                {"jsonrpc": "2.0", "id": "cancel-me", "method": "workspace/symbol", "params": {"query": "symbol"}},
                {"jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": "cancel-me"}},
            ]
            frames = []
            for message in messages:
                body = json.dumps(message).encode()
                frames.append(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
            session.process.stdin.write(b"".join(frames))
            session.process.stdin.flush()
            self.assertEqual(session.wait_response("cancel-me")["error"]["code"], -32800)
            session.send("textDocument/hover", {
                "textDocument": {"uri": (self.root / "helper.ag").as_uri()},
                "position": {"line": 1, "character": 5},
            }, "cancel-me")
            self.assertIn("The answer.", session.wait_response("cancel-me")["result"]["contents"]["value"])
            for index in range(96):
                session.send("textDocument/documentSymbol", {"textDocument": {"uri": (self.root / "helper.ag").as_uri()}}, f"pipeline-{index}")
            for index in range(96):
                self.assertEqual(session.wait_response(f"pipeline-{index}")["result"][0]["name"], "answer")
            # A late/unknown cancel must not accumulate a cancelled-ID cache.
            session.send("$/cancelRequest", {"id": "future"})
            session.send("textDocument/documentSymbol", {"textDocument": {"uri": (self.root / "helper.ag").as_uri()}}, "future")
            self.assertEqual(session.wait_response("future")["result"][0]["name"], "answer")
        finally:
            session.close()

    def test_exit_stops_reader_with_incomplete_following_frame(self):
        session = Session(self.binary, self.root)
        try:
            session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
            session.result("shutdown")
            body = json.dumps({"jsonrpc": "2.0", "method": "exit"}).encode()
            # Queue both frames before a fast server can exit.
            session.process.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body
                                        + b"Content-Length: 100\r\n\r\n{")
            session.process.stdin.flush()
            session.process.wait(timeout=5)
            self.assertEqual(session.process.returncode, 0)
        finally:
            session.close()

    def test_stdio_eof_drains_pipelined_lifecycle_responses(self):
        for iteration in range(32):
            with self.subTest(iteration=iteration):
                messages = [
                    {"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {
                        "processId": None, "rootUri": self.root.as_uri(), "capabilities": {}}},
                    {"jsonrpc": "2.0", "method": "initialized", "params": {}},
                    {"jsonrpc": "2.0", "id": 2, "method": "shutdown", "params": {}},
                ]
                if iteration % 2 == 0:
                    messages.append({"jsonrpc": "2.0", "method": "exit"})
                payload = b"".join(
                    f"Content-Length: {len(body)}\r\n\r\n".encode() + body
                    for body in (json.dumps(message).encode() for message in messages)
                )
                completed = subprocess.run([str(self.binary)], cwd=self.root, input=payload,
                                           stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=10)
                self.assertEqual(completed.returncode, 0, completed.stderr.decode(errors="replace"))
                offset = 0
                responses = []
                while offset < len(completed.stdout):
                    header_end = completed.stdout.find(b"\r\n\r\n", offset)
                    self.assertGreaterEqual(header_end, 0, completed.stdout[offset:])
                    headers = completed.stdout[offset:header_end].decode("ascii").split("\r\n")
                    length = int(next(line.split(":", 1)[1] for line in headers
                                      if line.lower().startswith("content-length:")))
                    body_start = header_end + 4
                    body_end = body_start + length
                    self.assertLessEqual(body_end, len(completed.stdout))
                    responses.append(json.loads(completed.stdout[body_start:body_end]))
                    offset = body_end
                self.assertEqual([message["id"] for message in responses], [1, 2])
                self.assertNotIn("error", responses[0], responses)
                self.assertEqual(responses[1], {"jsonrpc": "2.0", "id": 2, "result": None})

    def test_diagnostics_invalidate_dependents_after_background_checks(self):
        main = "import helper;\ni32 main() { return answer(1); }\n"
        main_uri = self.open(main)
        unrelated = self.open("i32 separate() { return 2; }\n", "separate.ag")
        helper_text = "i32 answer(i32 value) { return value; }\n"
        helper_uri = self.open(helper_text, "helper.ag")
        for opened in (main_uri, unrelated, helper_uri):
            self.session.published(opened, 1)
        self.session.send("textDocument/didChange", {"textDocument": {"uri": helper_uri, "version": 2},
                          "contentChanges": [{"text": helper_text.replace("answer", "renamed")} ]})
        # Checks run in the background: the edited file and its dependent are
        # published again, and the dependent now reports the missing function.
        self.assertEqual(self.session.published(helper_uri, 2)["diagnostics"], [])
        report = self.session.published(main_uri, accept=lambda report: bool(report["diagnostics"]))
        self.assertTrue(any("answer" in item["message"] for item in report["diagnostics"]))
        self.assertEqual(self.session.diagnostics[unrelated]["diagnostics"], [])

    def test_type_declaration_and_implementation_navigation(self):
        model = ("trait Measure { i32 size(&self); }\n"
                 "struct Shape { i32 side; }\n"
                 "type Alias = Shape;\n"
                 "impl Measure for Shape { i32 size(&self) { return self.side; } }\n")
        model_uri = self.open(model, "model.ag")
        other = "import model;\nstruct Other { i32 side; }\nimpl Measure for Other { i32 size(&self) { return self.side; } }\n"
        other_uri = self.open(other, "implementation.ag")
        text = "import model;\ni32 main() { Shape shape; Alias alias; return shape.size(); }\n"
        uri = self.open(text)
        actual_type = self.session.result("textDocument/typeDefinition", self.at(uri, text, "shape.size"))
        self.assertEqual(actual_type, {"uri": model_uri, "range": location(model, "Shape")})
        alias_type = self.session.result("textDocument/typeDefinition", self.at(uri, text, "alias;"))
        self.assertEqual(alias_type, {"uri": model_uri, "range": location(model, "Alias")})
        underlying = self.session.result("textDocument/typeDefinition", self.at(model_uri, model, "Alias"))
        self.assertEqual(underlying, actual_type)
        declaration = self.session.result("textDocument/declaration", self.at(uri, text, "size"))
        self.assertEqual(declaration, {"uri": model_uri, "range": location(model, "size")})
        implemented_method = location(model, "size", model.index("impl"))
        definition = self.session.result("textDocument/definition", self.at(uri, text, "size"))
        self.assertEqual(definition, {"uri": model_uri, "range": implemented_method})
        implementations = self.session.result("textDocument/implementation", self.at(model_uri, model, "size"))
        self.assertCountEqual(implementations, [
            {"uri": model_uri, "range": implemented_method},
            {"uri": other_uri, "range": location(other, "size")},
        ])
        types = self.session.result("textDocument/implementation", self.at(model_uri, model, "Measure"))
        self.assertCountEqual(types, [
            {"uri": model_uri, "range": location(model, "Shape", model.index("impl"))},
            {"uri": other_uri, "range": location(other, "Other", other.index("impl"))},
        ])
        shape_impls = self.session.result("textDocument/implementation", self.at(model_uri, model, "Shape"))
        self.assertEqual(shape_impls, [{"uri": model_uri, "range": location(model, "Shape", model.index("impl"))}])
        unknown = self.session.result("textDocument/typeDefinition", self.at(uri, text, "main"))
        self.assertIsNone(unknown)  # Builtin i32 has no source type declaration.

    def test_ambiguous_methods_do_not_choose_an_arbitrary_implementation(self):
        text = ("trait First { i32 read(&self); }\ntrait Second { i32 read(&self); }\nstruct Value {}\n"
                "impl First for Value { i32 read(&self) { return 1; } }\n"
                "impl Second for Value { i32 read(&self) { return 2; } }\n"
                "i32 main() { Value value; return value.read(); }\n")
        uri = self.open(text)
        params = self.at(uri, text, "read", text.index("return value"))
        self.assertIsNone(self.session.result("textDocument/definition", params))
        self.assertIsNone(self.session.result("textDocument/declaration", params))
        self.assertEqual(self.session.result("textDocument/implementation", params), [])
        rename = self.session.request("textDocument/rename", {**self.at(uri, text, "read"), "newName": "fetch"})
        self.assertEqual(rename["error"]["code"], -32602)

    def test_new_unsaved_module_participates_in_import_resolution(self):
        text = "import unsaved;\ni32 main() { return fresh(1); }\n"
        uri = self.open(text)
        self.assertTrue(self.session.published(uri, 1)["diagnostics"])
        module = "i32 fresh(i32 value) { return value; }\n"
        imported = self.open(module, "unsaved.ag")
        params = self.at(uri, text, "fresh")
        self.assertEqual(self.session.result("textDocument/definition", params),
                         {"uri": imported, "range": location(module, "fresh")})
        # The new module changes the import closure, so the importer is checked again.
        self.assertEqual(self.session.published(uri, accept=lambda report: not report["diagnostics"])["diagnostics"], [])
        self.session.send("textDocument/didClose", {"textDocument": {"uri": imported}})
        self.assertIsNone(self.session.result("textDocument/definition", params))
        self.assertTrue(self.session.published(uri, accept=lambda report: bool(report["diagnostics"]))["diagnostics"])

    def test_nearer_unsaved_import_rebinds_cached_direct_transitive_and_unused_origins(self):
        sub = self.root / "sub"
        sub.mkdir()
        root_module = ("/// Root answer.\ni32 answer(i32 value) { return value; }\n"
                       "i32 root_only() { return 1; }\n")
        (self.root / "helper.ag").write_text(root_module)
        consumer = "import helper;\ni32 consumer() { return answer(7) + root_only(); }\n"
        indirect = "import consumer;\ni32 indirect() { return answer(8) + root_only(); }\n"
        unused = "import helper;\ni32 untouched() { return 0; }\n"
        for name, text in (("consumer.ag", consumer), ("indirect.ag", indirect), ("unused.ag", unused)):
            (sub / name).write_text(text)
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        capabilities = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}, "semanticTokens": semantic_capability()}}})["capabilities"]
        session.send("initialized", {})
        near_uri = (sub / "helper.ag").as_uri()
        overlay = "/// Near answer.\ni32 answer = 9;\n"
        previous_reports = {}
        previous_tokens = {}
        for stage, module_uri, module, kind, marker in (
                ("disk", (self.root / "helper.ag").as_uri(), root_module, "function", "Root answer."),
                ("open", near_uri, overlay, "variable", "Near answer."),
                ("close", (self.root / "helper.ag").as_uri(), root_module, "function", "Root answer.")):
            if stage == "open":
                session.send("textDocument/didOpen", {"textDocument": {
                    "uri": near_uri, "languageId": "silver", "version": 1, "text": overlay}})
            elif stage == "close":
                session.send("textDocument/didClose", {"textDocument": {"uri": near_uri}})
            for name, text in (("consumer.ag", consumer), ("indirect.ag", indirect)):
                uri = (sub / name).as_uri()
                document = {"textDocument": {"uri": uri}}
                target = self.at(uri, text, "answer")
                with self.subTest(stage=stage, name=name, operation="definition"):
                    self.assertEqual(session.result("textDocument/definition", target), {
                        "uri": module_uri, "range": location(module, "answer", module.index("i32 answer"))})
                with self.subTest(stage=stage, name=name, operation="hover"):
                    self.assertIn(marker, session.result("textDocument/hover", target)["contents"]["value"])
                tokens = session.result("textDocument/semanticTokens/full", document)
                with self.subTest(stage=stage, name=name, operation="semantic"):
                    decoded = decode_tokens(tokens["data"], capabilities["semanticTokensProvider"]["legend"])
                    at = location(text, "answer")["start"]
                    self.assertIn((at["line"], at["character"], len("answer"), kind, ()), decoded)
                if uri in previous_tokens:
                    previous = previous_tokens[uri]
                    delta = session.result("textDocument/semanticTokens/full/delta", {
                        **document, "previousResultId": previous["resultId"]})
                    reconstructed = previous["data"][:]
                    for edit in reversed(delta["edits"]):
                        reconstructed[edit["start"]:edit["start"] + edit["deleteCount"]] = edit.get("data", [])
                    with self.subTest(stage=stage, name=name, operation="semantic-delta"):
                        self.assertEqual(reconstructed, tokens["data"])
                previous_tokens[uri] = tokens
                previous_id = previous_reports.get(uri)
                report = session.result("textDocument/diagnostic", {
                    **document, **({"previousResultId": previous_id} if previous_id else {})})
                with self.subTest(stage=stage, name=name, operation="diagnostic-cache"):
                    self.assertEqual(report["kind"], "full")
                    self.assertNotEqual(report["resultId"], previous_id)
                complete = session.result("textDocument/diagnostic", document)
                with self.subTest(stage=stage, name=name, operation="diagnostics"):
                    errors = [item for item in complete["items"] if item["severity"] == 1]
                    if stage == "open":
                        self.assertTrue(any(item["range"] == location(text, "root_only")
                                            and "root_only" in item["message"] for item in errors), errors)
                    else:
                        self.assertEqual(errors, [])
                previous_reports[uri] = report["resultId"]
            unused_uri = (sub / "unused.ag").as_uri()
            with self.subTest(stage=stage, operation="unused-import-link"):
                links = session.result("textDocument/documentLink", {"textDocument": {"uri": unused_uri}})
                self.assertEqual([(link["range"], link["target"]) for link in links],
                                 [(location(unused, "helper"), module_uri)])
            with self.subTest(stage=stage, operation="unused-import-completion"):
                completion = session.result("textDocument/completion", {
                    "textDocument": {"uri": unused_uri}, "position": position(unused, unused.index("0"))})
                self.assertEqual("root_only" in {item["label"] for item in completion["items"]}, stage != "open")

    def test_closed_source_rehydrates_without_invalidating_completion_or_hierarchy(self):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"signatureHelp": {"signatureInformation": {
                "parameterInformation": {"labelOffsetSupport": True}}}}}})
        session.send("initialized", {})
        session.result("workspace/symbol", {"query": "answer"})
        helper = self.root / "helper.ag"
        text = "import helper;\ni32 main() { return answer(1); }\n"
        uri = (self.root / "main.ag").as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        session.published(uri)
        helper.unlink()
        at = self.at(uri, text, "answer")
        completion = session.result("textDocument/completion", {
            **at, "position": position(text, text.index("answer") + len("answer"))})
        saved = next(item for item in completion["items"] if item["label"] == "answer")
        item = session.result("textDocument/prepareCallHierarchy", at)[0]
        for _ in range(3):
            signature = session.result("textDocument/signatureHelp", {
                **at, "position": position(text, text.index("1)"))})["signatures"][0]
            begin = signature["label"].index("i32 value")
            self.assertEqual(signature["parameters"][0]["label"], [begin, begin + len("i32 value")])
            self.assertIn("answer", session.result("completionItem/resolve", saved)["detail"])
            incoming = session.result("callHierarchy/incomingCalls", {"item": item})
            self.assertEqual({call["from"]["name"] for call in incoming}, {"main", "other"})
            references = session.result("textDocument/references", {
                **at, "context": {"includeDeclaration": True}})
            self.assertEqual({entry["uri"] for entry in references}, {
                uri, helper.as_uri(), (self.root / "other.ag").as_uri()})

    @unittest.skipUnless(Path("/proc/self/status").is_file(), "RSS regression requires Linux /proc")
    def test_repeated_closed_workspace_analysis_releases_discarded_snapshots(self):
        for file in range(20):
            (self.root / f"cached_{file}.ag").write_text("".join(
                f"i32 item_{file}_{item}(i32 value) {{ return value; }}\n" for item in range(100)))
        self.session.result("workspace/symbol", {"query": "item_0_0"})
        source = self.root / "cached_0.ag"
        target = self.at(source.as_uri(), source.read_text(), "item_0_0")

        def rss():
            status = Path(f"/proc/{self.session.process.pid}/status").read_text()
            return int(next(line.split()[1] for line in status.splitlines() if line.startswith("VmRSS:")))

        baseline = None
        for iteration in range(6):
            references = self.session.result("textDocument/references", {
                **target, "context": {"includeDeclaration": True}})
            self.assertEqual(references, [{"uri": source.as_uri(), "range": location(source.read_text(), "item_0_0")}])
            self.session.result("workspace/symbol", {"query": "item_0_0"})
            if iteration == 0:
                baseline = rss()
        self.assertLess(rss() - baseline, 8 * 1024, "closed snapshots accumulate across identical requests")

        text = "".join(f"i32 edited_{item}(i32 value) {{ return value; }}\n" for item in range(500))
        uri = self.open(text, "edited.ag")
        self.session.result("textDocument/semanticTokens/full", {"textDocument": {"uri": uri}})
        # The allocator keeps freed pages, so one reading can be 40 MB above the
        # next. The lowest of many readings only rises when analyses are kept.
        sizes = []
        for version in range(2, 102):
            self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                              "contentChanges": [{"text": text}]})
            symbols = self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
            self.assertEqual(len(symbols), 500)
            tokens = self.session.result("textDocument/semanticTokens/full", {"textDocument": {"uri": uri}})
            self.assertTrue(tokens["data"])
            sizes.append(rss())
        self.assertLess(min(sizes[50:]) - min(sizes[:50]), 24 * 1024, "replacing open snapshots leaks the previous analysis")

    def test_call_hierarchy_groups_call_sites_and_rejects_stale_items(self):
        text = ("import helper { answer as compute };\n"
                "i32 leaf(i32 value) { return answer(value); }\n"
                "i32 entry() { answer; i32 total = compute(1) + answer(2); return leaf(total); }\n")
        uri = self.open(text)
        item = self.session.result("textDocument/prepareCallHierarchy", self.at(uri, text, "entry"))[0]
        outgoing = self.session.result("callHierarchy/outgoingCalls", {"item": item})
        self.assertEqual({call["to"]["name"]: call["fromRanges"] for call in outgoing}, {
            "answer": [location(text, "compute", text.index("i32 entry")), location(text, "answer", text.index("answer(2)"))],
            "leaf": [location(text, "leaf", text.index("i32 entry"))],
        })
        answer = next(call["to"] for call in outgoing if call["to"]["name"] == "answer")
        incoming = self.session.result("callHierarchy/incomingCalls", {"item": answer})
        self.assertEqual({call["from"]["name"]: len(call["fromRanges"]) for call in incoming},
                         {"leaf": 1, "entry": 2, "other": 1})
        self.assertEqual(answer["uri"], (self.root / "helper.ag").as_uri())
        self.assertEqual(self.session.request("callHierarchy/outgoingCalls", {"item": {"uri": uri}})["error"]["code"], -32602)
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
                          "contentChanges": [{"text": "// shifted\n" + text}]})
        self.assertEqual(self.session.request("callHierarchy/outgoingCalls", {"item": item})["error"]["code"], -32801)

    def test_incoming_calls_include_callers_that_spell_only_an_import_alias(self):
        # The caller never writes `answer`: it reaches the function through an
        # alias declared in a file it imports, so the name filter must follow aliases.
        self.open("import helper { answer as calculate };\n", "alias_middle.ag")
        self.open("import alias_middle;\ni32 caller() { return calculate(5); }\n", "alias_caller.ag")
        helper = (self.root / "helper.ag").read_text()
        uri = self.open(helper, "helper.ag")
        item = self.session.result("textDocument/prepareCallHierarchy", self.at(uri, helper, "answer", helper.index("i32 answer")))[0]
        incoming = self.session.result("callHierarchy/incomingCalls", {"item": item})
        self.assertEqual({call["from"]["name"] for call in incoming}, {"caller", "other"})

    def test_type_hierarchy_follows_trait_implementations(self):
        text = ("trait Measure { i32 size(&self); }\nstruct Shape {}\nstruct Other {}\n"
                "impl Measure for Shape { i32 size(&self) { return 1; } }\n"
                "impl Measure for Other { i32 size(&self) { return 2; } }\n"
                "i32 main() { Shape shape; return shape.size(); }\n")
        uri = self.open(text)
        shape = self.session.result("textDocument/prepareTypeHierarchy", self.at(uri, text, "shape;"))[0]
        self.assertEqual(shape["name"], "Shape")
        self.assertEqual(shape["selectionRange"], location(text, "Shape"))
        supers = self.session.result("typeHierarchy/supertypes", {"item": shape})
        self.assertEqual([item["name"] for item in supers], ["Measure"])
        subtypes = self.session.result("typeHierarchy/subtypes", {"item": supers[0]})
        self.assertEqual([item["name"] for item in subtypes], ["Shape", "Other"])
        self.assertEqual(self.session.result("typeHierarchy/subtypes", {"item": shape}), [])

    def test_semantic_token_deltas_round_trip_and_ranges_use_utf16(self):
        text = '// 😀 marker\r\ni32 main() { i32 value = 1; return value; }\r\n'
        uri = self.open(text)
        document = {"textDocument": {"uri": uri}}
        original = self.session.result("textDocument/semanticTokens/full", document)
        unchanged = self.session.result("textDocument/semanticTokens/full/delta", {**document, "previousResultId": original["resultId"]})
        self.assertEqual(unchanged, {"resultId": original["resultId"], "edits": []})
        updated = "// inserted\r\n" + text.replace("value = 1", "value = 123")
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
                          "contentChanges": [{"text": updated}]})
        delta = self.session.result("textDocument/semanticTokens/full/delta", {**document, "previousResultId": original["resultId"]})
        reconstructed = original["data"][:]
        for edit in reversed(delta["edits"]):
            reconstructed[edit["start"]:edit["start"] + edit["deleteCount"]] = edit.get("data", [])
        complete = self.session.result("textDocument/semanticTokens/full", document)
        self.assertEqual(reconstructed, complete["data"])
        self.assertEqual(delta["resultId"], complete["resultId"])
        self.assertNotEqual(original["resultId"], complete["resultId"])
        fallback = self.session.result("textDocument/semanticTokens/full/delta", {**document, "previousResultId": "unknown"})
        self.assertEqual(fallback, complete)
        start = updated.index("return") + 2
        end = updated.index("value;", updated.index("return")) + 3
        result = self.session.result("textDocument/semanticTokens/range", {
            **document, "range": {"start": position(updated, start), "end": position(updated, end)}})
        data = result["data"]
        self.assertEqual(len(data), 10)
        first = position(updated, updated.index("return"))
        second = position(updated, end - 3)
        self.assertEqual(data[:5], [first["line"], first["character"], 6, 12, 0])
        self.assertEqual(data[5:], [0, second["character"] - first["character"], 5, 7, 0])
        self.assertEqual(self.session.result("textDocument/semanticTokens/range", {
            **document, "range": {"start": position(updated, start), "end": position(updated, start)}}), {"data": []})
        split = position(updated, updated.index("😀"))
        split["character"] += 1
        invalid = self.session.request("textDocument/semanticTokens/range", {**document, "range": {"start": split, "end": split}})
        self.assertEqual(invalid["error"]["code"], -32602)

    def test_semantic_tokens_require_complete_usable_client_capabilities(self):
        invalid = [
            ..., None, False, [], {},
            semantic_capability(formats=[]), semantic_capability(formats=["absolute"]),
            semantic_capability(formats=["relative", False]),
            semantic_capability(tokenTypes=[]), semantic_capability(tokenTypes=["unsupported"]),
            semantic_capability(tokenTypes=["type", 3]), semantic_capability(tokenTypes="type"),
            semantic_capability(tokenModifiers=None), semantic_capability(tokenModifiers=["readonly", {}]),
            semantic_capability(requests={}), semantic_capability(requests={"full": False, "range": False}),
            semantic_capability(requests={"full": [], "range": "true"}),
            semantic_capability(requests={"full": 1, "range": None}),
        ]
        for capability in invalid:
            with self.subTest(capability=capability):
                session, caps = self.semantic_session(capability, refresh=True)
                self.assertNotIn("semanticTokensProvider", caps)
                for method in ["full", "full/delta", "range"]:
                    for params in [{}, [], {"textDocument": None}]:
                        self.assertEqual(session.request("textDocument/semanticTokens/" + method, params)["error"]["code"], -32601)
                uri = (self.root / "disabled.ag").as_uri()
                session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver",
                             "version": 1, "text": "i32 main() { return 1; }"}})
                session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
                self.assertFalse(any(message.get("method") == "workspace/semanticTokens/refresh" for message in session.notifications))
                session.close()

    def test_semantic_request_modes_negotiate_and_gate_each_method(self):
        cases = [
            ({"full": True}, True, False, False),
            ({"full": {}}, True, False, False),
            ({"full": {"delta": False}, "range": True}, True, False, True),
            ({"full": {"delta": True}, "range": {}}, True, True, True),
            ({"full": {"delta": "true"}, "range": []}, True, False, False),
            ({"full": False, "delta": True, "range": True}, False, False, True),
            ({"full": None, "range": {}}, False, False, True),
            ({"full": "true", "range": True}, False, False, True),
        ]
        document = {"textDocument": {"uri": (self.root / "helper.ag").as_uri()}}
        for requests, full, delta, ranged in cases:
            with self.subTest(requests=requests):
                session, caps = self.semantic_session(semantic_capability(requests=requests, tokenModifiers=[]))
                provider = caps["semanticTokensProvider"]
                self.assertEqual(provider["legend"], {"tokenTypes": SEMANTIC_TYPES, "tokenModifiers": []})
                self.assertEqual(provider.get("full", False), {"delta": True} if delta else full)
                self.assertEqual(provider.get("range", False), ranged)
                for method, enabled, extra in [
                    ("full", full, {}), ("full/delta", delta, {"previousResultId": "unknown"}),
                    ("range", ranged, {"range": {"start": {"line": 0, "character": 0}, "end": {"line": 2, "character": 0}}}),
                ]:
                    if enabled:
                        self.assertTrue(session.result("textDocument/semanticTokens/" + method, {**document, **extra})["data"])
                    else:
                        self.assertEqual(session.request("textDocument/semanticTokens/" + method, {})["error"]["code"], -32601)
                self.assertEqual(session.request("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})["error"]["code"], -32600)
                self.assertTrue(session.result("textDocument/semanticTokens/" + ("full" if full else "range"), {
                    **document, "range": {"start": {"line": 0, "character": 0}, "end": {"line": 2, "character": 0}},
                })["data"])
                session.close()

    def test_semantic_compact_legends_fallbacks_and_dropped_tokens_keep_positions(self):
        text = ("struct Box { i32 field; }\nenum Choice { Item; }\n"
                "T identity<T>(T input) { return input; }\n"
                "impl Box { i32 read(&self) { return self.field; } }\n"
                "i32 main() { Box box; return box.read(); }\n")
        canonical = [
            (0, 7, 3, "struct", True), (0, 13, 3, "type", False), (0, 17, 5, "property", True),
            (1, 5, 6, "enum", True), (1, 14, 4, "enumMember", True),
            (2, 0, 1, "typeParameter", False), (2, 2, 8, "function", True), (2, 11, 1, "typeParameter", True),
            (2, 14, 1, "typeParameter", False), (2, 16, 5, "parameter", True), (2, 32, 5, "parameter", False),
            (3, 5, 3, "struct", False), (3, 11, 3, "type", False), (3, 15, 4, "method", True),
            (3, 21, 4, "parameter", True), (3, 36, 4, "parameter", False), (3, 41, 5, "property", False),
            (4, 0, 3, "type", False), (4, 4, 4, "function", True), (4, 13, 3, "struct", False),
            (4, 17, 3, "variable", True), (4, 29, 3, "variable", False), (4, 33, 4, "method", False),
        ]
        fallbacks = {"struct": "type", "enum": "type", "typeParameter": "type", "method": "function",
                     "parameter": "variable", "property": "variable", "enumMember": "variable"}
        for names in [["function", "variable", "type", "variable", "unsupported"],
                      ["method", "variable", "struct", "type", "function", "typeParameter", "enumMember", "property", "parameter", "enum"],
                      ["method", "variable"]]:
            with self.subTest(types=names):
                session, caps = self.semantic_session(semantic_capability(tokenTypes=names, tokenModifiers=["definition", "unknown", "definition"]))
                legend = caps["semanticTokensProvider"]["legend"]
                self.assertEqual(legend, {"tokenTypes": [name for name in SEMANTIC_TYPES if name in names], "tokenModifiers": ["definition"]})
                uri = (self.root / "mapped.ag").as_uri()
                session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
                document = {"textDocument": {"uri": uri}}
                expected = []
                for line, column, length, kind, definition in canonical:
                    mapped = kind if kind in names else fallbacks.get(kind)
                    if mapped in names:
                        expected.append((line, column, length, mapped, ("definition",) if definition else ()))
                full = session.result("textDocument/semanticTokens/full", document)
                self.assertEqual(decode_tokens(full["data"], legend), expected)
                ranged = session.result("textDocument/semanticTokens/range", {**document, "range": {
                    "start": {"line": 0, "character": 0}, "end": position(text, len(text))}})
                self.assertEqual(ranged, {"data": full["data"]})
                session.close()

    def test_semantic_modifier_bits_are_repacked(self):
        text = "i32 main() { const i32 value = 7; return value; }\n"
        for modifiers, declaration_bits, reference_bits in [
            (["readonly"], 1, 1), (["readonly", "definition"], 3, 2),
            (["declaration", "readonly"], 3, 2), ([], 0, 0),
        ]:
            with self.subTest(modifiers=modifiers):
                session, caps = self.semantic_session(semantic_capability(tokenTypes=["variable"], tokenModifiers=modifiers))
                self.assertEqual(caps["semanticTokensProvider"]["legend"]["tokenModifiers"],
                                 [name for name in SEMANTIC_MODIFIERS if name in modifiers])
                uri = (self.root / "readonly.ag").as_uri()
                session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
                data = session.result("textDocument/semanticTokens/full", {"textDocument": {"uri": uri}})["data"]
                first = text.index("value"); second = text.index("value", first + 1)
                self.assertEqual(data, [0, first, 5, 0, declaration_bits, 0, second - first, 5, 0, reference_bits])
                session.close()

    def test_semantic_compact_deltas_preserve_baselines_across_ranges_and_dependencies(self):
        session, caps = self.semantic_session(semantic_capability(tokenTypes=["number", "function", "variable"], tokenModifiers=["readonly"]))
        legend = caps["semanticTokensProvider"]["legend"]
        self.assertEqual(legend, {"tokenTypes": ["variable", "function", "number"], "tokenModifiers": ["readonly"]})
        text = "import helper;\ni32 main() { const i32 value = 1; return answer(value); }\n"
        uri = (self.root / "compact.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
        previous = session.result("textDocument/semanticTokens/full", document)
        for dependency in [False, True]:
            with self.subTest(dependency=dependency):
                if dependency:
                    session.send("textDocument/didOpen", {"textDocument": {"uri": (self.root / "helper.ag").as_uri(),
                                 "languageId": "silver", "version": 1, "text": "i32 answer = 1;\n"}})
                else:
                    text = "// shifted 😀\n" + text.replace("value", "long_value").replace("= 1", "= 123")
                    session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": text}]})
                start = text.index("answer") + 1
                ranged = session.result("textDocument/semanticTokens/range", {**document, "range": {
                    "start": position(text, start), "end": position(text, start + 2)}})
                at = position(text, start - 1)
                self.assertEqual(decode_tokens(ranged["data"], legend),
                                 [(at["line"], at["character"], 6, "variable" if dependency else "function", ())])
                if not dependency:
                    text = "// another shift\n" + text
                    session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 3}, "contentChanges": [{"text": text}]})
                    session.result("textDocument/semanticTokens/range", {**document, "range": {
                        "start": {"line": 0, "character": 0}, "end": position(text, len(text))}})
                delta = session.result("textDocument/semanticTokens/full/delta", {**document, "previousResultId": previous["resultId"]})
                self.assertIn("edits", delta)
                reconstructed = previous["data"][:]
                for edit in reversed(delta["edits"]):
                    reconstructed[edit["start"]:edit["start"] + edit["deleteCount"]] = edit.get("data", [])
                complete = session.result("textDocument/semanticTokens/full", document)
                self.assertEqual(reconstructed, complete["data"])
                self.assertNotEqual(previous["data"], complete["data"])
                self.assertEqual(delta["resultId"], complete["resultId"])
                previous = complete
        self.assertEqual(session.result("textDocument/semanticTokens/full/delta", {
            **document, "previousResultId": previous["resultId"]}), {"resultId": previous["resultId"], "edits": []})

    def test_semantic_range_returns_whole_multiline_tokens_with_utf16_lengths(self):
        text = "/* first\r\n😀 last */\r\ni32 main() { return 0; }\r\n"
        uri = self.open(text)
        document = {"textDocument": {"uri": uri}}
        result = self.session.result("textDocument/semanticTokens/range", {**document, "range": {
            "start": {"line": 0, "character": 3}, "end": {"line": 1, "character": 4}}})
        self.assertEqual(result, {"data": [0, 0, 8, 13, 0, 1, 0, 10, 13, 0]})
        full = self.session.result("textDocument/semanticTokens/full", document)
        self.assertEqual(full["data"][:10], result["data"])

    def test_semantic_tokens_invalidate_when_an_import_changes(self):
        text = "import helper;\ni32 main() { return answer(1); }\n"
        uri = self.open(text)
        document = {"textDocument": {"uri": uri}}
        previous = self.session.result("textDocument/semanticTokens/full", document)
        self.open("i32 answer = 1;\n", "helper.ag")
        delta = self.session.result("textDocument/semanticTokens/full/delta", {**document, "previousResultId": previous["resultId"]})
        complete = self.session.result("textDocument/semanticTokens/full", document)
        reconstructed = previous["data"][:]
        for edit in reversed(delta["edits"]):
            reconstructed[edit["start"]:edit["start"] + edit["deleteCount"]] = edit.get("data", [])
        self.assertEqual(reconstructed, complete["data"])
        self.assertNotEqual(previous["data"], complete["data"])

    def test_trait_method_rename_updates_contract_implementations_and_calls(self):
        text = ("trait Readable { i32 read(&self); }\nstruct First {}\nstruct Second {}\n"
                "impl Readable for First { i32 read(&self) { return 1; } }\n"
                "impl Readable for Second { i32 read(&self) { return 2; } }\n"
                "i32 main() { First first; Second second; return first.read() + second.read(); }\n")
        uri = self.open(text)
        edit = self.session.result("textDocument/rename", {**self.at(uri, text, "read"), "newName": "fetch"})
        offsets = []
        start = 0
        while (start := text.find("read", start)) >= 0:
            offsets.append(start)
            start += len("read")
        self.assertEqual(edit["changes"][uri], [
            {"range": {"start": position(text, offset), "end": position(text, offset + 4)}, "newText": "fetch"}
            for offset in offsets])
        concrete = self.session.result("textDocument/rename", {
            **self.at(uri, text, "read", text.index("return first")), "newName": "fetch"})
        self.assertEqual(concrete, edit)
        updated = apply_edits(text, edit["changes"][uri])
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
                          "contentChanges": [{"text": updated}]})
        self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual(self.session.published(uri, 2)["diagnostics"], [])
        declared = self.session.result("textDocument/declaration", self.at(uri, updated, "fetch", updated.index("return first")))
        self.assertEqual(declared, {"uri": uri, "range": location(updated, "fetch")})
        conflict = text.replace("return 1; } }", "return 1; } i32 fetch(&self) { return 3; } }")
        self.open(conflict, version=3)
        rejected = self.session.request("textDocument/rename", {**self.at(uri, conflict, "read"), "newName": "fetch"})
        self.assertEqual(rejected["error"]["code"], -32602)

    def test_client_formats_flat_symbols_and_versioned_workspace_edits(self):
        session = Session(self.binary, self.root)
        try:
            session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
                "workspace": {"workspaceEdit": {"documentChanges": True}},
                "textDocument": {"hover": {"contentFormat": ["plaintext", "markdown"]}},
            }})
            session.send("initialized", {})
            text = "import helper;\nstruct Box { i32 member; }\ni32 main() { return answer(1); }\n"
            uri = (self.root / "client.ag").as_uri()
            session.send("textDocument/didOpen", {"textDocument": {
                "uri": uri, "languageId": "silver", "version": 7, "text": text}})
            params = self.at(uri, text, "answer")
            hover = session.result("textDocument/hover", params)
            self.assertEqual(hover["contents"]["kind"], "plaintext")
            self.assertNotIn("```", hover["contents"]["value"])
            self.assertIn("The answer.", hover["contents"]["value"])
            self.assertNotIn("version", session.published(uri))
            flat = session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
            member = next(symbol for symbol in flat if symbol["name"] == "member")
            self.assertEqual(member["containerName"], "Box")
            self.assertEqual(member["location"], {"uri": uri, "range": location(text, "member")})
            self.assertNotIn("children", member)
            completion = session.result("textDocument/completion", {**params, "position": position(text, text.index("answer") + 3)})
            answer = next(item for item in completion["items"] if item["label"] == "answer")
            self.assertEqual(answer["documentation"]["kind"], "plaintext")
            signature = session.result("textDocument/signatureHelp", {**params, "position": position(text, text.index("1);"))})
            self.assertEqual(signature["signatures"][0]["documentation"]["kind"], "plaintext")
            edit = session.result("textDocument/rename", {**params, "newName": "compute"})
            self.assertNotIn("changes", edit)
            versions = {change["textDocument"]["uri"]: change["textDocument"]["version"] for change in edit["documentChanges"]}
            self.assertEqual(versions, {uri: 7, (self.root / "helper.ag").as_uri(): None, (self.root / "other.ag").as_uri(): None})
        finally:
            session.close()

    def test_request_progress_cancellation_and_completion_are_balanced(self):
        for index in range(64):
            (self.root / f"progress{index}.ag").write_text("\n".join(
                f"i32 symbol{index}_{item}() {{ return {item}; }}" for item in range(256)))
        session = Session(self.binary, self.root)
        try:
            session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
            session.send("initialized", {})
            token = "\x00work😀"
            session.send("workspace/symbol", {"query": "symbol", "workDoneToken": token}, "long-index")
            started = session.messages.get(timeout=30)
            self.assertEqual(started["method"], "$/progress")
            self.assertEqual(started["params"]["token"], token)
            self.assertEqual(started["params"]["value"]["kind"], "begin")
            self.assertTrue(started["params"]["value"]["cancellable"])
            session.send("window/workDoneProgress/cancel", {"token": token})
            cancelled = session.wait_response("long-index")
            self.assertEqual(cancelled["error"]["code"], -32800)
            ended = [message for message in session.notifications if message.get("method") == "$/progress"]
            self.assertEqual([message["params"]["value"]["kind"] for message in ended], ["end"])
            self.assertEqual(ended[0]["params"]["token"], token)
            session.notifications.clear()
            self.assertEqual(session.result("workspace/symbol", {"query": "no-such-symbol", "workDoneToken": 9}), [])
            progress = [message["params"] for message in session.notifications if message.get("method") == "$/progress"]
            self.assertEqual([message["value"]["kind"] for message in progress], ["begin", "end"])
            self.assertEqual([message["token"] for message in progress], [9, 9])
            session.notifications.clear()
            invalid = session.request("workspace/symbol", {"query": "answer", "workDoneToken": []})
            self.assertEqual(invalid["error"]["code"], -32602)
            self.assertFalse(any(message.get("method") == "$/progress" for message in session.notifications))
        finally:
            session.close()

    def test_active_progress_cancellation_behind_saturated_edit_pipeline(self):
        self.check_saturated_analysis()

    def test_active_progress_cancellation_behind_saturated_request_pipeline(self):
        self.check_saturated_analysis(request_prefix=True)

    def check_saturated_analysis(self, *, request_prefix=False):
        # Messages behind a long query are read while it runs, a cancel included.
        for index in range(96):
            (self.root / f"saturation{index}.ag").write_text("\n".join(
                f"i32 symbol{index}_{item}() {{ return {item}; }}" for item in range(256)))
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
        session.send("initialized", {})
        uri = (self.root / "pipeline.ag").as_uri()
        text = "i32 pipeline() { return 0; }\n"
        document = {"textDocument": {"uri": uri}}
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        session.result("textDocument/documentSymbol", document)
        session.published(uri)
        session.notifications.clear()
        token = "saturated-index"
        request_id = "active-index"
        session.send("workspace/symbol", {"query": "absent", "workDoneToken": token}, request_id)
        started = session.messages.get(timeout=30)
        self.assertEqual(started.get("method"), "$/progress")
        self.assertEqual(started["params"]["token"], token)
        self.assertEqual(started["params"]["value"]["kind"], "begin")
        self.assertTrue(started["params"]["value"]["cancellable"])
        queued = []
        prefix_ids = []
        expected_name = "pipeline"
        if request_prefix:
            for index in range(48):
                prefix_id = f"queued-unknown-{index}"
                prefix_ids.append(prefix_id)
                queued.append({"jsonrpc": "2.0", "id": prefix_id, "method": "silver/unknown", "params": {}})
        else:
            for index in range(40):
                at = len("i32 ") + len(expected_name)
                suffix = f"_{index}"
                queued.append({"jsonrpc": "2.0", "method": "textDocument/didChange", "params": {
                    "textDocument": {"uri": uri, "version": index + 2}, "contentChanges": [{
                        "range": {"start": position(text, at), "end": position(text, at)}, "text": suffix}]}})
                text = text[:at] + suffix + text[at:]
                expected_name += suffix
        queued.append({"jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": request_id}})
        frames = []
        for message in queued:
            body = json.dumps(message).encode()
            frames.append(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        session.process.stdin.write(b"".join(frames))
        session.process.stdin.flush()
        response = session.wait_response(request_id)
        error = response.get("error", {})
        with self.subTest(operation="active-analysis-terminal-response"):
            self.assertNotIn("result", response)
            self.assertEqual(error.get("code"), -32800, response)
        with self.subTest(operation="progress-end"):
            progress = [message["params"] for message in session.notifications if message.get("method") == "$/progress"]
            self.assertEqual([(item["token"], item["value"]["kind"]) for item in progress], [(token, "end")])
            self.assertEqual(progress[0]["value"].get("message"), "Cancelled")
        with self.subTest(operation="ordered-edits"):
            session.send("textDocument/documentSymbol", document, request_id)
            self.assertEqual([item["name"] for item in session.wait_response(request_id)["result"]], [expected_name])
        with self.subTest(operation="queued-responses-exactly-once"):
            responses = [message for message in session.notifications if "id" in message]
            self.assertEqual([message["id"] for message in responses], prefix_ids)
            for message in responses:
                self.assertNotIn("result", message)
                self.assertEqual(message.get("error", {}).get("code"), -32601, message)
        session.notifications.clear()
        session.send("workspace/symbol", {"query": "absent", "workDoneToken": token}, request_id)
        self.assertEqual(session.wait_response(request_id).get("result"), [])
        progress = [message["params"] for message in session.notifications if message.get("method") == "$/progress"]
        self.assertEqual([(item["token"], item["value"]["kind"]) for item in progress], [(token, "begin"), (token, "end")])
        self.assertNotEqual(progress[-1]["value"].get("message"), "Cancelled")
        self.assertFalse(any("id" in message for message in session.notifications), session.notifications)

    def test_pull_diagnostics_cache_dependency_changes_and_refresh_acknowledgements(self):
        session = Session(self.binary, self.root)
        try:
            initialized = session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
                "textDocument": {"diagnostic": {}, "publishDiagnostics": {"relatedInformation": True}, "semanticTokens": semantic_capability()},
                "workspace": {"diagnostics": {"refreshSupport": True}, "semanticTokens": {"refreshSupport": True}},
            }})
            self.assertTrue(initialized["capabilities"]["diagnosticProvider"]["interFileDependencies"])
            session.send("initialized", {})
            text = "import helper;\ni32 main() { return answer(1); }\n"
            uri = (self.root / "pull.ag").as_uri()
            document = {"textDocument": {"uri": uri}, "identifier": "silver"}
            session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
            initial = session.result("textDocument/diagnostic", document)
            self.assertEqual(initial["kind"], "full")
            self.assertEqual(initial["items"], [])
            unchanged = session.result("textDocument/diagnostic", {**document, "previousResultId": initial["resultId"]})
            self.assertEqual(unchanged, {"kind": "unchanged", "resultId": initial["resultId"]})
            workspace = session.result("workspace/diagnostic", {"previousResultIds": []})
            reports = {report["uri"]: report for report in workspace["items"]}
            self.assertEqual(reports[uri]["version"], 1)
            previous = [{"uri": report["uri"], "value": report["resultId"]} for report in workspace["items"]]
            repeated = session.result("workspace/diagnostic", {"previousResultIds": previous})
            self.assertTrue(all(report["kind"] == "unchanged" for report in repeated["items"]))
            refresh = [message for message in session.notifications if message.get("method", "").endswith("/refresh")]
            # The parked pull delivered the report, so only the semantic refresh was due.
            self.assertEqual({message["method"] for message in refresh}, {"workspace/semanticTokens/refresh"})
            for request in refresh:
                session.respond(request["id"])
            session.result("textDocument/diagnostic", document)
            session.notifications.clear()
            helper = (self.root / "helper.ag").as_uri()
            session.send("textDocument/didOpen", {"textDocument": {"uri": helper, "languageId": "silver", "version": 1,
                         "text": "i32 different(i32 value) { return value; }\n"}})
            changed = session.result("textDocument/diagnostic", {**document, "previousResultId": initial["resultId"]})
            self.assertEqual(changed["kind"], "full")
            self.assertNotEqual(changed["resultId"], initial["resultId"])
            self.assertTrue(any("answer" in item["message"] for item in changed["items"]))
            # The pull carried the changed report, and the opened file's own report is unchanged: no refresh.
            self.assertFalse(any(message.get("method") == "workspace/diagnostic/refresh" for message in session.notifications))
            self.assertFalse(any(message.get("method") == "textDocument/publishDiagnostics" for message in session.notifications))
            session.send("textDocument/didClose", {"textDocument": {"uri": helper}})
            restored = session.result("textDocument/diagnostic", document)
            self.assertEqual(restored["items"], [])
            self.assertEqual(session.request("workspace/diagnostic", {})["error"]["code"], -32602)
            self.assertEqual(session.request("textDocument/diagnostic", {**document, "identifier": "other"})["error"]["code"], -32602)
            orphan = (self.root / "deleted.ag").as_uri()
            cleared = session.result("workspace/diagnostic", {"previousResultIds": [{"uri": orphan, "value": "old"}]})
            self.assertIn({"uri": orphan, "version": None, "kind": "full", "items": []}, cleared["items"])
        finally:
            session.close()

    def test_client_refresh_requests_coalesce_without_losing_later_changes(self):
        session = Session(self.binary, self.root)
        try:
            session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
                "textDocument": {"semanticTokens": semantic_capability()}, "workspace": {"semanticTokens": {"refreshSupport": True}}}})
            session.send("initialized", {})
            uri = (self.root / "refresh.ag").as_uri()
            text = "i32 main() { return 1; }\n"
            session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 1, "text": text}})
            document = {"textDocument": {"uri": uri}}
            session.result("textDocument/documentSymbol", document)
            def refresh():
                session.settle()
                return [message for message in session.notifications if message.get("method") == "workspace/semanticTokens/refresh"]
            self.assertEqual(len(refresh()), 1)
            first = refresh()[0]["id"]
            session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": text.replace("1", "2")}]})
            session.result("textDocument/documentSymbol", document)
            self.assertEqual(len(refresh()), 1)
            session.respond(first)
            session.result("textDocument/documentSymbol", document)
            self.assertEqual(len(refresh()), 2)
            self.assertNotEqual(refresh()[1]["id"], first)
            session.respond(refresh()[1]["id"], error={"code": -32601, "message": "Unsupported"})
            session.result("textDocument/documentSymbol", document)
            session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 3}, "contentChanges": [{"text": text}]})
            session.result("textDocument/documentSymbol", document)
            self.assertEqual(len(refresh()), 2)
        finally:
            session.close()

    def test_inlay_refresh_requires_literal_true_and_hints_remain_available(self):
        text = "import helper;\ni32 main() { return answer(7); }\n"
        uri = (self.root / "inlay.ag").as_uri()
        for support in (..., False, None, "true", 1, {}, [], True):
            with self.subTest(refreshSupport=support):
                session, caps = self.inlay_session(support)
                self.assertIs(caps["inlayHintProvider"], True)
                session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": 1, "text": text}})
                self.assertEqual(session.result("textDocument/inlayHint", {"textDocument": {"uri": uri}, "range": {
                    "start": position(text, 0), "end": position(text, len(text))}}), [{
                        "position": position(text, text.index("7")), "kind": 2, "paddingRight": True, "label": "value:"}])
                session.published(uri)
                self.assert_refreshes(session, ["workspace/inlayHint/refresh"] if support is True else [])
                self.assertEqual(sorted(message["method"] for message in session.notifications),
                                 sorted(["textDocument/publishDiagnostics"]
                                        + (["workspace/inlayHint/refresh"] if support is True else [])))

    def test_inlay_refresh_coalesces_changes_and_ignores_invalid_or_duplicate_acknowledgements(self):
        session, _ = self.inlay_session(True)
        method = "workspace/inlayHint/refresh"
        text = "i32 main() { return 1; }\n"
        uri = (self.root / "inlay.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        session.result("textDocument/documentSymbol", document)
        first = self.assert_refreshes(session, [method])[0]["id"]
        for version in range(2, 5):
            session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                "contentChanges": [{"text": text.replace("1", str(version))}]})
        for response in ({"jsonrpc": "1.0", "id": first, "result": None}, {"id": first, "result": None},
                         {"jsonrpc": "2.0", "id": first, "result": None, "error": {"code": -32601, "message": "No"}},
                         {"jsonrpc": "2.0", "id": 99, "result": None}):
            session.send_raw(json.dumps(response).encode())
        session.respond("unknown-refresh-id")
        session.result("textDocument/documentSymbol", document)
        self.assert_refreshes(session, [method])
        session.respond(first)
        session.result("textDocument/documentSymbol", document)
        second = self.assert_refreshes(session, [method, method])[1]["id"]
        session.respond(first, error={"code": -32601, "message": "Duplicate"})
        session.respond(second)
        session.respond(second)
        session.result("textDocument/documentSymbol", document)
        self.assert_refreshes(session, [method, method])
        session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 5}, "contentChanges": [{"text": text}]})
        session.result("textDocument/documentSymbol", document)
        third = self.assert_refreshes(session, [method, method, method])[2]["id"]
        session.respond(third)
        session.result("textDocument/documentSymbol", document)
        self.assert_refreshes(session, [method, method, method])

    def test_inlay_refresh_shares_ordered_ids_and_errors_disable_only_the_failed_kind(self):
        # Semantic and inlay refreshes follow the edit; the diagnostic refresh
        # follows the background check that changed the report, so it comes
        # last the first time and only when a report changes.
        methods = ["workspace/semanticTokens/refresh", "workspace/inlayHint/refresh", "workspace/diagnostic/refresh"]
        edited = [method for method in methods if method != "workspace/diagnostic/refresh"]
        text = "import helper;\ni32 main() { return answer(7); }\n"
        uri = (self.root / "inlay.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        for failed in methods:
            with self.subTest(failed=failed):
                session, _ = self.inlay_session(True, pull=True, semantic=True)
                session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": 1, "text": text}})
                session.result("textDocument/documentSymbol", document)
                session.wait_refreshes(len(methods))
                initial = self.assert_refreshes(session, methods)
                self.assertEqual(session.notifications, initial)
                # The same diagnostics: no further diagnostic refresh is due.
                session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 2},
                    "contentChanges": [{"text": text + "\n"}]})
                session.result("textDocument/documentSymbol", document)
                self.assert_refreshes(session, methods)
                for request in initial:
                    session.respond(request["id"], error={"code": -32601, "message": "Unsupported"}
                                    if request["method"] == failed else None)
                session.result("textDocument/documentSymbol", document)
                surviving = [method for method in edited if method != failed]
                repeated = self.assert_refreshes(session, methods + surviving)[3:]
                for request in repeated:
                    session.respond(request["id"])
                session.result("textDocument/documentSymbol", document)
                self.assert_refreshes(session, methods + surviving)
                session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": 3},
                    "contentChanges": [{"text": text}]})
                self.assertEqual(session.result("textDocument/inlayHint", {**document, "range": {
                    "start": position(text, 0), "end": position(text, len(text))}}), [{
                        "position": position(text, text.index("7")), "kind": 2, "paddingRight": True, "label": "value:"}])
                self.assert_refreshes(session, methods + surviving + surviving)

    def test_inlay_refresh_recomputes_unchanged_callers_before_acknowledgement(self):
        session, _ = self.inlay_session(True)
        text = "import helper;\ni32 main() { return answer(7); }\n"
        uri = (self.root / "inlay.ag").as_uri()
        helper = self.root / "helper.ag"
        disk = helper.read_text()
        overlay = disk.replace("value", "amount")
        document = {"textDocument": {"uri": uri}}
        method = "workspace/inlayHint/refresh"

        def hints(label):
            self.assertEqual(session.result("textDocument/inlayHint", {**document, "range": {
                "start": position(text, 0), "end": position(text, len(text))}}), [{
                    "position": position(text, text.index("7")), "kind": 2, "paddingRight": True, "label": label}])

        def acknowledge():
            request = self.assert_refreshes(session, [method])[0]
            session.respond(request["id"])
            session.result("textDocument/documentSymbol", document)
            self.assert_refreshes(session, [method])
            session.notifications.clear()

        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        hints("value:")
        acknowledge()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": helper.as_uri(), "languageId": "silver", "version": 1, "text": disk}})
        hints("value:")
        acknowledge()
        session.send("textDocument/didChange", {"textDocument": {"uri": helper.as_uri(), "version": 2},
            "contentChanges": [{"text": overlay}]})
        hints("amount:")
        acknowledge()
        self.assertEqual(helper.read_text(), disk)
        session.send("textDocument/didClose", {"textDocument": {"uri": helper.as_uri()}})
        hints("value:")
        acknowledge()
        helper.write_text(overlay)
        session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": helper.as_uri(), "type": 2}]})
        hints("amount:")
        acknowledge()

    def test_inlay_refresh_tracks_workspace_folder_changes(self):
        session, _ = self.inlay_session(True)
        folder = self.root / "added"; folder.mkdir()
        item = {"uri": folder.as_uri(), "name": folder.name}
        for added, removed in [([item], []), ([], [item])]:
            session.send("workspace/didChangeWorkspaceFolders", {"event": {"added": added, "removed": removed}})
            self.assertEqual(session.result("workspace/symbol", {"query": "absent"}), [])
            request = self.assert_refreshes(session, ["workspace/inlayHint/refresh"])[0]
            session.respond(request["id"])
            session.result("workspace/symbol", {"query": "absent"})
            session.notifications.clear()

    def test_inlay_refresh_is_not_requested_on_save(self):
        text = "i32 main() { return 0; }\n"
        uri = (self.root / "inlay.ag").as_uri()
        document = {"textDocument": {"uri": uri}}
        for pull in (False, True):
            with self.subTest(pull=pull):
                session, _ = self.inlay_session(True, pull=pull, semantic=True)
                session.send("textDocument/didOpen", {"textDocument": {
                    "uri": uri, "languageId": "silver", "version": 1, "text": text}})
                session.result("textDocument/documentSymbol", document)
                methods = ["workspace/semanticTokens/refresh", "workspace/inlayHint/refresh"] + (
                    ["workspace/diagnostic/refresh"] if pull else [])
                # The background check of the opened file lands before the save.
                if pull:
                    session.wait_refreshes(len(methods))
                else:
                    session.published(uri)
                for request in self.assert_refreshes(session, methods):
                    session.respond(request["id"])
                session.result("textDocument/documentSymbol", document)
                session.notifications.clear()
                session.send("textDocument/didSave", document)
                session.result("textDocument/documentSymbol", document)
                if pull:
                    session.wait_refreshes(1)
                self.assertEqual([message["method"] for message in session.notifications],
                                 ["workspace/diagnostic/refresh" if pull else "textDocument/publishDiagnostics"])

    def test_save_republishes_overlay_diagnostics_or_requests_pull_refresh(self):
        text = 'i32 main() { return missing(); }\n'
        uri = self.open(text, version=7)
        original = self.session.published(uri, 7)
        self.assertTrue(any("missing" in item["message"] for item in original["diagnostics"]))
        (self.root / "main.ag").write_text('i32 disk_only() { return 0; }\n')
        self.session.notifications.clear()
        self.session.send("textDocument/didSave", {"textDocument": {"uri": uri}})
        symbols = self.session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertEqual([symbol["name"] for symbol in symbols], ["main"])
        published = [message["params"] for message in self.session.notifications
                     if message.get("method") == "textDocument/publishDiagnostics"]
        self.assertEqual(published, [original])
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {
            "textDocument": {"diagnostic": {}}, "workspace": {"diagnostics": {"refreshSupport": True}}}})
        session.send("initialized", {})
        session.send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "silver", "version": 7, "text": text}})
        params = {"textDocument": {"uri": uri}}
        initial = session.result("textDocument/diagnostic", params)
        # The parked pull carried the report to the client, so no refresh follows it.
        session.result("textDocument/documentSymbol", params)
        self.assertEqual([message for message in session.notifications if message.get("method", "").endswith("/refresh")], [])
        session.notifications.clear()
        session.send("textDocument/didSave", params)
        unchanged = session.result("textDocument/diagnostic", {**params, "previousResultId": initial["resultId"]})
        self.assertEqual(unchanged, {"kind": "unchanged", "resultId": initial["resultId"]})
        # A save asks the client to pull again; the request follows the response once the queue is idle.
        session.wait_refreshes(1)
        self.assertEqual([message["method"] for message in session.notifications], ["workspace/diagnostic/refresh"])

    def test_transport_rejects_invalid_utf8_nul_suffixes_and_noninteger_request_ids(self):
        for body in [b'{"jsonrpc":"2.0","id":77,"method":"bad\xff"}',
                     b'{"jsonrpc":"2.0","id":78,"method":"unknown"}\x00{"extra":true}']:
            self.session.send_raw(body)
            response = self.session.messages.get(timeout=30)
            self.assertEqual(response["error"]["code"], -32700)
            self.assertIsNone(response["id"])
        for request_id in [None, 0.5, True, [], {}, 2147483648]:
            body = json.dumps({"jsonrpc": "2.0", "id": request_id, "method": "workspace/symbol", "params": {"query": "answer"}}).encode()
            self.session.send_raw(body)
            response = self.session.messages.get(timeout=30)
            self.assertEqual(response["error"]["code"], -32600)
            self.assertIsNone(response["id"])


    def test_import_selection_originals_do_not_bind_to_local_names(self):
        module = "i32 answer(i32 value) { return value; }\ni32 extra() { return 2; }\n"
        self.open(module, "helper.ag")
        text = ('import helper { answer as calculate, extra };\n'
                'i32 answer() { return 1; }\n'
                'i32 main() { return answer() + extra() + calculate(4); }\n')
        uri = self.open(text)
        for name in ("answer",):
            with self.subTest(name=name):
                local = text.index("i32 " + name)
                target = self.at(uri, text, name, local)
                ranges = [location(text, name, local), location(text, name, text.index("return answer"))]
                self.assertEqual(self.session.result("textDocument/references", {
                    **target, "context": {"includeDeclaration": True}}),
                    [{"uri": uri, "range": span} for span in ranges])
                renamed = self.session.result("textDocument/rename", {**target, "newName": "local_" + name})
                self.assertEqual(renamed, {"changes": {uri: [
                    {"range": span, "newText": "local_" + name} for span in ranges]}})
                self.assertEqual(self.session.result("textDocument/definition", self.at(uri, text, name)), {
                    "uri": (self.root / "helper.ag").as_uri(), "range": location(module, name)})
        alias = self.at(uri, text, "calculate", text.index("return answer"))
        self.assertEqual(self.session.result("textDocument/rename", {**alias, "newName": "compute"}), {
            "changes": {uri: [{"range": location(text, "calculate", start), "newText": "compute"}
                              for start in (0, text.index("return answer"))]}})

    def test_member_navigation_prefers_call_syntax_and_follows_call_results(self):
        model = ('trait Eq {}\nimpl Eq for i32 {}\nstruct Text { i64 len; }\nstruct Box<T> { T item; }\n'
                 'impl Text {\n Text make() { Text value; return value; }\n i64 len(&self) { return self.len; }\n'
                 ' i64 count<U{Eq}>(&self, U value) { return 0; }\n}\n'
                 'impl Box<T> { T get(&self) { return self.item; }\n Box<T> wrap(T item) { Box<T> b; return b; } }\n'
                 'struct Holder { Text text; Box<Text> boxed; }\n')
        calls = ('i64 read(Holder* holder, Text value) {\n'
                 ' return value.len() + value.len + holder.text.len() + Text.make().len() + holder.boxed.get().len()'
                 ' + holder.boxed.item.len + value.count(1) + Box<Text>.wrap(value).get().len();\n}\n')
        for imported in (False, True):
            model_uri = self.open(model, "member_model.ag") if imported else None
            text = ("import member_model;\n" if imported else model) + calls
            uri = self.open(text, "members-imported.ag" if imported else "members-local.ag")
            home_uri, home = (model_uri, model) if imported else (uri, text)
            method = {"uri": home_uri, "range": location(home, "len", home.index("i64 len("))}
            field = {"uri": home_uri, "range": location(home, "len")}
            body = text.index("return value")
            def definition(needle):
                at = text.index(needle, body) + needle.index("len")
                return self.session.result("textDocument/definition",
                                           {"textDocument": {"uri": uri}, "position": position(text, at)})
            with self.subTest(imported=imported):
                self.assertEqual(definition("value.len()"), method)
                self.assertEqual(definition("value.len +"), field)
                self.assertEqual(definition("text.len()"), method)
                self.assertEqual(definition("make().len()"), method)
                # A generic method is named before its `<...>` list, not by its bound.
                self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri},
                    "position": position(text, text.index("value.count(", body) + len("value."))}),
                    {"uri": home_uri, "range": location(home, "count")})
                # `Box<Text>.get()` returns `T`, substituted to `Text`.
                self.assertEqual(definition("get().len()"), method)
                # A type receiver written with arguments: `Box<Text>.wrap(...)`.
                self.assertEqual(self.session.result("textDocument/definition", {"textDocument": {"uri": uri},
                    "position": position(text, text.index("Box<Text>.wrap", body) + len("Box<Text>."))}),
                    {"uri": home_uri, "range": location(home, "wrap")})
                self.assertEqual(definition("wrap(value).get().len()"), method)
                def hover(needle, skip):
                    at = text.index(needle, body) + skip
                    return self.session.result("textDocument/hover", {"textDocument": {"uri": uri},
                        "position": position(text, at)})["contents"]["value"]
                self.assertIn("i64 len(", hover("make().len()", len("make().")))
                self.assertIn("Text get(&self)", hover("boxed.get()", len("boxed.")))
                # Generic fields hover with the receiver's type argument, not `T`.
                self.assertIn("Text item", hover("boxed.item", len("boxed.")))
                self.assertIn("Box<Text> wrap(Text item)", hover("Text>.wrap", len("Text>.")))

    def test_chained_members_resolve_receiver_identity_despite_shadowing(self):
        model = ('struct Leaf { i32 real; }\nstruct Decoy { i32 real; i32 missing; }\n'
                 'struct Branch { Leaf child; }\nstruct Root { Branch branch; }\n')
        calls = ('i32 read(Root root, Decoy child, Decoy branch) {\n'
                 ' return root.branch.child.real + root.branch.child.missing + child.real;\n}\n')
        for imported in (False, True):
            model_uri = self.open(model, "chain_model.ag") if imported else None
            text = ("import chain_model;\n" if imported else model) + calls
            uri = self.open(text, "chain-imported.ag" if imported else "chain-local.ag")
            declaration_uri = model_uri or uri
            declaration_text = model if imported else text
            at = text.index("real", text.index("return root"))
            target = {"textDocument": {"uri": uri}, "position": position(text, at)}
            with self.subTest(imported=imported):
                self.assertEqual(self.session.result("textDocument/definition", target), {
                    "uri": declaration_uri, "range": location(declaration_text, "real")})
                missing = self.at(uri, text, "missing", text.index("return root"))
                self.assertIsNone(self.session.result("textDocument/definition", missing))
                self.assertIsNone(self.session.result("textDocument/prepareRename", missing))
                self.assertEqual(self.session.result("textDocument/references", {
                    **missing, "context": {"includeDeclaration": True}}), [])
                renamed = self.session.result("textDocument/rename", {**target, "newName": "actual"})
                expected = {declaration_uri: [{"range": location(declaration_text, "real"), "newText": "actual"}]}
                expected.setdefault(uri, []).append({"range": location(text, "real", at), "newText": "actual"})
                self.assertEqual(renamed, {"changes": expected})
                completion = self.session.result("textDocument/completion", target)["items"]
                self.assertEqual({item["label"] for item in completion}, {"real"})
            self.session.send("textDocument/didClose", {"textDocument": {"uri": uri}})
            if imported:
                self.session.send("textDocument/didClose", {"textDocument": {"uri": model_uri}})


    def capable_session(self, text=None, workspace=None, window=None, init_options=None, with_root=True):
        """A session whose initialize advertises extra client capabilities."""
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        capabilities = {"textDocument": {
            "hover": {"contentFormat": ["markdown", "plaintext"]},
            "completion": {"completionItem": {"documentationFormat": ["markdown"]}},
            "signatureHelp": {"signatureInformation": {"documentationFormat": ["markdown"]}},
            "documentSymbol": {"hierarchicalDocumentSymbolSupport": True},
            "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix", "refactor"]}}},
            "documentLink": {"tooltipSupport": True},
            "publishDiagnostics": {"versionSupport": True, "relatedInformation": True},
            "semanticTokens": semantic_capability(),
        }, "workspace": {"workspaceFolders": True}}
        if text:
            capabilities["textDocument"].update(text)
        if workspace:
            capabilities["workspace"].update(workspace)
        if window:
            capabilities["window"] = window
        params = {"processId": None, "capabilities": capabilities}
        if with_root:
            params["rootUri"] = self.root.as_uri()
        if init_options is not None:
            params["initializationOptions"] = init_options
        advertised = session.result("initialize", params)["capabilities"]
        session.send("initialized", {})
        return session, advertised

    def open_in(self, session, text, name="main.ag", version=1):
        uri = (self.root / name).as_uri()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": version, "text": text,
        }})
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        return uri

    def test_hover_docstrings_param_annotations_and_attachment_rule(self):
        text = (
            "/// Adds two values.\n"
            "/// $1 : the first addend\n"
            "/// $2 : the second addend\n"
            "i32 add(i32 a, i32 b) { return a + b; }\n"
            "\n"
            "/// A documented global.\n"
            "/// $1 : an annotation with no parameter\n"
            "i32 counter = 0;\n"
            "\n"
            "/// Detached block.\n"
            "\n"
            "i32 detached() { return 0; }\n"
        )
        uri = self.open(text)
        var_hover = self.session.result("textDocument/hover", self.at(uri, text, "counter"))["contents"]["value"]
        self.assertIn("A documented global.", var_hover)
        # An annotation with no matching parameter keeps its `$n` label.
        self.assertIn("- `$1` — an annotation with no parameter", var_hover)
        hover = self.session.result("textDocument/hover", self.at(uri, text, "add", text.index("i32 add")))
        value = hover["contents"]["value"]
        self.assertIn("```silver\ni32 add(i32 a, i32 b)\n```", value)
        self.assertIn("Adds two values.", value)
        # $n annotations map onto parameter names in a Parameters section.
        self.assertIn("**Parameters**\n- `a` — the first addend\n- `b` — the second addend", value)
        # Prose keeps its indentation, so an indented example in a block
        # comment still renders as code.
        block = "/** Adds two values.\n\n    add(1, 2);\n*/\ni32 add(i32 a, i32 b) { return a + b; }\n"
        block_uri = self.open(block, "doc-block-indent.ag")
        block_hover = self.session.result("textDocument/hover", self.at(block_uri, block, "add", block.index("i32 add")))
        self.assertIn("\n    add(1, 2);", block_hover["contents"]["value"])
        # An empty line between the comment block and the item detaches it.
        detached = self.session.result("textDocument/hover", self.at(uri, text, "detached"))["contents"]["value"]
        self.assertNotIn("Detached block", detached)

    def test_hover_and_signature_help_spell_bound_sets(self):
        # Bound sets read back as written (#188), not as the parser's
        # internal `T: A + B`.
        text = ("trait Named { i64 id(&self); }\ntrait Aged { i64 age(&self); }\n"
                "trait Source<X> { X get(&self); }\n"
                "i64 both<T{Named, Aged}, U>(&T value, U other) where U{Source<i64>} {\n"
                " return value.id() + other.get();\n}\n"
                "struct Holder<T{Named}> { T value; }\n"
                "struct Pair<T{Named, Aged}, U> { T first; U second; }\n"
                "i64 second_of(Pair<i64, bool> pair) { return pair.second ? 1 : 0; }\n"
                "i64 main() { return both(0, 0); }\n")
        uri = self.open(text, "bound-set-hover.ag")
        hover = self.session.result("textDocument/hover", self.at(uri, text, "both"))["contents"]["value"]
        self.assertIn("i64 both<T{Named, Aged}, U>(&T value, U other) where U{Source<i64>}", hover)
        holder = self.session.result("textDocument/hover", self.at(uri, text, "Holder"))["contents"]["value"]
        self.assertIn("Holder<T{Named}>", holder)
        # A comma inside a bound set does not split the parameter list, so
        # the field still takes the receiver's second argument.
        field = text.index("pair.second") + len("pair.")
        second = self.session.result("textDocument/hover",
                                     {"textDocument": {"uri": uri}, "position": position(text, field)})
        self.assertIn("bool second", second["contents"]["value"])
        call = text.index("0, 0)")
        signature = self.session.result("textDocument/signatureHelp",
                                        {"textDocument": {"uri": uri}, "position": position(text, call)})
        self.assertIn("both<T{Named, Aged}, U>", signature["signatures"][0]["label"])

    def test_macro_completion_and_builtin_macro_hover(self):
        text = ('macro twice(i32 v) { return v + v; }\n'
                'i32 main() {\n'
                '    @println("x");\n'
                '    @tw\n'
                '    return 0;\n'
                '}\n')
        uri = self.open(text)
        at_macro = text.index("@tw")
        completion = self.session.result("textDocument/completion", {
            "textDocument": {"uri": uri}, "position": position(text, at_macro + 3)})
        labels = {item["label"] for item in completion["items"]}
        self.assertEqual(labels, {"@twice"})  # user macro from the same document
        item = completion["items"][0]
        # The '@' is part of the replaced span, so the edit yields a single '@'.
        self.assertEqual(item["textEdit"]["newText"], "@twice")
        self.assertEqual(item["textEdit"]["range"]["start"], position(text, at_macro))
        # With an empty prefix right after '@', every builtin macro is offered.
        at_at = text.index("@println")
        all_macros = self.session.result("textDocument/completion", {
            "textDocument": {"uri": uri}, "position": position(text, at_at + 1)})
        builtin_labels = {item["label"] for item in all_macros["items"]}
        self.assertIn("@println", builtin_labels)
        self.assertIn("@assert", builtin_labels)
        self.assertIn("@twice", builtin_labels)
        hover = self.session.result("textDocument/hover", {
            "textDocument": {"uri": uri}, "position": position(text, text.index("println") + 2)})
        value = hover["contents"]["value"]
        self.assertIn("@println(...)", value)
        self.assertIn("Print a format string to stdout", value)
        # No macro hover inside string literals.
        literal_uri = self.open('i32 main() { str s = "email @println"; return 0; }\n', "literal.ag")
        literal = 'i32 main() { str s = "email @println"; return 0; }\n'
        self.assertIsNone(self.session.result("textDocument/hover", {
            "textDocument": {"uri": literal_uri}, "position": position(literal, literal.index("println") + 2)}))
        # A documented user macro hovers with its doc block and $n annotations.
        macro_doc_uri = self.open(
            "/// Doubles a value.\n/// $1 : the value to double\nmacro twice(i32 v) { return v + v; }\n"
            "i32 main() { return @twice(2); }\n", "macrodoc.ag")
        macro_doc = ("/// Doubles a value.\n/// $1 : the value to double\n"
                     "macro twice(i32 v) { return v + v; }\ni32 main() { return @twice(2); }\n")
        macro_hover = self.session.result("textDocument/hover", {
            "textDocument": {"uri": macro_doc_uri}, "position": position(macro_doc, macro_doc.index("twice", macro_doc.index("@twice")) + 2)})
        macro_value = macro_hover["contents"]["value"]
        self.assertIn("macro twice(i32 v)", macro_value)
        self.assertIn("Doubles a value.", macro_value)
        self.assertIn("**Parameters**\n- `v` — the value to double", macro_value)
        # A macro and a function may share a name: `@twice` resolves to the
        # macro, a plain `twice` call to the function, and neither hides the other.
        shared = ("/// Doubles a value.\nmacro twice(i32 v) { return v + v; }\n"
                  "/// An ordinary function.\ni32 twice(i32 v) { return v * 2; }\n"
                  "i32 main() { i32 a = @twice(2); return twice(3) + a; }\n")
        shared_uri = self.open(shared, "macro-shared-name.ag")
        plain_call = self.at(shared_uri, shared, "twice", shared.index("twice(3)"))
        function_hover = self.session.result("textDocument/hover", plain_call)["contents"]["value"]
        self.assertIn("i32 twice(i32 v)", function_hover)
        self.assertIn("An ordinary function.", function_hover)
        self.assertEqual(self.session.result("textDocument/definition", plain_call)["range"],
                         location(shared, "twice", shared.index("i32 twice")))
        macro_call = self.at(shared_uri, shared, "twice", shared.index("@twice"))
        self.assertIn("macro twice(i32 v)", self.session.result("textDocument/hover", macro_call)["contents"]["value"])
        self.assertEqual(self.session.result("textDocument/definition", macro_call)["range"],
                         location(shared, "twice", shared.index("macro twice")))
        labels = [item["label"] for item in self.session.result("textDocument/completion", {
            "textDocument": {"uri": shared_uri}, "position": position(shared, shared.index("twice(3)") + 2)})["items"]]
        self.assertEqual(labels.count("twice"), 1)
        # Signature help inside a macro call lists the macro's parameters.
        help_result = self.session.result("textDocument/signatureHelp", {
            "textDocument": {"uri": shared_uri}, "position": position(shared, shared.index("@twice(") + len("@twice("))})
        self.assertEqual([p["label"] for p in help_result["signatures"][0]["parameters"]], ["i32 v"])
        # `macro ReturnType name(...)`: the name is the identifier before the parameters.
        typed = ("/// Doubles a value.\nmacro i32 double_it(i32 value) { return value + value; }\n"
                 "i32 main() { return @double_it(2); }\n")
        typed_uri = self.open(typed, "macro-typed.ag")
        typed_call = self.at(typed_uri, typed, "double_it", typed.index("@double_it"))
        typed_hover = self.session.result("textDocument/hover", typed_call)["contents"]["value"]
        self.assertIn("macro i32 double_it(i32 value)", typed_hover)
        self.assertIn("Doubles a value.", typed_hover)
        self.assertEqual(self.session.result("textDocument/definition", typed_call)["range"],
                         location(typed, "double_it"))
        typed_items = self.session.result("textDocument/completion", {
            "textDocument": {"uri": typed_uri}, "position": position(typed, typed.index("@double_it") + 2)})["items"]
        self.assertIn("@double_it", [item["label"] for item in typed_items])
        self.assertNotIn("@i32", [item["label"] for item in typed_items])
        typed_help = self.session.result("textDocument/signatureHelp", {
            "textDocument": {"uri": typed_uri}, "position": position(typed, typed.index("@double_it(") + len("@double_it("))})
        self.assertEqual([p["label"] for p in typed_help["signatures"][0]["parameters"]], ["i32 value"])
        # Auto-import offers another file's functions, never its macros: the
        # inserted call would lack `@`.
        (self.root / "macro_provider.ag").write_text(
            "macro zz_macro_export(i32 v) { return v + v; }\ni32 zz_function_export() { return 1; }\n")
        self.session.send("workspace/didChangeWatchedFiles", {"changes": [
            {"uri": (self.root / "macro_provider.ag").as_uri(), "type": 1}]})
        consumer = "i32 main() { return zz_; }\n"
        consumer_uri = self.open(consumer, "macro_consumer.ag")
        offered = [item["label"] for item in self.session.result("textDocument/completion", {
            "textDocument": {"uri": consumer_uri}, "position": position(consumer, consumer.index("zz_") + 3)})["items"]]
        self.assertIn("zz_function_export", offered)
        self.assertNotIn("zz_macro_export", offered)

    def test_server_help_and_version_flags(self):
        for flag, needle in (("--help", "Usage: aglsp"), ("-h", "Usage: aglsp"),
                             ("--version", "aglsp 0.3.1"), ("-V", "aglsp 0.3.1")):
            with self.subTest(flag=flag):
                out = subprocess.run([str(self.binary), flag], capture_output=True, text=True, timeout=10)
                self.assertEqual(out.returncode, 0, (flag, out.stderr))
                self.assertIn(needle, out.stdout)
        # `--stdio` is the LSP-defined transport flag: accepted without a warning.
        out = subprocess.run([str(self.binary), "--stdio"], input="", capture_output=True, text=True, timeout=10)
        self.assertNotIn("unknown argument", out.stderr)
        out = subprocess.run([str(self.binary), "--bogus"], input="", capture_output=True, text=True, timeout=10)
        self.assertIn("ignoring unknown argument '--bogus'", out.stderr)

    def test_save_will_save_and_include_text(self):
        session, caps = self.capable_session(text={
            "synchronization": {"willSave": True, "willSaveWaitUntil": True},
            "save": {"includeText": True},
        })
        sync = caps["textDocumentSync"]
        self.assertEqual(sync["save"], {"includeText": True})
        self.assertIs(sync["willSave"], True)
        self.assertIs(sync["willSaveWaitUntil"], True)
        text = "i32 main() { return 1; }\n"
        uri = self.open_in(session, text)
        session.send("textDocument/willSave", {"textDocument": {"uri": uri}, "reason": 1})
        # Format-on-save expands the single-line body into the canonical layout.
        save_edits = session.result("textDocument/willSaveWaitUntil", {"textDocument": {"uri": uri}, "reason": 1})
        self.assertEqual(apply_edits(text, save_edits), "i32 main() {\n    return 1;\n}\n")
        saved = text + "i32 saved_marker() { return 2; }\n"
        session.send("textDocument/didSave", {"textDocument": {"uri": uri}, "text": saved})
        names = [item["name"] for item in session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})]
        self.assertIn("saved_marker", names)
        # Without includeText the sync capability stays a plain boolean.
        plain, plain_caps = self.capable_session()
        self.assertIs(plain_caps["textDocumentSync"]["save"], True)
        self.assertNotIn("willSave", plain_caps["textDocumentSync"])

    def test_dynamic_capability_registration_roundtrip(self):
        session, _ = self.capable_session()
        self.assertIsNone(session.result("client/registerCapability", {"registrations": [
            {"id": "watch-1", "method": "workspace/didChangeWatchedFiles",
             "registerOptions": {"watchers": [{"globPattern": "**/*.ag"}]}},
            {"id": "cfg-1", "method": "workspace/didChangeConfiguration"},
        ]}))
        self.assertIsNone(session.result("client/unregisterCapability",
                                          {"unregisterations": [{"id": "watch-1"}, {"id": "cfg-1"}]}))
        for bad in ({"registrations": [{"id": 1, "method": "x"}]},
                    {"registrations": [{"id": "x"}]},
                    {"registrations": "no"}):
            self.assertEqual(session.request("client/registerCapability", bad)["error"]["code"], -32602)
        self.assertEqual(session.request("client/unregisterCapability", {"unregisterations": "no"})["error"]["code"], -32602)

    def test_file_operation_will_requests_and_did_notifications(self):
        session, caps = self.capable_session(workspace={"fileOperations": {
            "willCreate": True, "willDelete": True, "willRename": True,
            "didCreate": True, "didRename": True, "didDelete": True,
        }})
        operations = caps["workspace"]["fileOperations"]
        self.assertIn("willCreate", operations)
        self.assertIn("willDelete", operations)
        self.assertIn("willRename", operations)
        # Strict clients (Zed) reject a bare `true`; each must carry filters.
        for name in ("willCreate", "willRename", "willDelete", "didCreate", "didRename", "didDelete"):
            self.assertIsInstance(operations[name]["filters"], list, name)
        self.assertEqual([f["pattern"]["glob"] for f in operations["didCreate"]["filters"]],
                         ["**/*.ag", "**/silver.toml"])
        created = self.root / "created.ag"
        uri = created.as_uri()
        self.assertIsNone(session.result("workspace/willCreateFiles", {"files": [{"uri": uri}]}))
        self.assertIsNone(session.result("workspace/willDeleteFiles", {"files": [{"uri": uri}]}))
        self.assertEqual(session.request("workspace/willCreateFiles", {"files": "no"})["error"]["code"], -32602)
        # Without the client capability the requests are not advertised.
        self.assertEqual(self.session.request("workspace/willCreateFiles", {"files": [{"uri": uri}]})["error"]["code"], -32601)
        created.write_text("i32 created_marker() { return 1; }\n")
        session.send("workspace/didCreateFiles", {"files": [{"uri": uri}]})
        self.assertEqual([s["name"] for s in session.result("workspace/symbol", {"query": "created_marker"})],
                         ["created_marker"])
        renamed = self.root / "renamed.ag"
        os.rename(created, renamed)
        session.send("workspace/didRenameFiles", {"files": [{"oldUri": uri, "newUri": renamed.as_uri()}]})
        self.assertEqual(len(session.result("workspace/symbol", {"query": "created_marker"})), 1)
        os.unlink(renamed)
        session.send("workspace/didDeleteFiles", {"files": [{"uri": renamed.as_uri()}]})
        self.assertEqual(session.result("workspace/symbol", {"query": "created_marker"}), [])

    def test_execute_command_extract_variable_returns_workspace_edit(self):
        self.assertEqual(self.capabilities["workspace"]["executeCommandProvider"]["commands"],
                         ["silver.extractVariable", "silver.openDocument", "silver.runSanitizer"])
        text = "i32 main() { return 40 + 2; }\n"
        uri = self.open(text)
        selection = location(text, "40 + 2")
        result = self.session.result("workspace/executeCommand", {
            "command": "silver.extractVariable",
            "arguments": [uri, {"start": selection["start"], "end": selection["end"]}, "total"],
        })
        self.assertEqual(apply_edits(text, result["changes"][uri]),
                         "i32 main() { let total = 40 + 2; return total; }\n")
        # Without a name a fresh one is minted.
        default = self.session.result("workspace/executeCommand", {
            "command": "silver.extractVariable",
            "arguments": [uri, {"start": selection["start"], "end": selection["end"]}],
        })
        self.assertIn("extracted", apply_edits(text, default["changes"][uri]))
        self.assertEqual(self.session.request("workspace/executeCommand",
                                               {"command": "silver.nope", "arguments": []})["error"]["code"], -32602)
        self.assertEqual(self.session.request("workspace/executeCommand", {"arguments": []})["error"]["code"], -32602)

    def test_execute_command_apply_edit_and_show_document(self):
        session, _ = self.capable_session(workspace={"applyEdit": True}, window={"showDocument": {"support": True}})
        text = "i32 main() { return 40 + 2; }\n"
        uri = self.open_in(session, text)
        selection = location(text, "40 + 2")
        session.send("workspace/executeCommand", {
            "command": "silver.extractVariable",
            "arguments": [uri, {"start": selection["start"], "end": selection["end"]}, "total"],
        }, request_id=900)
        apply_request = session.wait_notification("workspace/applyEdit")
        self.assertEqual(apply_request["params"]["label"], "Extract to variable")
        session.respond(apply_request["id"], {"applied": True})
        self.assertIsNone(session.wait_response(900, "executeCommand")["result"])
        session.send("workspace/executeCommand", {
            "command": "silver.extractVariable",
            "arguments": [uri, {"start": selection["start"], "end": selection["end"]}, "total"],
        }, request_id=901)
        declined = session.wait_notification("workspace/applyEdit")
        session.respond(declined["id"], {"applied": False})
        self.assertEqual(session.wait_response(901, "executeCommand")["error"]["code"], -32802)
        session.send("workspace/executeCommand", {"command": "silver.openDocument", "arguments": [uri]}, request_id=902)
        shown = session.wait_notification("window/showDocument")
        self.assertEqual(shown["params"]["uri"], uri)
        session.respond(shown["id"], {"success": True})
        self.assertEqual(session.wait_response(902, "executeCommand")["result"], {"success": True})

    def test_moniker_and_inline_completion(self):
        session, caps = self.capable_session(text={"moniker": True, "inlineCompletion": True})
        self.assertIs(caps["monikerProvider"], True)
        self.assertIn("inlineCompletionProvider", caps)
        text = "import helper;\ni32 main() { return answer(7); }\n"
        uri = self.open_in(session, text)
        monikers = session.result("textDocument/moniker", {
            "textDocument": {"uri": uri}, "position": position(text, text.index("answer"))})
        self.assertEqual(monikers[0]["scheme"], "silver")
        self.assertEqual(monikers[0]["kind"], "import")
        self.assertTrue(monikers[0]["identifier"].endswith("#answer"))
        self.assertIsNone(session.result("textDocument/moniker", {
            "textDocument": {"uri": uri}, "position": position(text, text.index("\n"))}))
        inline = session.result("textDocument/inlineCompletion", {
            "textDocument": {"uri": uri}, "position": position(text, text.index("ans") + 3)})
        self.assertEqual(len(inline["items"]), 1)
        offered = json.dumps(inline["items"][0])
        self.assertIn("answer", offered)

    def test_work_done_progress_create_and_indexing_reports(self):
        for index in range(60):
            (self.root / f"bulk{index}.ag").write_text(f"i32 bulk_marker_{index}() {{ return {index}; }}\n")
        session, _ = self.capable_session(window={"workDoneProgress": True})
        create = session.wait_notification("window/workDoneProgress/create")
        self.assertEqual(create["params"]["token"], "silver/index")
        session.respond(create["id"], None)
        first = session.wait_notification("$/progress")
        self.assertEqual(first["params"]["token"], "silver/index")
        self.assertEqual(first["params"]["value"]["kind"], "begin")
        self.assertEqual(len(session.result("workspace/symbol", {"query": "bulk_marker_59"})), 1)
        def kinds():
            return [message["params"]["value"]["kind"] for message in [first, *session.notifications]
                    if message.get("method") == "$/progress" and message["params"]["token"] == "silver/index"]
        while "end" not in kinds():
            session.pump()
        self.assertIn("report", kinds())

    def test_configuration_request_and_trace_levels(self):
        session, _ = self.capable_session(workspace={"configuration": True})
        text = "i32 main() { return 1; }\n"
        uri = self.open_in(session, text)
        session.send("workspace/didChangeConfiguration", {"settings": {}})
        request = session.wait_notification("workspace/configuration")
        self.assertEqual(request["params"]["items"][0]["section"], "silver")
        session.respond(request["id"], [{"trace": "verbose"}])
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        traces = [m for m in session.notifications if m.get("method") == "$/logTrace"]
        self.assertTrue(any("documentSymbol" in m["params"]["message"] for m in traces))
        session.send("$/setTrace", {"value": "off"})
        # Drain the trace entry for the $/setTrace message itself, then verify
        # that later requests are no longer traced.
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        session.notifications.clear()
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertFalse(any(m.get("method") == "$/logTrace" for m in session.notifications))
        session.send("$/setTrace", {"value": "bogus"})
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        session.notifications.clear()
        session.result("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        self.assertFalse(any(m.get("method") == "$/logTrace" for m in session.notifications))

    def test_workspace_folders_request_when_no_root_supplied(self):
        session = Session(self.binary, self.root, env=self.clean_env())
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None,
                                      "capabilities": {"workspace": {"workspaceFolders": True}}})
        session.send("initialized", {})
        request = session.wait_notification("workspace/workspaceFolders")
        session.respond(request["id"], [{"uri": self.root.as_uri(), "name": self.root.name}])
        self.assertEqual([s["name"] for s in session.result("workspace/symbol", {"query": "answer"})], ["answer"])

    def test_telemetry_events_when_opted_in(self):
        session, _ = self.capable_session(init_options={"telemetry": True})
        startup = session.wait_notification("telemetry/event")
        self.assertEqual(startup["params"]["event"], "startup")
        session.result("shutdown")
        session.send("exit")
        session.process.wait(timeout=10)
        events = [m for m in session.notifications if m.get("method") == "telemetry/event"]
        self.assertEqual(events[-1]["params"]["event"], "shutdown")
        # Without the opt-in no telemetry is sent.
        plain, _ = self.capable_session()
        plain.result("workspace/symbol", {"query": "answer"})
        self.assertFalse(any(m.get("method") == "telemetry/event" for m in plain.notifications))

    def test_code_lens_and_folding_refresh_requests(self):
        session, _ = self.capable_session(workspace={
            "codeLens": {"refreshSupport": True}, "foldingRange": {"refreshSupport": True}})
        self.open_in(session, "i32 main() { return 1; }\n")
        session.settle()
        methods = [m["method"] for m in session.notifications if str(m.get("method", "")).endswith("/refresh")]
        self.assertIn("workspace/codeLens/refresh", methods)
        self.assertIn("workspace/foldingRange/refresh", methods)

    def test_manifest_change_prompts_reload_via_show_message_request(self):
        manifest = self.root / "silver.toml"
        manifest.write_text('name = "project"\nversion = "1"\n')
        (self.root / "api.ag").write_text("i32 prompted_marker() { return 1; }\n")
        session = self.folder_session([self.root])
        self.assertEqual(len(session.result("workspace/symbol", {"query": "prompted_marker"})), 1)
        manifest.write_text('name = "project"\nversion = "2"\n')
        session.send("workspace/didChangeWatchedFiles", {"changes": [{"uri": manifest.as_uri(), "type": 2}]})
        prompt = session.wait_notification("window/showMessageRequest")
        self.assertIn("manifest", prompt["params"]["message"])
        self.assertTrue(any(m.get("method") == "window/showMessage" for m in session.notifications))
        session.respond(prompt["id"], {"title": "Reload workspace"})
        self.assertEqual(len(session.result("workspace/symbol", {"query": "prompted_marker"})), 1)

    def test_static_sanitizer_diagnostics_and_quick_fixes(self):
        repo = Path(__file__).resolve().parent.parent
        env = self.clean_env()
        env["SILVER_SYSROOT"] = str(repo)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {
            "processId": None,
            "rootUri": self.root.as_uri(),
            "capabilities": {
                "textDocument": {
                    "publishDiagnostics": {"relatedInformation": True},
                    "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}},
                }
            },
        })
        session.send("initialized", {})
        text = (
            "import std.mem.alloc;\n"
            "void important() {}\n"
            "void one_line() { i32* inline_p = alloc<i32>(1); }\n"
            "void deferred_twice() {\n"
            "    i32* dd = alloc<i32>(1);\n"
            "    defer free(dd);\n"
            "    free(dd);\n"
            "}\n"
            "void overwritten() {\n"
            "    i32* ow = alloc<i32>(1);\n"
            "    ow = alloc<i32>(1);\n"
            "    free(ow);\n"
            "}\n"
            "struct Node { Node* next; }\n"
            "void walk() {\n"
            "    Node* nd = alloc<Node>(1);\n"
            "    nd.next = (Node*)0;\n"
            "    nd = nd.next;\n"
            "    Node* nc = alloc<Node>(1);\n"
            "    nc.next = (Node*)0;\n"
            "    nc = /* ; */ nc.next;\n"
            "    i32* cp = alloc<i32>(2);\n"
            "    cp += 1;\n"
            "}\n"
            "void two_on_line() {\n"
            "    i32* tp = (i32*)0;\n"
            "    *tp = 1; i32 extra = 2;\n"
            "    i32 again = extra;\n"
            "}\n"
            "void main() {\n"
            "    i32 arr[3] = { 1, 2, 3 };\n"
            "    i32 oob = arr[5];\n"
            "    i32* np = (i32*)0;\n"
            "    *np = 1;\n"
            "    i32 nv = *np;\n"
            "    i32* u = alloc<i32>(1);\n"
            "    free(u);\n"
            "    i32 uv = *u;\n"
            "    i32* d = alloc<i32>(1);\n"
            "    free(d);\n"
            "    free(d); important();\n"
            "    i32* leaked = alloc<i32>(4);\n"
            "    *leaked = 1;\n"
            "}\n"
        )
        uri = self.open_in(session, text)
        diags = session.published(uri)["diagnostics"]
        msgs = [d["message"] for d in diags]
        for expected in (
            "sanitizer[bounds]",
            "sanitizer[null-deref]",
            "sanitizer[use-after-free]",
            "sanitizer[double-free]",
            "sanitizer[leak]",
        ):
            self.assertTrue(
                any(expected in m for m in msgs),
                f"expected {expected} in diagnostics, got: {msgs}",
            )
        leak_diag = next(d for d in diags if "sanitizer[leak]" in d["message"] and "'leaked'" in d["message"])
        self.assertTrue(leak_diag.get("relatedInformation"), "expected relatedInformation on leak diagnostic")

        # Quick fix for leak: Add defer free(leaked);
        leak_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": leak_diag["range"],
            "context": {"diagnostics": [leak_diag], "only": ["quickfix"]},
        })
        leak_fix = next((a for a in leak_actions if "defer free(leaked)" in a["title"]), None)
        self.assertIsNotNone(leak_fix, f"expected defer free quickfix, got: {leak_actions}")
        applied_leak = apply_edits(text, leak_fix["edit"]["changes"][uri])
        self.assertIn("    defer free(leaked);\n", applied_leak)

        # An overwrite leak frees the old allocation before the assignment;
        # `defer free(ow);` would free the replacement twice.
        ow_diag = next(d for d in diags if "sanitizer[leak]" in d["message"] and "'ow'" in d["message"])
        ow_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": ow_diag["range"],
            "context": {"diagnostics": [ow_diag], "only": ["quickfix"]},
        })
        self.assertFalse(any("defer free(ow)" in a["title"] for a in ow_actions), ow_actions)
        ow_fix = next((a for a in ow_actions if "Free 'ow' before overwriting" in a["title"]), None)
        self.assertIsNotNone(ow_fix, f"expected free-before-overwrite quickfix, got: {ow_actions}")
        applied_ow = apply_edits(text, ow_fix["edit"]["changes"][uri])
        self.assertIn("    i32* ow = alloc<i32>(1);\n    free(ow);\n    ow = alloc<i32>(1);\n", applied_ow)

        # `nd = nd.next;` reads the old allocation: freeing it first would be
        # a use after free, so no free-before-overwrite action is offered.
        nd_diag = next(d for d in diags if "is overwritten before being freed" in d["message"] and "'nd'" in d["message"])
        nd_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": nd_diag["range"],
            "context": {"diagnostics": [nd_diag], "only": ["quickfix"]},
        })
        self.assertFalse(any("Free 'nd'" in a["title"] or "free(nd)" in a["title"] for a in nd_actions), nd_actions)
        # The same holds when a block comment hides the read, and for a
        # compound assignment, which reads `cp` implicitly.
        for name in ("nc", "cp"):
            name_diag = next(d for d in diags if "is overwritten before being freed" in d["message"] and f"'{name}'" in d["message"])
            name_actions = session.result("textDocument/codeAction", {
                "textDocument": {"uri": uri},
                "range": name_diag["range"],
                "context": {"diagnostics": [name_diag], "only": ["quickfix"]},
            })
            self.assertFalse(any(f"Free '{name}'" in a["title"] for a in name_actions), name_actions)

        # A null guard must not wrap a line holding a second statement: `extra`
        # would move into the guard's scope.
        tp_diag = next(d for d in diags if "sanitizer[null-deref]" in d["message"] and "'tp'" in d["message"])
        tp_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": tp_diag["range"],
            "context": {"diagnostics": [tp_diag], "only": ["quickfix"]},
        })
        self.assertFalse(any("Guard 'tp'" in a["title"] for a in tp_actions), tp_actions)

        # Quick fix for inline-block leak inserts inside the block before `}`.
        inline_diag = next(d for d in diags if "sanitizer[leak]" in d["message"] and "'inline_p'" in d["message"])
        inline_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": inline_diag["range"],
            "context": {"diagnostics": [inline_diag], "only": ["quickfix"]},
        })
        inline_fix = next((a for a in inline_actions if "defer free(inline_p)" in a["title"]), None)
        self.assertIsNotNone(inline_fix, f"expected inline defer free quickfix, got: {inline_actions}")
        applied_inline = apply_edits(text, inline_fix["edit"]["changes"][uri])
        self.assertIn("alloc<i32>(1); defer free(inline_p); }", applied_inline)

        # Quick fix for double-free deletes only `free(d);`, preserving `important();`.
        df_diag = next(d for d in diags if "sanitizer[double-free]" in d["message"] and "'d'" in d["message"])
        df_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": df_diag["range"],
            "context": {"diagnostics": [df_diag], "only": ["quickfix"]},
        })
        df_fix = next((a for a in df_actions if "Remove duplicate free(d)" in a["title"]), None)
        self.assertIsNotNone(df_fix, f"expected remove duplicate free quickfix, got: {df_actions}")
        applied_df = apply_edits(text, df_fix["edit"]["changes"][uri])
        self.assertEqual(applied_df.count("free(d);"), 1)
        self.assertIn("    important();\n", applied_df)

        # The deferred call is the duplicate here: removing it must also remove
        # `defer`, or the keyword would attach to the next statement.
        ddf_diag = next(d for d in diags if "sanitizer[double-free]" in d["message"] and "'dd'" in d["message"])
        ddf_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": ddf_diag["range"],
            "context": {"diagnostics": [ddf_diag], "only": ["quickfix"]},
        })
        ddf_fix = next((a for a in ddf_actions if "Remove duplicate free(dd)" in a["title"]), None)
        self.assertIsNotNone(ddf_fix, f"expected remove duplicate free(dd) quickfix, got: {ddf_actions}")
        applied_ddf = apply_edits(text, ddf_fix["edit"]["changes"][uri])
        self.assertIn("    i32* dd = alloc<i32>(1);\n    free(dd);\n}\n", applied_ddf)
        self.assertNotIn("defer free(dd)", applied_ddf)

        # Quick fix for null-deref wraps statement `*np = 1;` but does NOT wrap declaration `i32 nv = *np;`.
        nd_diags = [d for d in diags if "sanitizer[null-deref]" in d["message"] and "'np'" in d["message"]]
        nd_diags.sort(key=lambda d: d["range"]["start"]["line"])
        self.assertEqual(len(nd_diags), 2, f"expected 2 null-deref diagnostics, got: {nd_diags}")
        stmt_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": nd_diags[0]["range"],
            "context": {"diagnostics": [nd_diags[0]], "only": ["quickfix"]},
        })
        nd_fix = next((a for a in stmt_actions if "Guard 'np' against null" in a["title"]), None)
        self.assertIsNotNone(nd_fix, f"expected null guard quickfix for `*np = 1;`, got: {stmt_actions}")
        applied_nd = apply_edits(text, nd_fix["edit"]["changes"][uri])
        self.assertIn("if ((i64)np != 0) { *np = 1; }", applied_nd)

        decl_actions = session.result("textDocument/codeAction", {
            "textDocument": {"uri": uri},
            "range": nd_diags[1]["range"],
            "context": {"diagnostics": [nd_diags[1]], "only": ["quickfix"]},
        })
        decl_fix = next((a for a in decl_actions if "Guard 'np' against null" in a["title"]), None)
        self.assertIsNone(decl_fix, f"must not wrap variable declaration in null guard, got: {decl_actions}")

    def test_execute_command_run_sanitizer_publishes_runtime_asan_findings(self):
        repo = Path(__file__).resolve().parent.parent
        agc_path = os.environ.get("SILVER_AGC")
        if not agc_path:
            candidate = repo / "target" / "debug" / "agc"
            if candidate.is_file():
                agc_path = str(candidate)
        if not agc_path or not Path(agc_path).is_file():
            self.skipTest("no agc binary available for silver.runSanitizer test")

        env = self.clean_env()
        env["SILVER_SYSROOT"] = str(repo)
        env["SILVER_AGC"] = agc_path
        run_tmp = self.root / "sanitizer-tmp"
        run_tmp.mkdir()
        env["TMPDIR"] = str(run_tmp)
        cache = tempfile.TemporaryDirectory(prefix="silver-lsp-cache-")
        self.addCleanup(cache.cleanup)
        env["XDG_CACHE_HOME"] = cache.name
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {
            "processId": None,
            "rootUri": self.root.as_uri(),
            "capabilities": {
                "textDocument": {"publishDiagnostics": {"relatedInformation": True, "versionSupport": True}},
            },
        })
        session.send("initialized", {})
        buggy = self.root / "asan_lsp_uaf.ag"
        buggy.write_text(
            "import std.sys.os;\n"
            "import std.mem.alloc;\n"
            "i32 read_at(i32* p) { return *p; }\n"
            "void main() {\n"
            "    sys_write(1, (i64)\"program stdout must not break LSP framing\\n\", 40);\n"
            "    u8 nul[1];\n"
            "    nul[0] = (u8)0;\n"
            "    sys_write(2, (i64)&nul[0], 1); // a NUL before the report must not hide it\n"
            "    i32* p = alloc<i32>(1);\n"
            "    *p = 7;\n"
            "    free(p);\n"
            "    i32 _x = read_at(p);\n"
            "}\n"
        )
        uri = buggy.as_uri()
        root_before = sorted(path.name for path in self.root.iterdir())
        result = session.result("workspace/executeCommand", {
            "command": "silver.runSanitizer",
            "arguments": [uri],
        })
        self.assertFalse(result["ok"], f"expected sanitizer failure, got: {result}")
        # The run links into a private temporary path and removes it; nothing
        # lands in the server's working directory.
        self.assertEqual(sorted(path.name for path in self.root.iterdir()), root_before)
        self.assertEqual(list(run_tmp.iterdir()), [])
        self.assertGreaterEqual(result["findings"], 1)
        published = [
            m["params"] for m in session.notifications
            if m.get("method") == "textDocument/publishDiagnostics"
            and m.get("params", {}).get("uri") == uri
        ]
        self.assertTrue(published, "expected publishDiagnostics from silver.runSanitizer")
        diags = published[-1]["diagnostics"]
        self.assertTrue(
            any(d.get("source") == "silver-asan" and "heap-use-after-free" in d.get("message", "") for d in diags),
            f"expected silver-asan heap-use-after-free diagnostic, got: {diags}",
        )
        self.assertEqual(result["withheld"], 0)
        self.assertFalse(result["incomplete"])

        # Editing the file makes the runtime locations stale: the next report
        # keeps checker diagnostics but drops the silver-asan ones.
        text = buggy.read_text()
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "silver", "version": 1, "text": text}})
        session.published(uri, 1)
        result = session.result("workspace/executeCommand", {
            "command": "silver.runSanitizer",
            "arguments": [uri],
        })
        self.assertGreaterEqual(result["findings"], 1)
        self.assertTrue(any(d.get("source") == "silver-asan" for d in session.diagnostics[uri]["diagnostics"]))
        session.send("textDocument/didChange", {
            "textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{"text": "// moved\n" + text}]})
        after_edit = session.published(uri, 2)["diagnostics"]
        self.assertFalse(any(d.get("source") == "silver-asan" for d in after_edit),
                         f"stale silver-asan diagnostics survived an edit: {after_edit}")

        # The run compiles the saved file, which no longer matches the editor
        # text, so its locations are withheld instead of being installed.
        result = session.result("workspace/executeCommand", {
            "command": "silver.runSanitizer",
            "arguments": [uri],
        })
        self.assertGreaterEqual(result["withheld"], 1, f"expected withheld findings, got: {result}")
        self.assertFalse(any(d.get("source") == "silver-asan" for d in session.diagnostics[uri]["diagnostics"]))

        # A program that itself exits 127 is a completed run, not a launch
        # failure of `agc` (which reports -32603).
        exits_127 = self.root / "exits_127.ag"
        exits_127.write_text("i32 main() { return 127; }\n")
        result = session.result("workspace/executeCommand", {
            "command": "silver.runSanitizer",
            "arguments": [exits_127.as_uri()],
        })
        self.assertEqual((result["ok"], result["exitCode"], result["findings"]), (False, 127, 0), result)

    def test_execute_command_run_sanitizer_withholds_locations_from_changed_files(self):
        repo = Path(__file__).resolve().parent.parent
        agc_path = os.environ.get("SILVER_AGC")
        if not agc_path:
            candidate = repo / "target" / "debug" / "agc"
            if candidate.is_file():
                agc_path = str(candidate)
        if not agc_path or not Path(agc_path).is_file():
            self.skipTest("no agc binary available for silver.runSanitizer test")

        env = self.clean_env()
        env["SILVER_SYSROOT"] = str(repo)
        env["SILVER_AGC"] = agc_path
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {
            "processId": None,
            "rootUri": self.root.as_uri(),
            "capabilities": {
                "textDocument": {"publishDiagnostics": {"relatedInformation": True, "versionSupport": True}},
            },
        })
        session.send("initialized", {})
        helper = self.root / "asan_cell.ag"
        helper_text = (
            "import std.mem.alloc;\n"
            "i32* make_cell() {\n"
            "    i32* p = alloc<i32>(1);\n"
            "    *p = 7;\n"
            "    return p;\n"
            "}\n"
            "void drop_cell(i32* p) { free(p); }\n"
        )
        helper.write_text(helper_text)
        main = self.root / "asan_cell_main.ag"
        main.write_text(
            "import asan_cell;\n"
            "i32 read_at(i32* p) { return *p; }\n"
            "void main() {\n"
            "    i32* p = make_cell();\n"
            "    drop_cell(p);\n"
            "    i32 _x = read_at(p);\n"
            "}\n"
        )
        uri = main.as_uri()

        def run():
            return session.result("workspace/executeCommand", {
                "command": "silver.runSanitizer",
                "arguments": [uri],
            })

        def asan_related_uris():
            diags = [d for d in session.diagnostics[uri]["diagnostics"] if d.get("source") == "silver-asan"]
            self.assertTrue(diags, f"expected silver-asan diagnostics, got: {session.diagnostics[uri]}")
            return {r["location"]["uri"] for d in diags for r in d.get("relatedInformation", [])}

        result = run()
        self.assertEqual(result["withheld"], 0, result)
        self.assertIn(helper.as_uri(), asan_related_uris())

        # Unsaved edits to the imported file move its lines: its allocation and
        # free locations are dropped, the finding in the unchanged file stays.
        session.send("textDocument/didOpen", {"textDocument": {
            "uri": helper.as_uri(), "languageId": "silver", "version": 1,
            "text": "// moved\n" + helper_text}})
        session.published(helper.as_uri(), 1)
        result = run()
        self.assertEqual(result["withheld"], 0, result)
        self.assertNotIn(helper.as_uri(), asan_related_uris())
        session.send("textDocument/didClose", {"textDocument": {"uri": helper.as_uri()}})

        # A file modified on disk after `agc` started may not be the source it
        # compiled. A future mtime stands in for an edit made during the run.
        future = time.time() + 3600
        os.utime(main, (future, future))
        result = run()
        self.assertGreaterEqual(result["findings"], 1, result)
        self.assertEqual(result["withheld"], result["findings"], result)

    def test_execute_command_run_sanitizer_reports_a_compiler_that_cannot_execute(self):
        not_executable = self.root / "agc-not-executable"
        not_executable.write_text("not a program\n")
        not_executable.chmod(0o644)
        env = self.clean_env()
        env["SILVER_AGC"] = str(not_executable)
        session = Session(self.binary, self.root, env=env)
        self.addCleanup(session.close)
        session.result("initialize", {"processId": None, "rootUri": self.root.as_uri(), "capabilities": {}})
        session.send("initialized", {})
        source = self.root / "exec_failure.ag"
        source.write_text("void main() {}\n")
        response = session.request("workspace/executeCommand", {
            "command": "silver.runSanitizer",
            "arguments": [source.as_uri()],
        })
        self.assertEqual(response.get("error", {}).get("code"), -32603, f"expected launch error, got: {response}")

    def offered(self, uri, text, word, kind):
        """The actions of `kind` at `word`, by title, as the text each leaves."""
        actions = self.session.result("textDocument/codeAction", {"textDocument": {"uri": uri},
            "range": {"start": location(text, word)["start"], "end": location(text, word)["start"]},
            "context": {"diagnostics": [], "only": [kind]}})
        return {action["title"]: apply_edits(text, action["edit"]["changes"][uri]) for action in actions}

    def assert_checks_clean(self, uri, text, version):
        self.session.send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                                                     "contentChanges": [{"text": text}]})
        self.assertEqual(self.session.published(uri, version)["diagnostics"], [], text)

    def test_quickfix_takes_the_suggested_name(self):
        text = "i32 helper() { return 1; }\ni32 main() {\n    return helpr();\n}\n"
        uri = self.open(text)
        self.session.published(uri, 1)
        fixed = self.offered(uri, text, "helpr", "quickfix")["Change to 'helper'"]
        self.assertEqual(fixed, text.replace("helpr()", "helper()"))
        self.assert_checks_clean(uri, fixed, 2)

    def test_quickfix_adds_the_missing_match_arms(self):
        text = ("enum E { A; B(i32, bool); C { i32 n; }; }\n"
                "void f(E e) {\n    match e {\n        A : {} // first\n    }\n}\n"
                "i32 main() { return 0; }\n")
        uri = self.open(text)
        self.session.published(uri, 1)
        fixed = self.offered(uri, text, "match", "quickfix")["Add missing match arms"]
        self.assertIn("        A : {}, // first\n        B(_, _) : {},\n        C : {},\n    }\n", fixed)
        self.assert_checks_clean(uri, fixed, 2)

    def test_rewrite_adds_the_trait_methods_an_impl_lacks(self):
        text = ("trait Shape<T> {\n    void grow(&mut self, T by);\n    void reset(&mut self);\n"
                "    i32 sides(&self) { return 4; }\n}\n"
                "struct Square { i32 side; }\n"
                "impl Shape<i64> for Square {\n    void reset(&mut self) { self.side = 0; }\n}\n"
                "i32 main() { return 0; }\n")
        uri = self.open(text)
        self.session.published(uri, 1)
        # An overload is missing until its own parameter types are implemented.
        overloads = ("trait Pick { i32 pick(&self, i32 value); i32 pick(&self, bool flag); }\nstruct Own {}\n"
                     "impl Pick for Own {\n    i32 pick(&self, i32 other) { return other; }\n}\n")
        overloads_uri = self.open(overloads, "overloads.ag")
        stub = self.offered(overloads_uri, overloads, "Own {\n", "refactor.rewrite")["Add the missing methods of Pick"]
        self.assertIn("    i32 pick(&self, bool flag) {\n    }\n}", stub)
        self.assertEqual(stub.count("i32 value"), 1)
        fixed = self.offered(uri, text, "Square {\n", "refactor.rewrite")["Add the missing methods of Shape"]
        self.assertIn("{ self.side = 0; }\n    void grow(&mut self, i64 by) {\n    }\n}\n", fixed)
        self.assertNotIn("sides", fixed.split("impl")[1])
        self.assertEqual(self.offered(uri, text, "side;", "refactor.rewrite"), {})

    def test_hover_shows_struct_layout_and_field_offsets(self):
        text = ("struct Header { u8 tag; i64 length; u16 flags; }\n"
                "i32 main() { Header h = { .tag = 1 }; return (i32)h.length; }\n")
        uri = self.open(text)
        shown = lambda word: self.session.result("textDocument/hover", self.at(uri, text, word))["contents"]["value"]
        self.assertIn("size 24, align 8", shown("Header h"))
        self.assertIn("offset 8, size 8, align 8", shown("length;"))


def scenarios(suite):
    for test in suite:
        yield from scenarios(test) if isinstance(test, unittest.TestSuite) else [test]


def configure(server, stdlib_root):
    NativeLsp.binary = server
    NativeLsp.stdlib_root = stdlib_root


def run_scenario(test):
    stream = io.StringIO()
    result = unittest.TextTestRunner(stream=stream, verbosity=0).run(test)
    return test.id().rsplit(".", 1)[-1], result.wasSuccessful(), bool(result.skipped), stream.getvalue()


class ParallelRunner:
    """A unittest runner that gives each selected scenario to a worker process."""
    jobs = 1

    def __init__(self, verbosity=1, **_):
        self.verbosity = verbosity
        self.failures = self.testsRun = 0
        self.skipped = []

    def wasSuccessful(self):
        return not self.failures

    def run(self, suite):
        tests = list(scenarios(suite))
        self.testsRun = len(tests)
        started = time.monotonic()
        with concurrent.futures.ProcessPoolExecutor(
                self.jobs, initializer=configure, initargs=(NativeLsp.binary, NativeLsp.stdlib_root)) as pool:
            for future in concurrent.futures.as_completed([pool.submit(run_scenario, test) for test in tests]):
                name, ok, skip, output = future.result()
                self.failures += not ok
                if skip:
                    self.skipped.append(name)
                if not ok:
                    print(output, end="", flush=True)
                if self.verbosity > 1:
                    print(f"{name} ... {'skipped' if skip else 'ok' if ok else 'FAIL'}", flush=True)
        print(f"Ran {len(tests)} scenarios in {time.monotonic() - started:.1f}s: "
              f"{self.failures} failed, {len(self.skipped)} skipped")
        return self


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, epilog=(
        "Extra arguments are forwarded to unittest: `-k <substring>` runs only matching "
        "scenarios, `-v` prints each scenario as it runs. `--list` prints every scenario "
        "name and exits without starting a server."))
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count(),
                        help="Scenarios to run at the same time (default: CPU count)")
    parser.add_argument("--server", type=Path, help="Path to the aglsp binary under test")
    parser.add_argument("--stdlib-root", type=Path, help="Also check discovery of an installed stdlib without SILVER_SYSROOT")
    parser.add_argument("--list", action="store_true", help="List protocol scenarios and exit")
    args, rest = parser.parse_known_args()
    if args.list:
        names = sorted(name for name in dir(NativeLsp) if name.startswith("test_"))
        print(f"{len(names)} scenarios:")
        for name in names:
            print(f"  {name}")
        raise SystemExit(0)
    if args.server is None:
        parser.error("--server is required unless --list is given")
    if args.jobs < 1:
        parser.error("--jobs must be at least 1")
    configure(args.server.resolve(strict=True),
              None if args.stdlib_root is None else args.stdlib_root.resolve(strict=True))
    # Servers persist diagnostics; keep this run's entries out of the user's cache.
    cache = tempfile.TemporaryDirectory(prefix="silver-lsp-cache-")
    os.environ["SILVER_CACHE_DIR"] = cache.name
    ParallelRunner.jobs = args.jobs
    unittest.main(argv=[__file__, *rest], testRunner=ParallelRunner)
