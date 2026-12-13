"""Behavior tests for emacs_buffer_sync.py, driven through its stdin hook protocol with a fake emacsclient."""

import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest

HOOK = os.path.join(os.path.dirname(os.path.abspath(__file__)), "emacs_buffer_sync.py")

# Prints FAKE_RESULT, exits with FAKE_EXIT, sleeps FAKE_SLEEP seconds, and records its --eval argument.
FAKE_EMACSCLIENT = """\
import os, sys, time
with open(os.environ["FAKE_LOG"], "w", encoding="utf-8") as log:
    log.write(sys.argv[2])
time.sleep(float(os.environ.get("FAKE_SLEEP", "0")))
print(os.environ.get("FAKE_RESULT", ""))
sys.exit(int(os.environ.get("FAKE_EXIT", "0")))
"""


class HookTestCase(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        script = os.path.join(self.tmp.name, "fake_emacsclient.py")
        with open(script, "w", encoding="utf-8") as f:
            f.write(FAKE_EMACSCLIENT)
        self.fake = os.path.join(self.tmp.name, "emacsclient")
        with open(self.fake, "w", encoding="utf-8") as f:
            f.write(f"#!/bin/sh\nexec '{sys.executable}' '{script}' \"$@\"\n")
        os.chmod(self.fake, os.stat(self.fake).st_mode | stat.S_IEXEC)
        self.log = os.path.join(self.tmp.name, "eval.log")

    def run_hook(self, mode, payload, result="", exit_code=0, sleep=0):
        env = dict(os.environ, EMACSCLIENT=self.fake, FAKE_LOG=self.log, FAKE_RESULT=result,
                   FAKE_EXIT=str(exit_code), FAKE_SLEEP=str(sleep))
        raw = payload if isinstance(payload, str) else json.dumps(payload)
        proc = subprocess.run([sys.executable, "-X", "utf8", HOOK, mode], input=raw, text=True,
                              capture_output=True, env=env, check=False)
        return proc.returncode, proc.stdout, proc.stderr

    def sent_elisp(self):
        with open(self.log, encoding="utf-8") as f:
            return f.read()


def tool(name, **tool_input):
    return {"tool_name": name, "tool_input": tool_input}


class Pre(HookTestCase):
    def test_passes_when_buffer_is_absent_clean_or_saved(self):
        for result in ("none", "clean", "saved"):
            with self.subTest(result=result):
                self.assertEqual(self.run_hook("pre", tool("Read", file_path="/a.org"), result),
                                 (0, "", ""))

    def test_blocks_on_conflict_or_failed_save(self):
        for result in ("conflict", '(failed "Permission denied")'):
            with self.subTest(result=result):
                code, _, stderr = self.run_hook("pre", tool("Edit", file_path="/a.org"), result)
                self.assertEqual(code, 2)
                self.assertIn("/a.org", stderr)

    def test_notebook_path_is_used(self):
        self.run_hook("pre", tool("NotebookEdit", notebook_path="/n.ipynb"), "clean")
        self.assertIn('"/n.ipynb"', self.sent_elisp())

    def test_path_is_escaped_as_elisp_string(self):
        self.run_hook("pre", tool("Read", file_path='C:\\dir\\a "q".org'), "none")
        self.assertIn('"C:\\\\dir\\\\a \\"q\\".org"', self.sent_elisp())

    def test_timeout_passes_with_warning_to_claude(self):
        code, stdout, _ = self.run_hook("pre", tool("Read", file_path="/a.org"), "saved", sleep=3)
        self.assertEqual(code, 0)
        self.assertIn("additionalContext", json.loads(stdout)["hookSpecificOutput"])


class Post(HookTestCase):
    def test_passes_when_reverted_or_absent(self):
        for result in ("none", "reverted"):
            with self.subTest(result=result):
                self.assertEqual(self.run_hook("post", tool("Write", file_path="/a.org"), result),
                                 (0, "", ""))

    def test_reports_modified_buffer_to_claude(self):
        code, stdout, _ = self.run_hook("post", tool("Edit", file_path="/a.org"), "modified")
        self.assertEqual(code, 0)
        self.assertEqual(json.loads(stdout)["decision"], "block")


class Passes(HookTestCase):
    def test_no_server(self):
        self.assertEqual(self.run_hook("pre", tool("Read", file_path="/a.org"), exit_code=1)[0], 0)

    def test_missing_emacsclient(self):
        self.fake = os.path.join(self.tmp.name, "missing")
        self.assertEqual(self.run_hook("pre", tool("Read", file_path="/a.org"))[0], 0)

    def test_no_path_or_invalid_payload(self):
        self.assertEqual(self.run_hook("pre", tool("Read"))[0], 0)
        self.assertEqual(self.run_hook("pre", "not json")[0], 0)


if __name__ == "__main__":
    unittest.main()
