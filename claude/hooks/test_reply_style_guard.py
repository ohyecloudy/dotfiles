"""Behavior tests for reply_style_guard.py, driven through its stdin hook protocol like Claude Code does."""

import json
import os
import subprocess
import sys
import unittest

HOOK = os.path.join(os.path.dirname(os.path.abspath(__file__)), "reply_style_guard.py")
KOREAN = "변경 완료. "


def run_hook(payload):
    proc = subprocess.run(
        [sys.executable, "-X", "utf8", HOOK],
        input=json.dumps(payload).encode("utf-8"),
        capture_output=True,
        check=False,
    )
    assert proc.returncode == 0, proc.stderr.decode("utf-8", "replace")
    out = proc.stdout.decode("utf-8").strip()
    return json.loads(out) if out else None


def check(reply, active=False):
    return run_hook({"hook_event_name": "Stop", "stop_hook_active": active, "last_assistant_message": reply})


class Blocks(unittest.TestCase):
    def test_symbols_in_prose(self):
        for reply in (KOREAN + "A \u2192 B", KOREAN + "\u2014 note", KOREAN + "wait\u2026", KOREAN + "\u201cq\u201d"):
            with self.subTest(reply=reply):
                result = check(reply)
                self.assertEqual(result["decision"], "block")
                self.assertIn("non-ASCII", result["reason"])

    def test_msys_and_url_style_paths(self):
        for path in ("/c/Users/me/a.py:3", "/c:/Users/me/a.py:3", "/D:/work/x.cpp:10"):
            with self.subTest(path=path):
                result = check(f"{KOREAN}`{path}` 수정")
                self.assertIn(path, result["reason"])

    def test_english_reply(self):
        result = check("The Excel tab search box is done and committed as a single change.")
        self.assertIn("not in Korean", result["reason"])

    def test_two_polite_sentences(self):
        result = check("Q13-Q16 모두 추천대로 확정했습니다. 질문할 결정은 더 없습니다.")
        self.assertIn("polite sentence endings", result["reason"])
        self.assertIn("확정했습니다.", result["reason"])

    def test_casual_polite_sentences(self):
        for reply in ("아직 배포할 상태는 아니에요. 테스트가 남았어요.", "수정해요. 확인하세요!\n결과는 성공이에요"):
            with self.subTest(reply=reply):
                self.assertIn("polite sentence endings", check(reply)["reason"])


class Allows(unittest.TestCase):
    def test_clean_korean_reply(self):
        self.assertIsNone(check(KOREAN + "`C:/Users/me/a.py:3` -> 수정, https://example.com/a/b/c 참고"))

    def test_code_is_exempt_from_symbols_and_language(self):
        reply = KOREAN + "`\u2192` 금지\n```\nprint('\u2192 English text inside a fenced block only here')\ncd /c/Users/me\n```\n"
        self.assertIsNone(check(reply))

    def test_fence_indented_under_list_item(self):
        reply = KOREAN + "\n- 변경\n  ```diff\n  + 예) /c/Users/me/a.py:3 (X)\n  ```\n"
        self.assertIsNone(check(reply))

    def test_msys_path_without_line_is_not_a_code_location(self):
        self.assertIsNone(check(KOREAN + "`cd /c/Users/me`, `/c/...` 형식, `/D:/work/` 디렉터리"))

    def test_short_english_and_unix_like_text(self):
        self.assertIsNone(check("OK, done."))
        self.assertIsNone(check(KOREAN + "and/or, s/a/b/, ~/x/y, ./a/b"))

    def test_single_polite_sentence(self):
        self.assertIsNone(check("사용자 요청: 테스트를 추가합니다.\n- 추가 완료"))

    def test_polite_sentences_in_code(self):
        self.assertIsNone(check(KOREAN + "`저장합니다.` 대신\n```\n삭제했습니다.\n완료했어요.\n```\n"))

    def test_noun_form_ending_in_yo(self):
        self.assertIsNone(check("추가 확인 필요.\n- 순서가 중요\n- 결과 요약:"))

    def test_polite_sentences_in_quote_block(self):
        self.assertIsNone(check("S1\n> 오늘은 테스트를 추가했습니다.\n>   결과는 좋았습니다.\n\n연결이 끊김 -> 수정안"))

    def test_symbols_in_quote_block(self):
        reply = KOREAN + "\n> Lean’s ahead-of-time compilation — “fast”\n\n- 번역: 빠름"
        self.assertIsNone(check(reply))

    def test_symbols_outside_quote_still_block(self):
        reply = KOREAN + "\n> Lean’s compiler\n\n- 번역: Lean’s 컴파일러"
        self.assertIn("non-ASCII", check(reply)["reason"])

    def test_second_stop_and_missing_message(self):
        self.assertIsNone(check(KOREAN + "\u2192", active=True))
        self.assertIsNone(run_hook({"hook_event_name": "Stop"}))


if __name__ == "__main__":
    unittest.main()
