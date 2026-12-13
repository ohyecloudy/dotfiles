"""Claude Code hook that keeps the running Emacs and Claude looking at the same file contents.

Without it Claude reads the disk copy while the user's newer edits sit unsaved in an Emacs buffer,
and after Claude edits a file the Emacs buffer keeps showing the old contents.

Usage (settings.json hooks):
    PreToolUse  Read|Edit|Write|NotebookEdit: python3 -X utf8 emacs_buffer_sync.py pre
    PostToolUse Edit|Write|NotebookEdit:      python3 -X utf8 emacs_buffer_sync.py post

Contract:
- pre: saves the modified buffer visiting tool_input.file_path (or notebook_path). Exits 2 (blocks
  the tool) when the buffer cannot be saved or both the buffer and the disk file changed.
- post: reverts the unmodified buffer visiting the file. When the buffer has unsaved edits it
  reports the conflict to Claude with decision "block".
- No emacsclient, no Emacs server or no buffer visiting the file: passes silently. Emacs not
  answering within EMACSCLIENT_TIMEOUT_SECONDS: passes and tells Claude the contents may be stale.
- The EMACSCLIENT environment variable overrides the emacsclient program (used by tests).
"""

import json
import os
import shutil
import subprocess
import sys

EMACSCLIENT_TIMEOUT_SECONDS = 2
PATH_KEYS = ("file_path", "notebook_path")

# Each expression evaluates to one status symbol, or (failed "message"); it never signals, so a
# non-zero emacsclient exit always means the server could not be reached.
PRE_ELISP = """\
(let ((buf (find-buffer-visiting {path})))
  (cond ((null buf) 'none)
        ((not (buffer-modified-p buf)) 'clean)
        ((not (verify-visited-file-modtime buf)) 'conflict)
        (t (condition-case err
               (with-current-buffer buf
                 (save-buffer)
                 (if (buffer-modified-p) '(failed "buffer still modified after save") 'saved))
             (error (list 'failed (error-message-string err)))))))"""

POST_ELISP = """\
(let ((buf (find-buffer-visiting {path})))
  (cond ((null buf) 'none)
        ((buffer-modified-p buf) 'modified)
        (t (condition-case err
               (with-current-buffer buf (revert-buffer t t t) 'reverted)
             (error (list 'failed (error-message-string err)))))))"""


def elisp_string(text):
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'


def emacsclient_program():
    return os.environ.get("EMACSCLIENT") or shutil.which("emacsclient")


def eval_in_emacs(program, expression):
    """Returns the printed result, or None when no Emacs server is reachable.

    Raises subprocess.TimeoutExpired when Emacs does not answer in time.
    """
    env = dict(os.environ)
    # An ALTERNATE_EDITOR of "" would make emacsclient start a new daemon instead of failing.
    env.pop("ALTERNATE_EDITOR", None)
    proc = subprocess.run(
        [program, "--eval", expression],
        capture_output=True,
        text=True,
        timeout=EMACSCLIENT_TIMEOUT_SECONDS,
        env=env,
        check=False,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout.strip()


def target_path(payload):
    tool_input = payload.get("tool_input")
    if not isinstance(tool_input, dict):
        return None
    for key in PATH_KEYS:
        value = tool_input.get(key)
        if isinstance(value, str) and value:
            return value
    return None


def warn_claude(event, message):
    print(json.dumps({"hookSpecificOutput": {"hookEventName": event, "additionalContext": message}}))


def run_pre(path, result):
    if result in ("none", "clean", "saved"):
        return 0
    if result == "conflict":
        print(f"emacs_buffer_sync: {path} has unsaved edits in Emacs and also changed on disk. "
              "Ask the user to resolve it in Emacs before touching the file.", file=sys.stderr)
        return 2
    print(f"emacs_buffer_sync: could not save the Emacs buffer of {path}: {result}. "
          "Ask the user to save it in Emacs.", file=sys.stderr)
    return 2


def run_post(path, result):
    if result in ("none", "reverted"):
        return 0
    if result == "modified":
        reason = (f"{path} has unsaved edits in an Emacs buffer, so the buffer was not reloaded. "
                  "Tell the user the Emacs buffer and the file on disk now differ.")
    else:
        reason = f"Could not reload the Emacs buffer of {path}: {result}. Tell the user to revert it."
    print(json.dumps({"decision": "block", "reason": reason}))
    return 0


MODES = {
    "pre": ("PreToolUse", PRE_ELISP, run_pre),
    "post": ("PostToolUse", POST_ELISP, run_post),
}


def main(argv):
    if len(argv) != 2 or argv[1] not in MODES:
        print(f"usage: emacs_buffer_sync.py {'|'.join(MODES)}", file=sys.stderr)
        return 1
    event, template, handle = MODES[argv[1]]

    try:
        payload = json.load(sys.stdin)
    except ValueError as error:
        print(f"emacs_buffer_sync: invalid hook payload: {error}", file=sys.stderr)
        return 0

    path = target_path(payload)
    program = emacsclient_program()
    if path is None or program is None:
        return 0

    try:
        result = eval_in_emacs(program, template.format(path=elisp_string(path)))
    except subprocess.TimeoutExpired:
        warn_claude(event, f"Emacs did not answer within {EMACSCLIENT_TIMEOUT_SECONDS}s, so {path} "
                           "was not synced with its Emacs buffer. Its contents may be stale.")
        return 0
    except OSError as error:
        print(f"emacs_buffer_sync: cannot run {program}: {error}", file=sys.stderr)
        return 0
    if result is None:
        return 0
    return handle(path, result)


if __name__ == "__main__":
    sys.exit(main(sys.argv))
