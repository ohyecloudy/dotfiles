# org 검사와 정렬 (정본)

org 문서를 쓰는 스킬(`code-tour`, `walkthrough`, `catch-up`, `to-spec`, `to-tickets`, `domain-modeling`, `improve-codebase-architecture`, `poc`, `session-notes`, `friction-audit`, `to-org`)과 스킬 없이 org 파일을 고치는 작업이 공유하는 마무리 단계. 검사로 규칙 위반을 찾아 고친 뒤, 정렬로 emacs에서 열었다 저장한 것과 같은 상태로 만든다 - 사용자가 emacs로 열어 저장할 때 diff가 생기지 않게 하려고 둔다. 명령이 스킬마다 복사돼 있으면 한 곳만 고쳐져 갈라지므로 여기 하나만 둔다.

## 검사

생성·수정한 .org 파일을 넘겨 실행한다. 출력이 있으면 위반이다 - 고치고 출력이 없을 때까지 다시 실행한다. 출력 형식은 `<절대 경로>:<줄>: [<검사 이름>] <메시지>`, 위반이 있으면 exit 1.

Windows (PowerShell):

```powershell
emacs -Q --batch -l "$env:USERPROFILE\.claude\skills\shared\org-check.el" <생성·수정한 .org 파일들>
```

Windows (Git Bash):

```bash
emacs -Q --batch -l "$(cygpath -m ~/.claude/skills/shared/org-check.el)" <cygpath -m로 바꾼 .org 파일들> </dev/null
```

macOS / Linux:

```bash
emacs -Q --batch -l ~/.claude/skills/shared/org-check.el <생성·수정한 .org 파일들>
```

[org-check.el](org-check.el)이 하는 일:

- `code-location`: [code-locations.md](code-locations.md)의 org 규칙 위반 - 링크 밖 코드 위치, 잘못된 링크 target.
- `org-lint:<checker>`: org-lint 전체 checker. 대상 없는 heading 링크(`invalid-fuzzy-link`), 없는 파일 링크(`link-to-local-file`) 등.
  - `emacs -Q`에 모드가 없는 `mermaid`, `json`, `markdown`, `scriban`, `swift` 블록은 아는 언어로 친다. 그 밖의 모르는 언어는 오타로 보고한다. 늘리려면 `org-check-known-languages`에 추가.
- `markup`: 본문의 markdown 백틱 코드. org는 백틱을 글자 그대로 보인다 - 식별자는 `=...=`([org-writing.md](org-writing.md)). 블록(`#+begin_` ~ `#+end_`), `: ` 고정폭 줄, `=...=`/`~...~` 안, 링크 안은 보지 않는다.
- `line-ending`: 한 파일에 CRLF와 LF가 섞임.
- 원문 보존 부분(스킬이 지정한 인용, 금지 형식 예시)과 `#+begin_quote` 안 `/** ...` 같은 인용 줄의 `misplaced-heading`은 위반이 아니다 - 무시 표시 문법은 두지 않는다.
- 테스트: `emacs -Q --batch -l org-check-test.el -f ert-run-tests-batch-and-exit` (이 디렉터리에서)

## 정렬

생성·수정한 .org 파일을 넘겨 실행한다. 여러 파일을 한 번에 넘길 수 있고, 상대 경로는 현재 디렉터리 기준, 절대 경로(외부 모드의 `~/project-docs/...` 등)도 그대로 된다.

Windows (PowerShell):

```powershell
emacs -Q --batch -l "$env:USERPROFILE\.claude\skills\shared\org-format.el" <생성·수정한 .org 파일들>
```

Windows (Git Bash):

```bash
emacs -Q --batch -l "$(cygpath -m ~/.claude/skills/shared/org-format.el)" <cygpath -m로 바꾼 .org 파일들> </dev/null
```

- `~`, `/c/...`, `/tmp` 경로를 그대로 넘기면 네이티브 emacs가 `C:/c/...`처럼 잘못 읽는다. 파일 인자도 `cygpath -m`으로 바꾼다.
- `</dev/null`이 없으면 batch emacs가 입력을 기다리며 멈출 수 있다.

macOS / Linux:

```bash
emacs -Q --batch -l ~/.claude/skills/shared/org-format.el <생성·수정한 .org 파일들>
```

[org-format.el](org-format.el)이 하는 일:

- `org-adapt-indentation t`: 헤딩 아래 본문을 별 개수 + 1칸으로 들여쓴다.
- `org-src-tab-acts-natively nil`: src 블록 내용을 언어 모드로 재들여쓰기하지 않는다. 켜져 있으면 diff 문맥 줄의 접두 공백이 사라지고 원본 코드 들여쓰기가 바뀐다.
- 블록 밖에서 `=...=`, `~...~` 바로 뒤에 한글이 붙으면 공백 하나를 넣는다. org 파서는 닫는 마커 뒤에 한글이 오면 마크업으로 인식하지 않는다. heading 링크(`[[*...]`) 대상도 같이 고쳐 heading과 맞춘다. 표 정렬 전에 실행한다.
  - 테스트: `emacs -Q --batch -l org-format-test.el -f ert-run-tests-batch-and-exit` (이 디렉터리에서)
- 모든 org 표를 `org-table-align`으로 정렬한다. 한글은 2칸 폭으로 센다.
- heading 앞뒤 빈 줄을 정확히 하나로 맞춘다(planning 줄, drawer 뒤 기준). 사용자 emacs가 저장할 때 돌리는 dotfiles `doom.d/lisp/my-org-formatter.el`을 그대로 불러 쓴다.
  - `~/.claude/skills`가 dotfiles `claude/skills`를 가리키는 symlink라고 보고 상대 경로로 먼저 찾는다. 못 찾으면 `~/.doom.d/lisp/`에서 찾는다 - Windows junction은 emacs가 symlink로 풀지 못한다. 둘 다 없으면 오류로 멈춘다.
- src/example 블록 본문을 `#+begin` 줄 + 2칸으로 옮긴다(`org-edit-src-content-indentation` 기본값 - `C-c '` 편집 후 저장해도 diff가 안 생긴다).
  - 가장 덜 들여쓴 줄을 기준으로 통째 이동해 상대 들여쓰기·diff 접두(`-`/`+`/공백)는 그대로다.
- src/example 블록 앞뒤에 빈 줄 하나를 넣는다.
  - 앞: 블록 위 `#+name:`/`#+caption:` 등 affiliated keyword가 있으면 그 위에.
  - 뒤: `#+RESULTS`가 붙어 있거나 파일 끝이면 넣지 않는다.
- 통계 쿠키(statistics cookie) `[/]`/`[%]`를 다시 센다(`org-update-statistics-cookies`). 스킬은 빈 `[/]`만 쓰고 개수는 여기서 채운다 - 손으로 세면 틀린다.
- line ending을 실행 OS에 맞춘다(Windows CRLF `utf-8-dos`, 그 외 LF `utf-8-unix`). Bash heredoc 등 앞 단계가 LF로 썼어도 여기서 맞춰진다.
- `make-backup-files nil`: `~` 백업 파일을 남기지 않는다.
- 여러 번 실행해도 결과가 같다.
- emacs가 없거나 실패하면 파일은 그대로 두고 사용자에게 그 사실만 알린다.

## 블록 본문

정렬은 블록 본문을 통째 옮길 뿐 줄 내용은 고치지 않는다. 그래서 쓸 때 맞춰 둔다.

- 블록 본문은 `#+begin` 줄 + 2칸에서 시작하고, 원본의 상대 들여쓰기·diff 접두(`-`/`+`/공백)는 그대로 둔다. 기준 열이 어긋나도 정렬이 맞추지만 상대 들여쓰기는 복원하지 못한다.
- 첫 비공백 문자가 `*` 또는 `#+`인 줄은 그 앞에 `,`를 넣는다(org 표준 escape - 앞 공백은 유지되고 `C-c '`·export에서 제거된다). 안 하면 ` #+end_src` 같은 줄이 블록을 일찍 닫는다.
