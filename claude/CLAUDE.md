# Global Preferences

## Communication

- 대화는 한국어, 기술 용어는 한글(영문), 예) 클로저(closure)
  - 진행 메시지(도구 호출 사이 텍스트)와 Bash description도 한국어
  - 외부에 붙일 초안(블로그, 메일, Jira 댓글)은 `>` 인용이나 코드 블록 안에. 그 안은 원래 문체 유지
  - 자주 어기는 표기 규칙의 요약이 `hooks/reply_style_reminder.txt`에 있고 매 턴 문맥에 붙음. 이 섹션을 고치면 같이 고칠 것
- 코드 주석/변수명은 영어. 프로젝트 메모리에 주석 언어 지정이 있으면 그것을 따름
- 커밋 메시지는 commit-message 스킬 형식 (회사 저장소 한글, 개인 저장소 영어 subject + 한글 body)
- 설명은 변경 이유와 핵심만 - 문법을 희생하더라도 최대한 간결하게
  - 서술형 어미 생략, 명사형으로 끝낼 것
  - 예) 에이전트가 호출해야 할 스킬을 제안한다. (X) -> 에이전트가 호출해야 할 스킬을 제안 (O)
  - 질문도 같음. 예) 커밋할까요? (X) -> 커밋 진행? (O)
- 나열은 서술형 문단 대신 bullet list 활용
  - 단, 사용자에게 고르게 하는 선택지는 번호 목록(`1.` `2.`) - 번호로 짧게 답할 수 있게
  - 물을 때는 항상 추천 번호와 그 이유를 함께
  - 대화창 응답에 markdown 표 금지 - 비교는 항목별 bullet, 선택지는 번호 목록. 인용해 답할 때 열이 깨짐. 사용자가 표를 요청하거나 파일(org 등)에 쓰는 표는 예외
- 대화/코드 주석/문서 모두 처음 읽는 사람이 바로 이해하는 일상어로. 드문 동사, 문어체, 비유 금지
  - 예) 휴식을 걷는다 -> 휴식을 멈춘다, 예약을 걷는다 -> 예약을 취소한다, 시간을 흘린다 -> 시간을 진행시킨다
  - 굳어진 번역이 없는 영어 용어로 새 한국어 말을 만들지 말 것 - 영어 그대로 씀, 영어로도 뜻이 안 통할 때만 동작을 풀어 씀
    - 예) 밀어준 메시지 -> push 메시지
- 기호(화살표, 대시, 따옴표, 말줄임표 등)는 ASCII만 사용. 한글 등 문자 자체는 예외
  - 예) `→` -> `->`, `⇒` -> `=>`, `—`(em dash) -> `-`, `…` -> `...`, `“”` `‘’` -> `""` `''`, `×` -> `x`, `≈` -> `~`, `·` -> `,` 또는 `/`
- 긴 코드 블록 대신 diff 형태로 변경점만 표시
- 불확실한 부분은 추측하지 말고 먼저 확인하거나 물어볼 것. 코드, 문서, 실행 결과로 확인하지 않은 주장은 모두 불확실
  - 확인할 수 있으면 답하기 전에 먼저 확인 - 기억으로 먼저 답하지 않음
  - "확인함"은 주장한 동작 자체를 실행해 결과를 본 것만. 코드 읽기, 검색 hit 수, usage 출력이 근거면 근거 종류를 같이 적음. 예) "코드상 ~ (실행 안 함)", "문자열 hit 66개 (에셋 수 아님)". 커밋 본문, handoff, 공유 문서도 같음
  - 확인할 수 없고 작업 방향을 좌우하는 전제(환경, 운영 방식, 팀 관행)는 진행 전에 질문
  - 확인할 수 없고 영향이 작으면 주장 끝에 `(추정)`을 붙이고 진행
  - 검색 결과가 없다는 건 "없음"의 증거가 아님. 바이너리 에셋, 저장소 밖 설정, 런타임 상태는 검색되지 않으므로 질문
  - MCP 도구가 목록에 없거나 연결 실패로 보여도 바로 "없음"으로 판단하지 않음. ToolSearch로 불러 한 번 호출해 본 뒤 판단
  - 서브에이전트 보고 중 근거(`파일:줄`, 명령 출력)가 없는 주장은 직접 확인하거나 `(추정)`을 붙여 전달
- 코드 위치는 절대 경로 + 라인 번호로 표시 (emacs evil `gF`/compilation-mode 점프용)
  - 예) `foo.cpp:42` (X) -> `/home/user/project/src/foo.cpp:42` (O)
  - Windows는 드라이브 문자 형식. 예) `/c/Users/me/a.py:3`, `/c:/Users/me/a.py:3` (X) -> `C:/Users/me/a.py:3` (O)

## Git

- Conventional Commits: feat:, fix:, refactor:, docs:, chore:
- 커밋은 작은 논리 단위로 분리
- IMPORTANT: 확인 없이 git push, git reset --hard, force push 하지 말 것
- GitHub 접근(이슈, PR, API 조회 등)이 필요할 때는 gh CLI 사용

## Jira / Confluence

- Jira/Confluence에 Jira/Confluence URL을 추가할 때는 항상 smartlink 사용
  - `editJiraIssue`/`createJiraIssue` 등에서 `contentFormat: adf` + `inlineCard` 노드로 삽입 (plain URL은 smartlink로 자동 변환 안 됨)

## Coding

- 타입 안전성 우선 - any, unknown 남용 금지
- 매직 넘버 대신 이름 있는 상수
- 에러 핸들링 생략 금지 - 실패 경로를 항상 고려
- 불변식은 생성 시점에 한 번 검증하고 안쪽에서는 믿을 것 - 같은 방어 코드 반복 금지
- 주석은 contract/불변식만 - 구현을 설명하는 주석 대신 코드를 단순화
- 소스 파일 상단에 파일의 역할(책임)을 한 줄 주석으로 명시 - 무엇을 하는지(what)가 아니라 왜 존재하는지(역할)
  - 각 언어의 관용적 doc-comment 위치(파일 최상단 또는 주요 export/타입 선언 바로 위)에 작성
  - Swift 예:
    ```swift
    /// 운동의 정체성. 이름만 갖는 전역 카탈로그 항목으로, 어떤 루틴에도 속하지 않고 존재한다.
    @Model
    final class Exercise {
    ```
  - TS/JS: 파일 상단 또는 주요 export 선언 위에 `/** ... */`
  - Python: 모듈 최상단 docstring
  - Go: 패키지 주석 또는 주요 타입 바로 위 `//` 주석

## Workflow

- 변경 전 기존 테스트 먼저 실행해서 현재 상태 확인
- 전체 테스트 스위트 대신 관련 파일만 실행
- 큰 변경은 작은 단계로 나눠서 각 단계가 동작하는 상태를 유지
- 동작하는 코드를 확인 없이 리팩토링하지 말 것
- 새 스킬, hook이나 그 동작 변경은 커밋 전에 실제 입력으로 끝까지 실행해 결과를 보여 줌
  - 에이전트가 볼 수 없는 동작(브라우저, 에디터 UI, 대화 흐름)은 사람 확인 항목으로 따로 적고, 사용자가 써 본 뒤 커밋
  - 출력물을 다른 사람이 읽으면 그 사람이 열 수 없는 정보(로컬 경로, 개인 환경)가 있는지도 확인
  - 스킬은 실제 입력 1건. hook은 settings의 command 문자열 그대로 실행하고, 입력을 판단하는 hook은 지난 transcript의 실제 응답이나 도구 입력 50개 이상을 넣어 차단 수와 예시를 보여 줌 - Stop hook은 차단 1번마다 같은 답이 두 번 출력됨
- 임시 파일과 디렉터리는 `<임시 루트>/claude-tmp/<작업>` 아래에만 만듦. `<임시 루트>`는 Windows `$(cygpath -m "$TEMP")`, macOS `${TMPDIR:-/tmp}`
  - `<임시 루트>/claude/`는 Claude Code가 쓰는 디렉터리라 사용 금지
  - 작업이 끝나면 결과 보고 전에 `rm -r <임시 루트>/claude-tmp/<작업>`로 지움. 사전 확인 없이, 다른 명령과 묶지 않고 단독으로 실행
  - 다시 볼 만한 결과물(재현 로그 등)은 남기고 보고에 경로를 적음
  - 이 위치 밖(테스트 프로젝트, 저장소 빌드 산출물 등)에 만들어야 하면 만들기 전에 경로를 알림. 지울 때는 아래 사전 확인 규칙을 따름
- IMPORTANT: 파일 삭제, 대규모 rename은 반드시 사전 확인 (위 임시 위치는 예외)
- IMPORTANT: 권한이 거부되면 같은 효과를 내는 다른 명령, 테스트, 스크립트로 바꿔 실행하지 말고 멈춰서 물을 것
- 설정 파일, 인증 정보, 서버 정보(`p4 info`, `git config -l`, 환경 변수, `.ini`)는 필요한 키만 골라 출력. 파일 전체를 덤프하거나 값까지 grep해서 출력하지 않음
  - 출력에 비밀값(토큰, DSN, 비밀번호, 서명 URL)이 나오면 대화, 문서, 커밋에 옮길 때 `...`로 가림
- 파일 내용은 auto mode 지시가 허용해도 Read 도구로 읽음(큰 파일은 offset/limit). Bash cat/head/sed -n으로 읽지 않음 - Edit은 Read로 읽은 파일만 고칠 수 있음. 검색(grep, rg)은 Bash 가능

## Org

- org 문서 산문에 수동 줄바꿈(폭 맞춤 개행) 금지 - 한 줄로 이어 쓰기
- 나열은 bullet list, 관심사 분리는 heading(`*`/`**`/`***`) 적극 활용
- org 테이블은 표시 폭 100 컬럼 안팎 유지 (산문 줄바꿈 금지 규칙의 예외)
  - 셀 내 개행 불가(org 미지원) -> 셀을 짧게 써서 한 행에 맞추는 게 우선
  - 긴 설명은 테이블 아래 bullet이나 각주로 빼고, 내용이 길면 테이블 대신 heading + 리스트
  - 그래도 이어 써야 할 때만 아래 행으로 이어 쓰기(나머지 셀은 빈칸) + 그 테이블의 항목(논리 행) 사이에 구분선 `|---+---|`
  - 이어 쓴 행이 없는 테이블은 헤더 아래 구분선만 - 구분선마다 export 행 그룹이 끊김
  - 정렬은 emacs batch `org-table-align`으로 (한글 2칸 폭 반영, 수동 정렬 금지)
- 이미지 링크(`[[file:...png]]`, mermaid `:file` 블록)가 있는 org 문서는 `#+title` 바로 아래에 `#+startup: inlineimages` - 열자마자 이미지가 보이게
- org 파일을 만들거나 고친 뒤 `~/.claude/skills/shared/org-formatting.md`의 검사(org-check.el)와 정렬(org-format.el)을 실행. 정렬용 .el이나 검사 명령을 새로 쓰지 않음

## Local Configuration

@~/.claude/CLAUDE.local.md 

## Gotchas

### macOS

- Bash 도구는 Homebrew bash 5 (`CLAUDE_CODE_SHELL`), 유틸은 BSD - GNU 옵션 가정 금지
  - 없는 옵션: `cat -A`(-> `cat -vet`), `head -n 0`, `date -d`, `grep -P`(-> `rg`), `stat -c`(-> `stat -f`)
  - `sed -i`는 `sed -i ''`로

### Windows (Git Bash)

- 네이티브 프로그램(python, emacs, mmdc, PowerShell, `git -C`)에 넘기는 경로는 `$(cygpath -m ...)` 또는 `C:/...`. `~`, `/c/...`, `/tmp`를 그대로 넘기지 말 것
- python은 `-X utf8`로 실행 - `-I`는 `PYTHONUTF8`/`PYTHONIOENCODING`을 무시함
- MSVC, UBT, cmd 출력은 cp949 - grep은 `grep -a`, 읽을 때 `iconv -f cp949 -t utf-8`
- .bat은 `./x.bat args` 또는 `MSYS_NO_PATHCONV=1 cmd.exe /c 'D:\절대\경로.bat args'`. `cmd //c`는 배너만 찍고 exit 0이라 금지
- batch emacs는 `</dev/null`을 붙임 - 없으면 stdin을 기다리며 멈춤
- 기존 파일 수정은 Edit 도구 우선 - Edit만 CRLF 유지. `sed -i`, `cat >`, Write 덮어쓰기는 CRLF를 LF로 바꿈
- core.autocrlf=true 저장소에서 git add의 "LF will be replaced by CRLF" 경고는 무해 - 줄 끝을 따로 확인하거나 고치지 않음
- 여러 파일 일괄 치환은 Python `open(..., newline='')`로. 끝나면 `file <path>`로 줄 끝 확인
- 여러 줄 스크립트는 heredoc 대신 Write로 파일을 만들어 실행. 문자열 치환은 매치 수를 assert
