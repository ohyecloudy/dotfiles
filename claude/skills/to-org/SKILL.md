---
name: to-org
description: HTML, markdown, 텍스트 문서(또는 붙여넣은 내용)를 한글 org 문서로 변환해 ~/to-org/에 저장. 영어 원문은 한글로 번역하고, 한글 원문은 형식만 바꿈. 내용을 더하거나 요약해서 빼지 않음. 예) /insights 보고서(~/.claude/usage-data/report.html)를 한글 org로. 사용자가 문서를 org로 바꿔 달라고 하거나, 영어 보고서나 웹 문서를 Emacs에서 읽을 한글 org로 옮겨 달라고 할 때 사용.
argument-hint: "원본 파일 경로 (생략하면 붙여넣은 내용)"
---

# to-org

영어로만 나오는 도구 보고서, 웹 문서를 Emacs에서 읽고 정리할 수 있게 한글 org로 옮긴다. 번역과 형식 변환만 한다 - 분석, 요약, 의견은 더하지 않는다.

## 절차

### 1. 입력 판정

- 인자가 파일 경로면 확장자로 고른다.
  - `.html`, `.htm` -> 2단계 전처리
  - `.md`, `.markdown`, `.txt` -> Read로 바로 읽음
  - `.org` -> 이미 org라고 알리고 끝낸다
  - 그 밖(PDF, docx 등) -> 지원하지 않는다고 알리고 끝낸다. 텍스트로 뽑아 다시 넘기는 방법만 안내한다
- 인자가 없으면 이번 메시지에 붙여넣은 내용을 원본으로 쓴다. 붙여넣은 것도 없으면 무엇을 변환할지 묻는다.
- 파일이 없거나 읽을 수 없으면 경로를 보여 주고 끝낸다.

### 2. HTML 전처리

markup, script, style을 걷어내고 구조(heading, 목록, 표, 코드)만 남긴 텍스트를 만든다.

`<임시 루트>`는 Windows Git Bash `$(cygpath -m "$TEMP")`, macOS `${TMPDIR:-/tmp}`. 경로 인자도 Windows면 `cygpath -m`으로 바꾼다.

```bash
PY=$(command -v python3 || command -v python)
OUT="<임시 루트>/claude-tmp/to-org-<YYYYMMDD-HHMM>"
mkdir -p "$OUT"
"$PY" -I -X utf8 "<HOME_W>/.claude/skills/to-org/html_to_text.py" "<원본>" > "$OUT/source.txt"
```

- `HOME_W`: Windows `$(cygpath -m ~)`, macOS `$HOME`.
- 종료 코드가 0이 아니면 stderr를 보여 주고 끝낸다.
- 결과를 Read로 끝까지 읽는다. 크면 offset을 옮겨 가며 읽는다.
- 전처리 결과에서 내용이 비어 보이면(JS로 그리는 페이지 등) 그 사실을 알리고 끝낸다. 추측해서 채우지 않는다.

### 3. org 작성

`~/to-org/YYYY-MM-DD-HHMM-<slug>.org`에 Write로 쓴다. 디렉터리가 없으면 만든다.

- `<slug>`: 원본 제목을 영어 소문자 kebab-case로 3-5단어. 예) `claude-code-insights`
- 같은 이름 파일이 있으면 덮어쓰지 않고 묻는다.

#### 언어

- 원본이 영어면 산문을 한글로 번역한다. 전역 CLAUDE.md의 일상어, ASCII 기호 규칙을 따른다.
- 원본이 이미 한글이면 문장은 그대로 두고 형식만 바꾼다.
- 그대로 두는 것: 명령, 코드, 설정 키, 파일 경로, 제품/기능 이름, 원본이 인용한 문장.
  - 식별자와 명령은 `=...=`, 여러 줄 코드는 src/example 블록.
- 붙여넣어 쓰라고 준 프롬프트, CLAUDE.md 제안 문구도 한글로 번역한다. 사용자의 CLAUDE.md가 한글이라 그대로 옮겨 쓸 수 있게.

#### 구조

- 원본 heading 단계를 org heading 단계로 옮긴다. 원본 `h1`(문서 제목)은 `#+title`로, 나머지는 한 단계씩 올린다(`h2` -> `*`).
- 원본에 heading이 없는 묶음(카드, 항목 나열)은 항목 하나를 heading 하나로 올린다. 판단 기준은 [org-writing.md](../shared/org-writing.md)의 "heading 분할".
- 본문은 [org-writing.md](../shared/org-writing.md) 규칙 - 짧은 문장 bullet, 깊이별 `-`/`+`, 라벨 bullet.
- 숫자만 있는 시각 요소(막대 그래프, 통계 카드)는 org 표로 옮긴다. 열은 원본 라벨 그대로.
- 원본 링크는 org 링크 `[[URL][설명]]`로 옮긴다.
- 원본에 있는 내용을 빼지 않는다. 메뉴, 목차, 꼬리말처럼 문서 내용이 아닌 탐색 요소만 뺀다.

#### 머리말

```org
#+title: <원본 제목 번역>

- 원본: [[file:<원본 절대 경로>][<파일 이름>]]   <- 붙여넣기면 "원본: 붙여넣은 내용"
- 원본 수정 시각: <YYYY-MM-DD HH:MM>   <- 파일일 때만
- 변환: <YYYY-MM-DD HH:MM>, <영어 -> 한글 번역 | 형식만 변환>
```

### 4. 포매팅

[reading-doc.md](../shared/reading-doc.md) "포매팅" 절차를 순서대로 모두 돌린다 - 코드 위치 검사, heading 링크 검사, [org-formatting.md](../shared/org-formatting.md)의 정렬.

- 원본이 인용한 경로 예시(코드 블록, verbatim 안)는 코드 위치 검사에 걸려도 고치지 않는다.

### 5. 보고

보고 전에 2단계 임시 디렉터리를 `rm -r "<임시 루트>/claude-tmp/to-org-<YYYYMMDD-HHMM>"`로 지운다. 다른 명령과 묶지 않고 단독으로 실행한다.

- 출력 org 절대 경로
- 원본에서 뺀 탐색 요소가 있으면 한 줄로
- 전처리에서 내용이 사라진 것으로 보이는 곳이 있으면 그 위치

## 사용 예 - /insights 보고서

`/insights`는 Claude Code 내장 명령이라 보고서가 영어로 나온다. 실행한 뒤 넘긴다.

```
/insights
/to-org ~/.claude/usage-data/report.html
```
