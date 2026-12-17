---
name: commit-message
description: staged(없으면 unstaged) 변경을 읽고 Conventional Commits 형식의 커밋 메시지를 만든다. 저장소 종류(company/personal)에 따라 Jira 키와 subject 언어를 정하고, body는 이유부터 시작하는 짧은 한글 bullet list로 쓴다. "커밋", "커밋해줘", "커밋 메시지 작성해줘", "commit message 생성" 같은 요청이나, 다른 스킬(implement, poc 등)이 작업을 마치고 커밋할 때는 메시지를 직접 쓰지 말고 이 스킬을 사용.
---

# commit-message skill

## 동작 절차

0. 저장소 종류 판정 - [저장소별 형식](#저장소별-형식)을 고른다
   - `git config --get commit-message.style` 값(`company`/`personal`)이 있으면 그것
   - 없으면 `git for-each-ref --count=1 refs/remotes/p4` 출력이 있으면 `company`(git-p4 = 회사 Perforce), 없으면 `personal`
1. `git status --short`로 변경 확인
   - staged가 있으면 staged만 대상. 없으면 unstaged와 untracked(`??`)가 대상
   - 대상이 없으면 메시지를 만들지 말고 "커밋할 변경 없음"을 알리고 멈춘다
2. 대상 diff 읽기 - `git diff --cached`(staged) 또는 `git diff`(unstaged). untracked 파일은 직접 읽는다
   - diff가 크면 `--stat`으로 파일 목록을 먼저 보고, 이유와 조치를 판단하는 데 필요한 파일만 연다
3. 최근 `git log --oneline -20`으로 이 저장소가 쓰는 type, scope 확인
4. type, scope 결정 후 Conventional Commits 형식으로 메시지 생성
5. 생성된 메시지 출력 (코드 블록으로 감싸서 복사하기 쉽게)

## 저장소별 형식

| 종류     | 형식                                          | subject | body |
|----------|-----------------------------------------------|---------|------|
| company  | `<Jira 키> <type>(<scope>): <subject>`        | 한글    | 한글 |
| personal | `<type>(<scope>): <subject>`                  | 영어    | 한글 |

- company의 Jira 키는 최근 `git log`에서 같은 작업의 키를 쓴다. 같은 작업인지 확실하지 않으면 추측하지 말고 묻는다
- 판정이 틀린 저장소는 `git config --local commit-message.style personal`(또는 `company`)로 고정한다

## Type 목록

| type | 용도 |
|------|------|
| feat | 새 기능 추가 |
| fix | 버그 수정 |
| docs | 문서만 변경 |
| style | 포매팅, 세미콜론 누락 등 (로직 변경 없음) |
| refactor | 버그 수정도 기능 추가도 아닌 코드 변경 |
| perf | 성능 개선 |
| test | 테스트 추가 또는 수정 |
| chore | 빌드 프로세스, 보조 도구 변경 (유지보수) |

## Scope 결정 방법

- 최근 `git log`에 같은 영역의 scope가 있으면 그것을 따른다. 같은 영역에 새 이름을 만들면 log 검색이 갈라진다
- 없으면 변경이 발생한 모듈, 컴포넌트, 파일명 등을 사용. 예: `auth`, `api`, `config`, `deps`
- 적합한 scope가 없거나 범위가 너무 넓으면 생략

## Subject 규칙

- 언어는 [저장소별 형식](#저장소별-형식)을 따른다
- 영어: 명령형, 현재 시제 ("change" not "changed" nor "changes"), 첫 글자 소문자
- 한글: 명사형 종결 ("~생략", "~표시")
- 끝에 마침표(.) 없음
- 표시 폭 50칸 이내 권장 (한글 1자 = 2칸)

## Body 규칙

- **한글**로 작성 (company, personal 공통)
- 전체를 짧은 bullet list로 작성. 산문 문단 금지
  - 첫 bullet은 항상 문제나 변경 이유. 정리하면서 이유를 빠뜨리지 않는다
  - 이어서 원인, 이전 동작과의 차이, 조치
- 명사형 종결("~함", "~제거"). 명령형, 서술형 어미 금지
- bullet 한 줄은 표시 폭 72칸 이내(한글 1자 = 2칸). 넘으면 줄을 바꾸지 말고 bullet을 쪼갠다
- 기호는 `-`만. 하위 bullet은 2칸 들여쓰기, 최대 2단계 (절차, 구성 요소 같은 세부)
- body가 자명한 경우 생략 가능
- 저장소 밖 문서(`~/project-docs/...`의 ADR·spec·티켓)를 참조하지 않는다. 필요한 이유는 본문에 직접 적는다([저장소 텍스트의 문서 참조](../shared/project-docs-storage.md))

## 출력 형식

생성된 커밋 메시지를 아래 형식으로 출력:

personal:

```
fix(sync): skip unchanged files on upload

- 변경 없는 파일까지 매번 다시 올려 동기화에 5분 걸림
- 수정 시각만 비교해 checkout 직후 파일을 모두 변경으로 판정
- 내용 해시 비교로 바꿔 같은 파일은 건너뜀
  - 해시는 .sync-cache에 저장해 다음 실행에서 재사용
```

company - subject만 다르고 body는 같은 규칙:

```
PROJ-123 fix(sync): 변경 없는 파일 업로드 생략
```

변경 사항이 여러 논리 단위로 나뉘는 경우, 각각의 커밋 메시지를 별도로 제안하고 분리 커밋을 권장.
