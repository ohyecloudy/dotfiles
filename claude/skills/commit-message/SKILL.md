---
name: commit-message
description: 커밋 메시지 생성. "커밋", "커밋 메시지 작성해줘", "commit message 생성", "커밋 메시지 만들어줘" 등의 요청에 트리거.
---

# commit-message skill

## 동작 절차

0. 저장소 종류 판정 - [저장소별 형식](#저장소별-형식)을 고른다
   - `git config --get commit-message.style` 값(`company`/`personal`)이 있으면 그것
   - 없으면 `git for-each-ref --count=1 refs/remotes/p4` 출력이 있으면 `company`(git-p4 = 회사 Perforce), 없으면 `personal`
1. `git diff --cached` 실행 → staged 변경 사항 확인
2. staged가 없으면 `git diff` 실행 → unstaged 변경 사항 확인
3. 변경 내용 분석 후 적절한 type, scope 결정
4. Angular 컨벤션에 맞는 커밋 메시지 생성
5. 생성된 메시지 출력 (코드 블록으로 감싸서 복사하기 쉽게)

## 저장소별 형식

| 종류     | 형식                                          | subject | body |
|----------|-----------------------------------------------|---------|------|
| company  | `<Jira 키> <type>(<scope>): <subject>`        | 한글    | 한글 |
| personal | `<type>(<scope>): <subject>`                  | 영어    | 한글 |

- company의 Jira 키는 최근 `git log`에서 같은 작업의 키를 쓴다. 같은 작업인지 확실하지 않으면 추측하지 말고 묻는다
- 판정이 틀린 저장소는 `git config --local commit-message.style personal`(또는 `company`)로 고정한다

## Commit Convention 형식

```
<type>(<scope>): <subject>

<body>

<footer>
```

## Type 목록

| type | 용도 |
|------|------|
| feat | 새 기능 추가 |
| fix | 버그 수정 |
| docs | 문서만 변경 |
| style | 포매팅, 세미콜론 누락 등 (로직 변경 없음) |
| refactor | 버그 수정도 기능 추가도 아닌 코드 변경 |
| test | 테스트 추가 또는 수정 |
| chore | 빌드 프로세스, 보조 도구 변경 (유지보수) |

## Scope 결정 방법

- 변경이 발생한 모듈, 컴포넌트, 파일명 등을 사용
- 예: `auth`, `user`, `api`, `config`, `deps`
- 적합한 scope가 없거나 범위가 너무 넓으면 생략

## Subject 규칙

- 언어는 [저장소별 형식](#저장소별-형식)을 따른다
- 명령형, 현재 시제 사용 ("change" not "changed" nor "changes")
- 영어면 첫 글자 소문자
- 끝에 마침표(.) 없음
- 50자 이내 권장

## Body 규칙

- **한글**로 작성 (company, personal 공통)
- 전체를 짧은 bullet list로 작성. 산문 문단 금지
  - 첫 bullet은 항상 문제나 변경 이유. 정리하면서 이유를 빠뜨리지 않는다
  - 이어서 원인, 이전 동작과의 차이, 조치
- 명사형 종결("~함", "~제거"). 명령형, 서술형 어미 금지
- bullet 한 줄은 72자 이내. 넘으면 줄을 바꾸지 말고 bullet을 쪼갠다
- 기호는 `-`만. 하위 bullet은 2칸 들여쓰기, 최대 2단계 (절차, 구성 요소 같은 세부)
- body가 자명한 경우 생략 가능
- 저장소 밖 문서(`~/project-docs/...`의 ADR·spec·티켓)를 참조하지 않는다. 필요한 이유는 본문에 직접 적는다([저장소 텍스트의 문서 참조](../shared/project-docs-storage.md))

## 출력 형식

생성된 커밋 메시지를 아래 형식으로 출력:

company:

```
PROJ-123 fix(sync): 변경 없는 파일 업로드 생략

- 변경 없는 파일까지 매번 다시 올려 동기화에 5분 걸림
- 수정 시각만 비교해 checkout 직후 파일을 모두 변경으로 판정
- 내용 해시 비교로 바꿔 같은 파일은 건너뜀
  - 해시는 .sync-cache에 저장해 다음 실행에서 재사용
```

personal:

```
fix(sync): skip unchanged files on upload

- 변경 없는 파일까지 매번 다시 올려 동기화에 5분 걸림
- 수정 시각만 비교해 checkout 직후 파일을 모두 변경으로 판정
- 내용 해시 비교로 바꿔 같은 파일은 건너뜀
  - 해시는 .sync-cache에 저장해 다음 실행에서 재사용
```

변경 사항이 여러 논리 단위로 나뉘는 경우, 각각의 커밋 메시지를 별도로 제안하고 분리 커밋을 권장.
