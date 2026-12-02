---
name: agy-review
description: Antigravity CLI(agy)로 git 변경을 리뷰해 다른 모델의 두 번째 의견을 받고, Claude가 지적마다 코드로 검증해 보고. 인자가 없으면 커밋 안 한 변경, 커밋 hash나 범위(A..B)를 주면 그 변경. 보고만 하고 고치지 않음.
argument-hint: "[커밋 hash | A..B] (생략하면 커밋 안 한 변경)"
disable-model-invocation: true
---

# agy-review

같은 모델이 쓰고 같은 모델이 리뷰하면 같은 곳을 놓친다. 그래서 다른 회사 모델(Antigravity)에게 정확성 버그 리뷰를 받고, Claude가 그 지적을 코드로 검증해 오탐을 걸러 보고한다. 코드는 고치지 않는다 - 고칠지는 보고를 본 사용자가 정한다.

## 절차

### 1. 실행

`<임시 루트>`는 Windows Git Bash `$(cygpath -m "$TEMP")`, macOS `${TMPDIR:-/tmp}`. `HOME_W`는 Windows `$(cygpath -m ~)`, macOS `$HOME`.

리뷰할 저장소 안에서 실행한다. Bash 도구 timeout은 `660000`(agy 제한 10분보다 길게).

```bash
OUT="<임시 루트>/claude-tmp/agy-review-<YYYYMMDD-HHMMSS>"
bash "<HOME_W>/.claude/skills/agy-review/agy-review.sh" "$OUT" [<인자>]
```

[agy-review.sh](agy-review.sh)가 하는 일:

- 리뷰 대상 수집
  - 인자 없음: `git diff HEAD` + untracked 텍스트 파일 목록(바이너리, 빈 파일 제외). index는 건드리지 않는다.
  - 커밋 hash: `git show`, 범위: `git diff A..B`
- diff와 untracked 목록을 `$OUT`에 파일로 저장하고 `--add-dir`로 넘긴다 - 큰 diff는 Windows 명령줄 길이 제한에 걸린다.
- 세션 한정 [settings.json](settings.json)으로 파일 읽기만 허용하고 쓰기, 셸, URL, MCP를 막는다.
  - 셸까지 막는 이유: 허용도 거부도 안 하면 headless agy가 셸을 쓰려다 거부되고 빈 응답으로 끝난다.
- `--effort high`, `--print-timeout 10m`. 모델 이름은 고정하지 않는다 - 이름이 바뀌면 대체 없이 exit 1로 끝난다.
- [findings.schema.json](findings.schema.json)으로 지적마다 `file`, `line`, `severity`, `title`, `reason`을 받는다.
- 실행 전후 `git status --porcelain`이 다르면 결과를 버린다 - deny 규칙이 뚫렸을 때 대비.
- agy는 권한이 거부돼도 exit 0으로 끝난다. stderr에 `denied`가 있거나 `structured_output`이 없으면 실패로 본다 - 빈 결과를 "버그 없음"으로 보고하지 않게.

### 2. 종료 코드 처리

- `0`: 3단계로.
- `3`(변경이 3000줄 초과): 출력된 줄 수와 파일 목록을 보여 주고 고르게 한다.
  1. 그대로 리뷰 - 같은 명령에 `--force`를 붙여 다시 실행
  2. 범위를 줄임 - 커밋 hash나 범위를 다시 받는다
- `4`(리뷰할 변경 없음): 그대로 알리고 끝낸다.
- `1`: 출력의 stderr를 보여 주고 끝낸다. 아래 경우는 안내를 붙인다.
  - agy를 못 찾음: Antigravity CLI 설치를 안내.
  - `authentication required`: 터미널에서 `agy`를 한 번 대화형으로 실행해 로그인하라고 안내.
  - 신뢰 폴더(trusted workspace) 관련 문구: 그 저장소에서 `agy`를 대화형으로 실행해 신뢰를 승인하라고 안내. `~/.gemini/antigravity-cli/settings.json`을 직접 고치지 않는다 - 보안 설정이라 사용자가 정한다.
  - 작업 트리가 바뀜: 바뀐 파일을 보여 주고 사용자가 확인하게 한다. 되돌리지 않는다.
- 재시도하지 않는다. 실행마다 Antigravity 한도를 쓴다.

### 3. 검증

`$OUT/out.json`의 `structured_output.findings`를 읽고, 지적마다 Claude가 직접 코드를 연다(서브에이전트에 맡기지 않는다 - 근거가 빠지지 않게).

- 커밋 안 한 변경이면 작업 트리 파일, 커밋/범위면 `git show <끝 커밋>:<file>`의 해당 줄과 주변을 읽는다.
- 판정
  - 확인됨: 코드로 버그가 재현되는 경로를 설명할 수 있음
  - 근거 부족: 맞을 수도 있지만 호출 조건, 런타임 상태 등 코드만으로 확인할 수 없음
  - 틀림: 코드가 지적과 다름 (이미 처리됨, 줄을 잘못 짚음 등)
- 지적이 없으면 "Antigravity가 찾은 버그 없음"으로 보고한다. Claude가 따로 리뷰를 더하지 않는다 - 그건 `/code-review`의 일이다.

### 4. 보고

한글로, 판정별로 묶는다.

- 확인됨 / 근거 부족 / 틀림 순서. 항목마다
  - `절대경로:줄` - 제목 (심각도)
  - Antigravity의 이유 한 줄 요약
  - Claude 판정의 근거 한두 줄
- 끝에 Antigravity 원문(`title`, `reason` 영어 그대로)을 번호 목록으로 붙인다.
- 리뷰 대상, 줄 수, `duration_seconds`, `usage.total_tokens`를 한 줄로.
- 고치지 않는다. 고칠 항목은 사용자가 고른다.

보고 전에 `$OUT`을 `rm -r "$OUT"`으로 지운다. 다른 명령과 묶지 않고 단독으로 실행한다.
