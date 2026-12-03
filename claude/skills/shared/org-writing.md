# org 작성 (정본)

org 문서를 쓰는 스킬(`code-tour`, `walkthrough`, `warm-start`, `to-spec`, `to-tickets`, `domain-modeling`, `improve-codebase-architecture`, `poc`, `session-notes`, `friction-audit`, `to-org`)이 공유하는 본문 작성 규칙. 한 bullet에 여러 사실을 몰아 쓰면 훑어 읽을 수 없어서 둔다. 스킬 고유 규칙(식별자 verbatim, 다이어그램 등)은 각 스킬에 남기고, 여기와 겹치는 규칙은 여기 하나만 둔다.

## 짧은 문장 plain list

- 한 bullet = 사실 하나 = 절 하나.
  - "조건 하나 + 결과 하나"(`X하면 Y`)는 한 bullet로 허용.
  - 다른 bullet을 받치는 전제, 이유, 출처는 하위 bullet로 내린다.
- 쪼갤 신호
  - 쉼표나 ` - `로 이은 절
  - 접속어: 다만, 그리고, 이어서, 하지만
  - 문장이 될 만큼 긴 괄호
- 길이 숫자 상한은 두지 않는다. 의미 단위로 판정한다.

## 라벨 bullet

- 값이 짧으면 `라벨: 값`. 값은 단어나 짧은 구만(`예`, `done`, `3개`).
- 값이 문장이거나 여러 개면 콜론 없이 `라벨`만 쓰고 하위 bullet로 펼친다.
- description list(`- 라벨 :: 값`)는 쓰지 않는다.

## 깊이와 기호

- 홀수 깊이 `-`, 짝수 깊이 `+`. plain text로 볼 때 깊이가 눈에 들어오게 한다.
- 최대 깊이 3. 더 필요하면 상위 항목을 heading으로 올린다.

## heading 분할

heading 하나 = 관심사 하나. 한 heading에 bullet이 몰리면 접어서 개요를 볼 수 없다.

- 판정 질문: 최상위 bullet이 모두 같은 질문에 답하는가.
  - 같은 종류의 나열이면 bullet로 둔다(범위 밖 항목들, 비교 축, 수행 단계).
  - 서로 다른 질문(무엇을, 언제 끝, 어디서, 무엇을 안 함)에 답하면 각각 하위 heading으로 올린다.
- 승격 신호: `라벨` + 하위 묶음이 작은 섹션 노릇을 하는 최상위 bullet.
- 하위 없는 `라벨: 짧은 값`은 속성값이라 bullet로 둔다.
- 숫자는 다시 판정하라는 보조 신호다. heading 본문이 15줄을 넘거나 하위를 가진 라벨 bullet이 3개 이상이면 판정 질문을 다시 한다.
  - 넘어도 같은 종류의 나열이면 그대로 둔다. 다만 하위 분류로 묶을 수 있는지 본다.
  - 안 넘어도 관심사가 섞였으면 나눈다.

### heading 요약

접힌 개요만 보고도 내용을 잡게 `**` 이하 heading에 본문 핵심을 붙인다.

- 형식: `** <라벨> - <핵심 요약>`. 요약은 짧은 구 하나 또는 쉼표로 이은 키워드 2-3개.
  - 예: `** 검증할 질문 - 플러그인 로드, config 업데이트 시 메시지 전달`
- 요약은 본문을 대신하지 않는다. 본문 세부는 그대로 둔다.
- 요약이 생기면 라벨 뒤 괄호 보충(`(예/아니오)` 등)은 뺀다.
- 붙이지 않는 heading
  - `*` 최상위 섹션 - 스킬과 워커가 섹션 이름으로 찾아 읽는다.
  - 이미 값이나 요약을 가진 heading(`** 답: 예`, `** N. 제목 - 요약`)
  - 이름 자체가 핵심인 heading(개념명, 질문)
  - 요약이 답을 미리 드러내는 heading(`*** 힌트 1`, `*** 답`)

## 순서

- 번호 목록(`1.`)은 독자가 그 순서대로 실행할 절차에만 쓴다. 하위는 기호 교대 규칙을 따른다.
- 관측된 순서(로그 흐름, 호출 체인)는 번호 없는 형제 bullet을 시간순으로 둔다.
- 한 bullet 안 `->`는 두 항목 연결(원인 -> 결과, 명령 -> 출력)까지. 세 단계 이상이면 형제 bullet로 분해한다.

## 출처

- 커밋 hash, 코드 위치, 실측/분석 표기는 그것이 증명하는 단위에 붙인다.
- 묶음 전체의 출처면 마지막 하위 bullet로 `커밋: <hash>`를 따로 둔다. 라벨 값으로 올리지 않는다.
- 하위 bullet이 없는 단일 bullet은 끝에 ` - <hash>`를 붙여도 된다.

## 2단 `항목 - 보충`

- 왼쪽이 식별자(링크, CL, 이름)이고 오른쪽이 짧은 구면 허용. 목차처럼 훑는 줄이다.
- 오른쪽이 문장이거나 ` - `가 2개 이상이면 오른쪽을 하위 bullet로 내린다.

## 예시

Before - 한 bullet에 결과, 조건, 전제, 근거가 섞임.

```org
  - 답: 예 - 설치본 5.8.0 DLL을 참조해 빌드한 HordeServer.GoogleChat.dll(dll+pdb 2개)을 설치 디렉터리에 넣고 server.json으로 켜면, 서버 재빌드 없이 로드되고 config 갱신 시 Google Chat에 메시지가 도착함
  - 핵심 근거: 실서버 로그 Loading ...GoogleChat.dll -> Configuration updated (success) -> webhook POST HTTP 200 + message name, 약 1초 - b470a1ac31
```

After

```org
  - 답: 예
    + config 갱신 시 Google Chat에 메시지가 도착함
    + HordeServer.GoogleChat.dll(dll+pdb 2개)을 설치 디렉터리에 넣고 server.json으로 켜면 서버 재빌드 없이 로드
      - 설치본 5.8.0 DLL을 참조해 빌드
  - 핵심 근거
    + 실서버 로그 Loading ...GoogleChat.dll
    + Configuration updated (success)
    + webhook POST HTTP 200 + message name
    + 약 1초
    + 커밋: b470a1ac31
```

## 코드 블록

설명 bullet, 위치 링크, src 블록이 빈 줄 없이 번갈아 나오면 어느 설명이 어느 코드에 걸리는지 경계가 사라진다. 블록 본문의 들여쓰기·escape는 [org-formatting.md](org-formatting.md)의 "블록 본문"을 따른다.

- heading 하나 = 코드 블록 하나. 블록이 둘이면 보여주는 사실도 둘이다 - heading을 나눈다.
  - 논리 단위(`**`) 아래 코드가 나오는 단계마다 `***` heading. 요약은 그 코드가 보여주는 것.
  - 논리 단위 본문에는 "왜 읽나" 개요 bullet만 둔다. 코드는 단계 heading 안에만.
  - 코드 없는 마무리 bullet은 `*** 정리 - <요약>` heading으로 둔다(마지막 단계 뒤에 쓰면 그 단계로 흡수된다).
- 단계 heading 안 순서
  1. 설명 bullet - 코드에서 무엇을 볼지
  2. `- 위치: [[file:...][파일:라인]]` - 코드 바로 앞 마지막 bullet. 심볼은 링크 뒤에
  3. 코드 블록
  4. 의미 bullet(선택) - 이 코드에만 걸리는 trade-off, 주의점
- 블록 앞뒤에 빈 줄 하나. [org-formatting.md](org-formatting.md) 정렬이 넣어 주지만 초안부터 지킨다.
- 블록은 heading 본문 들여쓰기(bullet 기호와 같은 열)에서 시작한다. 그래야 list가 블록에서 끊긴다. bullet 텍스트 열(+2칸)에 쓰면 org가 블록을 마지막 bullet 소속으로 보고, 뒤 의미 bullet까지 같은 list로 이어진다.
- 실행 절차(번호 목록) 안의 블록은 예외 - 그 단계 소속이므로 단계 텍스트 열에 둔다.

```org
** 1. 호스트 쪽 경로 - DLL 스캔부터 sink 호출까지

   - 플러그인 코드를 읽기 전에 호스트가 어떻게 부르는지

*** 알림 실행 - 별도 task, 토큰 None, 예외는 Error 로그로 삼킴

    - NotificationService가 sink 호출을 Task.Run으로 감쌈
      + 호출자 토큰은 None
    - 위치: [[file:E:/ue/.../NotificationService.cs::385][NotificationService.cs:385]]

    #+begin_src csharp
      Task task = Task.Run(async () =>
      ...
    #+end_src

    - 플러그인 예외가 서버를 죽이지 않음

*** 정리 - Build 플러그인 참조 필요

    - GoogleChat 플러그인은 HordeServer.Build.dll도 참조해야 INotificationSink를 구현 가능
```

## 공통 표기

- bullet은 물리적으로 한 줄. 문장 중간 하드 줄바꿈 금지(표시는 emacs soft-wrap).
- markdown 백틱(`` `...` ``)은 org 마크업이 아니라 글자 그대로 보인다. 이 규칙 문서들은 markdown이라 예시가 백틱으로 적혀 있어도 org에는 옮기지 않는다 - 식별자는 `=...=`, 그 밖의 이름은 마크업 없이 평문.
- org verbatim(`=...=`) 안에 `=` 문자를 넣지 않는다(구문이 깨진다).
- 한글 조사가 바로 뒤에 붙는 자리에는 마크업을 쓰지 않는다. `~Workout~에`는 org가 마크업으로 인식하지 못해 export에서 깨진다. `Workout 모델에`처럼 조사가 붙지 않게 쓰고, 고쳐 쓰지 못하고 남은 곳은 정렬 단계([org-formatting.md](org-formatting.md))가 `~Workout~ 에`처럼 한 칸 띄운다.
- 헤딩 아래 본문은 별 개수 + 1칸 들여쓴다(`*` -> 2칸, `**` -> 3칸). [org-formatting.md](org-formatting.md) 정렬이 맞추므로 초안에서 손으로 맞출 필요는 없다.
- org 테이블은 표시 폭 100 컬럼 안팎. 테이블은 위 리스트 규칙의 대상이 아니다.
  - org는 셀 내 개행을 지원하지 않는다. 셀을 짧게 써서 한 행에 맞추는 게 우선이고, 긴 설명은 테이블 아래 bullet이나 각주로 뺀다. 내용이 길면 테이블 대신 heading + 리스트를 쓴다.
  - 그래도 이어 써야 할 때만 아래 행으로 이어 쓰고(나머지 셀은 빈칸), 그 테이블의 항목(논리 행) 사이에 구분선 `|---+---|`를 넣는다.
  - 이어 쓴 행이 없는 테이블은 헤더 아래 구분선만 둔다. 구분선마다 export 행 그룹이 끊긴다.
