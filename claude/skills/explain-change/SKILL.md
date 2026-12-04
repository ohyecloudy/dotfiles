---
name: explain-change
description: 코드 변경(커밋 hash/범위 또는 diff)을 코드베이스 탐색으로 보강해 설명. 다른 스킬이 변경 분석을 위임하거나, 특정 커밋·diff의 요약·영향 범위·아키텍처 관찰이 필요할 때 사용. 결함·버그 판정은 하지 않고 설명만 한다.
argument-hint: "커밋 hash/범위 또는 diff 소스 (+ 저장소 위치)"
---

# Explain Change

하나의 코드 변경을 읽고 **무엇이 어떻게 바뀌었는지** 구조화된 데이터(JSON)로 설명한다. `walkthrough`(사람 검토용 워크스루), `catch-up`(지난 리포트 이후 CL의 TD 브리핑) 같은 상위 스킬이 이 코어를 호출해 자기 문서를 채운다. diff만 보지 않고 **코드베이스를 탐색**해 diff에 안 담긴 영향 범위·선례까지 복원하는 것이 이 스킬의 존재 이유다.

이 스킬은 **파일을 쓰지 않는다.** JSON을 반환할 뿐, 렌더(org 등)와 저장은 호출자 몫이다.

**분담 원칙**: diff와 코드베이스로 알 수 있는 것은 코어가 낸다. 세션에서만 아는 "왜"(대안을 왜 골랐나 등)와 판정("사람 판단 필요")은 호출자 몫이다.

## 경계

- **결함·버그 탐지는 하지 않는다.** null 역참조, 경계 처리 누락, 성능·스레드 리스크 같은 판정은 이 스킬 밖이다. 그건 호출자나 `/code-review`가 한다.
- 이 스킬은 *설명*한다. 확증 못 한 것은 `inferred` 근거로 표시해 호출자에게 넘긴다("사람 판단 필요"는 호출자가 이 태그로 만든다).
- **평가어는 쓰지 않는다.** "얕다", "개선 필요"는 설계 비판이라 경계 밖이다. 위치·형태·영향의 **사실 서술만** 한다(`codebase-design`의 위치·형태 어휘 참조, 평가는 배제).

## 입력

호출자가 아래 중 하나를 넘긴다.

1. **커밋 hash 또는 범위** + 저장소 위치 → 저장소에서 `git show <hash>` / `git diff <range>`로 diff를 직접 확보한다. 큰 변경도 truncation 없이 전량 확보한다.
2. **diff 텍스트** (+ 가능하면 저장소 위치) → 그대로 분석 소스로 쓴다. 저장소 위치가 있으면 탐색 보강에 쓴다.

호출자는 선택적으로 **원하는 다이어그램**을 함께 지정할 수 있다. `auto` 또는 [diagrams.md](../shared/diagrams.md) 카탈로그의 kind 부분집합, 그리고 선택적 장수 상한 `max: N`. 지정된 것만 §4에서 탐색·생성하고, **지정이 없으면 다이어그램을 만들지 않는다**(안 그릴 걸 탐색하면 낭비 - 탐색 비용을 요청 범위에 맞춘다).

호출자는 선택적으로 **전/후 통합 그림** `compare: [sequence, state, er]`(부분집합)를 함께 지정할 수 있다. 지정한 kind의 다이어그램마다 변경 전 모양을 §4에서 복원해 `diagrams[].mermaid` 한 장에 추가/삭제/변경을 색으로 합쳐 그리고 `diagrams[].compare`를 단다. 전/후를 두 장으로 나누면 리뷰어가 눈으로 오가며 비교해야 하므로 한 장에 합친다. 지정이 없으면 복원하지 않는다.

호출자는 선택적으로 **변경 전 그림** `before: [sequence, state, er]`(부분집합)를 함께 지정할 수 있다. 여러 대안이 함께 보는 기준선용(`poc`) - 지정한 kind의 다이어그램마다 변경 전 모양만 복원해 `diagrams[].before`에 싣는다. 차이 표시는 하지 않는다. 지정이 없으면 복원하지 않는다.

호출자는 선택적으로 **독자의 낯선 영역**([reader-profile.md](../shared/reader-profile.md)로 정한 언어·버전·프레임워크 숙련도)을 함께 넘길 수 있다. 넘기면 §3 사전 지식 판정에 쓴다. 이 스킬이 직접 묻거나 프로필 파일을 고치지는 않는다 - 서브에이전트로 호출되는 경우가 있어 사용자와 대화할 수 없다.

호출자는 선택적으로 **코드 분량 모드** `evidence: "minimal" | "full"`을 지정할 수 있다. 기본은 `minimal` - `reading_order`에 위치·이유만 싣는다. `full`이면 §5에서 `reading_order` 항목마다 심볼과 코드 본문까지 채운다(문서만 읽어도 diff를 대충 이해하게 하려는 호출자용).

한 번의 호출은 **한 변경 단위**(커밋 1개 / 범위 1개 / diff 1건)를 다룬다. 여러 CL·커밋을 가로지르는 묶기는 호출자가 결과를 모아서 한다.

입력이 cp949 등 비 utf-8이면 **utf-8로 변환해** 처리한다. 반환 JSON은 항상 utf-8이다.

## 절차

### 1. diff·통계 확보

입력이 hash/범위면 저장소 위치에서 git으로 diff를 뜬다(diff 텍스트면 그대로). binary는 건너뛴다. 동시에 변경 규모(`stat`: 파일 수, 추가/삭제 라인)를 `git show --numstat` 등으로 확보한다.

### 2. 논리 단위 묶기

**이 입력 diff 안에서만** subsystem/기능 단위로 묶는다(예: "에셋 검증 커맨드렛"). 파일 경계가 아니라 아키텍처 경계로 묶는다. 대개 1~수 개. 여기서 **뺀 부분**(기계적 반복, 포매팅, 자동 생성 등)은 `omitted`에 기록한다.

### 3. 코드베이스 탐색 보강

변경된 **공개 심볼**(함수·타입·시그니처·상수)을 diff에서 식별하고, Grep/Read/Glob와 git(read-only)으로 조사한다.

- **영향 범위(`impact`)**: 그 심볼의 참조처·호출부. diff엔 없고 탐색으로만 복원된다.
- **사전 지식(`prerequisites`)**: 아래 둘 중 하나에 해당하는 것. "무엇"과 "등장 위치"까지 사실로 채우고, "왜 이걸 골랐나·대안"은 호출자 보강 몫으로 남긴다.
  - `no-precedent`: 이 코드베이스에 **선례 없는** 라이브러리·패턴·알고리즘. grep으로 선례 유무를 확인해 판정한다.
  - `reader-unfamiliar`: 호출자가 넘긴 낯선 영역에 속하는, diff에 실제 등장한 언어 기능·프레임워크 기능. 선례가 있어도 포함한다 - 코드베이스엔 흔해도 독자는 모른다. 낯선 영역을 넘겨받지 않았으면 이 종류는 만들지 않는다(독자를 추측하지 않는다).
- 정의·관련 모듈: 아키텍처 관찰의 근거.

### 4. 다이어그램 구성 (요청된 것만)

입력에서 다이어그램이 지정됐을 때만 수행한다. 차트 선택, 트리거, 표기 규칙은 [diagrams.md](../shared/diagrams.md)가 정본이다. **변경 중심 + 2홉 이웃**을 대상으로 한다(§3의 `impact` 탐색을 재사용해 2홉으로 확장한다).

- **선택**
  - `auto`: 카탈로그 트리거에 해당하는 kind만 그린다. `module`은 고르지 않는다. 다른 장이 이미 답한 질문이면 생략한다.
  - kind 부분집합: 그 kind만, 트리거와 무관하게 그린다(유효 엣지가 있을 때).
  - `max: N`: 고른 결과가 N장을 넘으면 diagrams.md의 우선순위로 자른다.
- **시점 분리**: 흐름이 여러 시점(로드/등록, 요청 처리, 갱신 등)에 걸치면 `sequence`를 시점마다 1장씩 만든다. 시점 이름이 그 장의 `title`이다.
- **변경 전 복원**(`compare` / `before` 지정 시): 지정 kind의 각 다이어그램에 대해 같은 대상(같은 시점/상태 머신/엔티티 묶음)의 변경 전 모양을 복원한다.
  - 재료: base 리비전의 같은 2홉 범위 - 커밋 범위면 범위 시작, 커밋 하나면 부모, uncommitted면 HEAD(`git show <base>:<path>`). 저장소 없이 diff 텍스트만 있으면 `-` 라인과 문맥 라인으로 복원하고, 확인 못 한 엣지는 `?`.
  - 전/후가 같으면(participant, 메시지, `alt`/`loop` 분기, 상태, 전이, 엔티티, 필드, 참조 모두 동일) `compare`/`before`를 생략한다.
- **전/후 통합**(`compare` 지정 시): 복원한 전 모양과 후 모양을 `mermaid` 한 장에 합친다. 표기는 [diagrams.md](../shared/diagrams.md)의 "전/후 통합 표기".
  - `compare: "merged"`: 전/후가 다름. 삭제된 요소도 그림에 남기고 추가/삭제/변경을 색으로 구분한다.
  - `compare: "new"`: 변경 전에 없던 대상. 색 없이 후 모양만 그리고 캡션 앞에 `신규 흐름 - `을 붙인다.
  - 변경과 삭제+추가의 경계 - 의미로 판단하지 않고 아래로 기계적으로 가른다.
    + sequence: 출발/도착 participant와 흐름 안 위치가 같고 라벨만 바뀐 메시지 -> 변경. 그 밖의 차이는 삭제+추가.
    + state/er: id가 같고 내용(전이 라벨, 필드)만 바뀜 -> 변경. id가 바뀌면 삭제+추가.
  - 노드 상한을 넘으면 변경과 무관한 잎부터 가지치기한다(diagrams.md 공통). 차이 요소는 지우지 않는다. 두 장으로 나누지 않는다.
- **변경 전 그림**(`before` 지정 시): 복원한 전 모양을 `before`에 차이 표시 없이 싣는다. 변경 전에 없던 대상이면 `before: ""`.
- **근거 표시**: 추정 엣지의 `?` 접두는 `basis` 규율을 그대로 상속한다 - grep/read로 확인한 것만 무표시.
- 코드가 아니거나 관계가 없는 변경은 다이어그램이 안 나올 수 있다.

### 5. 읽는 순서

이 변경을 이해하려면 어느 파일부터 읽어야 하는지(`reading_order`)를 의존·이해 순서로 정한다.

`evidence: full`이면 항목마다 `symbol`(바뀐 심볼 이름)과 `code`를 채운다. 항목 하나 = 심볼 하나. 아래 분량 상수는 이 절에서만 정의한다.

- `SYMBOL_FULL_MAX_LINES = 40`, `HUNK_CONTEXT_LINES = 3`
- `code.kind`: 기존 코드를 고쳤으면 `diff`, 순수 신규 심볼이면 `new`, 삭제만 됐으면 `deleted`
- `code.text`
  - `diff`: `-`/`+`/공백 접두 unified 본문(`@@` 헤더 없음, 원본 인덴트 유지). `deleted`는 `-` 줄만
  - `new`: 원본 코드 그대로
- 분량: 심볼이 `SYMBOL_FULL_MAX_LINES` 이하면 심볼 전체(diff면 심볼 전체를 문맥 줄로 포함). 넘으면 바뀐 hunk + 앞뒤 `HUNK_CONTEXT_LINES`줄, 사이 생략은 `new`면 언어 주석 한 줄(`// ...`, `;; ...`), `diff`면 문맥 줄 ` ...`
- 테스트 항목도 같은 규칙 - 테스트 함수 본문
- 기계적 반복(같은 패턴 N곳)은 대표 1곳만 `code`, 나머지 항목은 `code` 생략
- `deleted`면 `path`는 삭제 전 경로·라인(`git show <sha>^:<파일>` 기준)
- `minimal`이면 `symbol`·`code`를 생략한다

### 6. 출력

아래 JSON을 반환한다. 서브에이전트로 위임돼 호출되면 **최종 반환 텍스트 전체가 이 JSON**이어야 한다(설명 산문을 덧붙이지 않는다).

```json
{
  "stat": { "files": 3, "insertions": 40, "deletions": 12 },
  "units": [
    {
      "title": "논리 단위 제목(한국어)",
      "summary":      [{ "text": "핵심 변경 한 줄", "basis": "diff|codebase|inferred" }],
      "architecture": [{ "text": "위치·형태 서술 한 줄", "basis": "diff|codebase|inferred" }],
      "impact":       [{ "symbol": "Foo::Bar", "refs": ["/abs/path.cpp:120"] }],
      "evidence":     [{ "path": "/abs/path.cpp:120", "origin": "diff|codebase", "before": "수정 전 원본 라인(신규 추가면 \"\")", "snippet": "핵심 라인만" }]
    }
  ],
  "prerequisites": [{ "concept": "개념명", "what": "무엇인지 한 줄", "location": "/abs/path.cpp:40", "reason": "no-precedent | reader-unfamiliar" }],
  "reading_order": [{ "path": "/abs/path.cpp:40", "why": "왜 여기부터", "symbol": "Foo::Bar", "code": { "kind": "diff|new|deleted", "lang": "cpp", "text": "<§5 규칙의 본문>" } }],
  "omitted":       [{ "text": "생략분과 이유" }],
  "diagrams":      [{ "kind": "tree|overview|sequence|state|er|logic|class|cross-section|module", "title": "제목(한국어, sequence는 시점명)", "caption": "무엇을 보는 그림인지 한 줄(추정 엣지 있으면 ?=추정 범례 포함)", "mermaid": "<mermaid 소스 - compare면 전/후 통합>", "compare": "merged | new", "before": "<변경 전 mermaid 소스(차이 표시 없음) | \"\" = 전에 없던 대상>" }]
}
```

`stat`·`prerequisites`·`reading_order`·`omitted`·`diagrams`는 변경 단위 전체 레벨(파일은 논리 단위를 가로지르므로). `units[]`만 논리 단위별이다. `diagrams`는 입력 요청에 따라 §4로 고른 것만 채운다(요청 없으면 빈 배열). `sequence`는 시점마다 항목 하나. `diagrams[].compare`는 `compare` 요청 kind이고, `diagrams[].before`는 `before` 요청 kind일 때 각각 전/후가 다를 때만 있다(§4). `reading_order[].symbol`·`code`는 `evidence: full`일 때만 있다.

## 작성 규칙

- **`basis`(근거 출처)는 필수다.** `diff`=diff 확증, `codebase`=탐색 확인, `inferred`=추정. 추정을 확증처럼 쓰지 않는다. 호출자가 이 태그로 신뢰도를 판단하고 "사람 판단 필요"를 만든다.
- **`impact`·`prerequisites`는 탐색으로 확인한 것만.** 못 찾았거나 해당 없으면 빈 배열. 추측으로 채우지 않는다. 특히 `prerequisites`는 grep으로 선례 없음을 확인한 것(`no-precedent`)과 넘겨받은 낯선 영역에 속하는 것(`reader-unfamiliar`)만.
- **근거 코드(`evidence`)는 최소 라인만.** 함수·hunk 통째 복붙 금지. 논리 단위당 20줄 이내(`before`+`snippet` 합산), 판단을 뒷받침하는 줄만. 이 상한은 `units[].evidence`에만 적용 - `reading_order[].code`는 §5 분량 규칙을 따른다. `origin`으로 diff hunk인지 주변 코드인지 구분한다.
- **`before`는 기존 라인을 고친 evidence에만 채운다.** 같은 diff hunk의 삭제(`-`) 라인에서 그대로 뽑는다(추가 git 조회 불필요) - 순수 신규 추가 라인이면 `before: ""`. diff 형식이라도 원본 hunk 그대로 덤프하지 않고 최소 대비 라인만.
- **경로는 어디에 쓰든 항상 `절대경로:단일라인`.** `/abs/path/foo.cpp:42` 형식. 상대경로(`foo.cpp:42`)·파일명만·라인 범위(`:42-50`)는 emacs evil `gF`/compilation-mode가 점프 못 하므로 금지. `summary`·`architecture` 같은 산문 text에 인라인으로 넣어도 되지만, 그때도 반드시 절대경로:단일라인이어야 한다(절대경로면 문장 중간이어도 점프된다). `impact.refs`·`evidence.path`·`prerequisites.location`·`reading_order.path`도 동일.
- **`text`는 한 항목 = 한 줄.** 산문 문단으로 뭉치지 않는다.
- **다이어그램(`diagrams`)은 §4로 고른 것만 낸다.** 표기(노드 라벨, 관계 동사, `?` 추정, 하이라이트, 노드 상한)는 [diagrams.md](../shared/diagrams.md)를 따른다. `mermaid`엔 소스만 담고 org `#+begin_src` 래핑·`:file`·`:width`는 호출자 몫이다.
- 설명·제목은 한국어. **모든 출력은 utf-8**(입력이 cp949 등이면 변환해 처리).
- 변경이 없거나 코드가 아니면 `units: []`와 빈 배열들을 반환한다.
