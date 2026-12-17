# 다이어그램 (정본)

다이어그램을 그리는 스킬(`explain-change` -> `walkthrough`·`poc`, `code-tour`, `improve-codebase-architecture`, `ticket-recon`)이 공유하는 차트 선택과 표기 규칙. 종류를 고정해 그리면 그림마다 답할 질문이 없어지고, flowchart 한 장에 로드 시점과 런타임 흐름이 섞인다. 그래서 **리뷰어 질문 -> 차트**로 고르고, 다른 장이 이미 답한 질문은 그리지 않는다. org heading 배치는 [reading-doc.md](reading-doc.md), 스킬 고유 패턴은 각 스킬에 남긴다.

## 카탈로그

닫힌 목록. 여기 없는 차트는 쓰지 않는다.

| kind | 차트 | 답하는 질문 | 트리거 |
| --- | --- | --- | --- |
| `tree` | `treeView-beta` | 변경 파일이 저장소 어디에 놓이나 | 신규 파일이 있거나 변경 파일이 2개 이상 디렉터리에 걸침 |
| `overview` | `swimlane-beta TB` | 시점끼리 무엇을 넘기며 이어지나 | 흐름이 2개 이상 시점에 걸침 |
| `sequence` | `sequenceDiagram` | 한 시점 안에서 어떤 순서로 일어나나 | 호출 흐름이 있음. 시점마다 1장 |
| `state` | `stateDiagram-v2` | 어떤 상태를 거치나 | 상태 enum/필드와 그 전이 코드가 추가/변경됨 |
| `er` | `erDiagram` | 설정/데이터는 어떤 모양이고 무엇이 무엇을 참조하나 | 설정/스키마/DTO 모양이 바뀌고 엔티티 2개 이상이 서로 참조 |
| `logic` | `flowchart LR` | 한 함수 안에서 어떻게 판정하나 | 한 함수에 판정 분기 3개 이상이고 sequence `alt`로 담기 어려움 |
| `class` | `classDiagram` | 어떤 추상을 새로 세우나 | 새 인터페이스/기반 클래스 도입, 또는 상속 깊이 2 이상. 기존 계약을 구현만 하면 그리지 않음 |
| `cross-section` | `block-beta` (`columns 1`) | 무엇이 어느 층에 있나 | 계층 지도가 필요한 문서(`code-tour` 단면도, `improve-codebase-architecture`) |
| `module` | `flowchart LR` | 누가 누구에 의존하나 | 명시 요청 전용. 자동 선택하지 않음 |

- **시점**: 같은 시간축에서 일어나는 흐름의 묶음. 예) 로드/등록, 요청 처리, 갱신, 종료.
  - 시점 이름은 그 장의 `title`이 된다.
  - 변경이 닿은 시점만 그린다.
- **1장만 고를 때**(호출자가 `max: 1`): `overview`(시점 2개 이상) > `sequence`(시점 1개) > `tree` > 없음.
- 제외한 것과 이유
  - `architecture-beta` / 경계 `block`: 런타임 경계는 sequence `box`가, 저장소 위치는 `tree`가 답한다.
  - `eventmodeling`, `gantt`, `pie`, `gitGraph`, `timeline`, `mindmap` 등: 코드 이해에 답하는 질문이 없다. `pie`는 §측정 결과에서만 쓴다.
  - `sankey`: 방향과 합계가 있는 차트라 "함께 바뀜"(무방향, 합계 무의미)에 맞지 않는다.
  - `radar`: 축마다 단위가 달라 모양이 쉽게 왜곡된다.
  - `treemap`: "크다"는 보이지만 "나빠지고 있다"는 안 보인다.

## 저장소 진단

한 변경이 아니라 저장소가 나빠지는 곳을 찾는 차트. 재료가 diff가 아니라 git 이력이라 위 카탈로그의 `auto` 대상이 아니다. mermaid는 [smell_map.py](../improve-codebase-architecture/smell_map.py)가 생성하고, 쓰는 쪽은 그대로 싣는다(편집 금지) - quadrant 점 이름 따옴표, 크기, bar 색 같은 표기 함정을 스크립트가 고정한다.

| kind | 차트 | 답하는 질문 | 측정 |
| --- | --- | --- | --- |
| `hotspot` | `quadrantChart` | 크고 자주 바뀌는 파일은 | x = 기간 내 수정 커밋 수, y = 빈 줄 제외 줄 수. 곱 상위 15개, 그 안에서 로그 min-max |
| `co-change` | `flowchart LR` 무방향 | 서로 몰라야 할 파일이 같이 바뀌나 | 다른 디렉터리 쌍, 5회 이상, 결합도 30% 이상. 파일 30개 초과 커밋과 `.h`/`.cpp` 짝 제외 |
| `growth` | `xychart-beta horizontal` bar | 어디가 부풀고 있나 | 기간 끝 - 시작 줄 수, 신규 파일은 0부터. 수정 상위 300개 텍스트 파일 중 상위 10 |

- `co-change` 엣지 의미는 "함께 바뀜" 하나뿐이라 "의존과 흐름을 섞지 않음" 원칙과 충돌하지 않는다.
- 기본 제외: 바이너리(`uasset`, `dll`, `xlsx` 등), 생성 코드(`*.generated.*`, `*Generated.*`), 서드파티/빌드 산출 디렉터리, lock 파일, 데이터(`csv`, `xml`, `xsd`, 로컬라이제이션). 데이터는 `--include-data`로 포함.

## 측정 결과

코드 모양이 아니라 실행해서 얻은 수치("답이 무엇인가")를 보여주는 차트. 재료가 diff가 아니라 실행 증거라 위 카탈로그의 `auto` 대상이 아니다. 쓰는 곳: `poc` 결론, trade-off.

| kind | 차트 | 답하는 질문 | 트리거 |
| --- | --- | --- | --- |
| `share` | `pie showData` | 전체 중 얼마가 X인가 | 서로 겹치지 않고 합이 전체가 되는 조각 2-5개 |
| `measure` | `xychart-beta` bar (+ `line` 기준선) | 측정값끼리, 또는 기준 대비 얼마나 큰가 | 같은 단위 값 2개 이상, 또는 값 1개 + 합의된 기준 |
| `series` | `xychart-beta` line (+ 기준선) | 반복 측정이 얼마나 흔들리나 | 같은 측정 3회 이상 |

- **실측 값만 그린다.** 분석·추정 값은 그리지 않는다 - 그림에 들어가면 추정이 실측처럼 읽힌다.
- **겹치는 조각은 `share` 금지.** 부분 합이 전체를 넘거나(공유 포함 집계) 나머지가 정의되지 않으면 `measure`로.
- **값은 x축 라벨에 넣는다**(`"ContentInfo 로드 1.8초"`). `showDataLabel`은 작은 막대에서 글자가 점처럼 작아지고 `horizontal`에서는 안 보인다.
- **라벨이 길거나 항목이 4개 이상이면 `horizontal`.** 세로 막대는 x축 라벨이 잘린다.
- **색은 frontmatter로 고정** - 사용자 테마(`redux-color`)의 xychart 기본 막대색은 배경과 거의 같다. 첫 색 = 막대, 둘째 색 = 기준선.
- **기준선은 범례가 없다** - title에 "빨간 선 = 기준 <값>"을 넣는다. 기준선 = 모든 x에 같은 값을 넣은 `line`.
- **항목마다 부분/전체 쌍이면 `bar` 2줄을 겹친다**(예: 테이블 전체 vs exclusive). 나중 줄이 위에 그려지므로 전체를 먼저, 부분을 나중에. 색은 전체 연하게 / 부분 진하게(`"#a9c1e0, #4a78b5"`), title에 "연한 막대 = 전체, 진한 막대 = <부분>", 라벨에 두 값(`"ActionClassTable 692 / 21"`).
- **값 차이가 1,000배를 넘으면 그리지 않는다** - log scale이 없어 작은 쪽이 보이지 않는다. 텍스트로.
- **title에 단위와 측정 횟수.** 예) `"구간 시간 (초, 1회)"`.
- `quadrantChart`, `radar`는 여기서도 쓰지 않는다 - trade-off 축은 대부분 정성 값이라 점수를 매기면 지어낸 수치가 된다.

```mermaid
---
config:
  themeVariables:
    xyChart:
      plotColorPalette: "#4a78b5, #d9534f"
---
xychart-beta
  title "2회 실행 메모리 차이 (%) - 빨간 선 = 기준 1%"
  x-axis ["AnyTableBytes 0.03%", "UsedPhysical 2.8%"]
  y-axis "차이 %" 0 --> 3
  bar [0.03, 2.8]
  line [1, 1]
```

```mermaid
pie showData
  title 로드 메모리 3,919 MiB 중 테이블 기인 (MiB)
  "테이블 기인" : 2742
  "그 외" : 1177
```

## 한 장에 한 관심사

- **flowchart 한 장에 의존과 흐름을 섞지 않는다.** 시간 순서가 있는 관계(호출, 전송, 이벤트, 훅)는 `sequence`로 그린다.
- `module`과 의존 flowchart의 엣지 동사는 정적 의존만: `depends on`, `imports`, `knows`, `uses`, `leaks <무엇>`.
  - `calls`, `sends`, `raises`, `notifies` 같은 흐름 동사가 필요하면 그 그림은 `sequence`다.
- `logic`은 함수 하나의 내부만. 함수 경계를 넘는 화살표가 생기면 `sequence`다.
- `overview`는 시점 간 연결이 요점이다. 시점 안의 세부 호출은 그 시점의 `sequence`에 둔다.

## 공통 표기

- **노드 라벨 = 식별자 + 역할 한 줄.** `<br/>`로 역할을 붙인다. 역할은 이름 풀이가 아니라 책임 서술.
  - flowchart/swimlane/block: `Sel["libre08Shared/WatchWorkoutSelection<br/>워치 운동 선택 정보 공유"]` - `["..."]`로 감싸 `::`·`<>` 등 특수문자에도 구문을 지킨다.
  - sequence: `participant Sel as libre08Shared/WatchWorkoutSelection<br/>워치 운동 선택 정보 공유`
  - class: `class Foo["Foo<br/>역할"]`
  - tree: `파일명 ## 역할`
- **엣지 라벨 = 관계 동사.** 무라벨 엣지는 "뭔가 연결돼 있다"까지만 읽힌다.
- **추정은 선 모양이 아니라 라벨 앞 `?`로.** 선 모양에는 이미 관계 의미가 걸려 있다(class `..>` = UML 의존, sequence `-->>` = 응답). grep/read로 확인한 것만 무표시.
  - flowchart/swimlane: `PCM -->|?sends| Sel`
  - class: `Workout ..> Selection : ?creates`
  - sequence: `CV ->> WCM: ?chooseExercise(offset:)`
- **캡션 범례는 조건부.** 추정 엣지가 하나라도 있을 때만 "?=추정"을 넣는다.
- **추정이 전체 엣지의 1/3을 넘으면 그대로 내지 않는다.** 더 확인하거나, 확인 못 한 엣지는 빼고 캡션에 "관계 N개 미확인"을 적는다.
- **변경 노드는 하이라이트.** `classDef changed fill:#ffe9a8,stroke:#c08a00` + `class <Id> changed`. `class` 지정은 노드 하나당 한 줄 - `class A,B changed`는 무효 구문.
  - tree는 `파일명 :::highlight` (`:::` 앞 공백 필수).
  - sequence는 하이라이트가 없다. 변경 participant를 `box`로 묶는다.
    + 예외: 전/후 통합 장은 아래 "전/후 통합 표기"를 따른다. `code-tour` 스펙 질문 답 장은 규칙을 지키는 분기 메시지 구간을 `rect rgb(200, 220, 250)`(파랑)으로 감싼다 - 노랑은 "변경" 전용.
- **전/후 통합 표기**(`explain-change`의 `compare`, `code-tour` 전/후 대비 답 그림): 전/후를 한 장에 합쳐 같은 자리에서 비교하게 한다. 삭제된 요소도 그림에 남긴다.

  | 차이 | 색 | sequence | state/er |
  | --- | --- | --- | --- |
  | 추가 | 초록 `rgb(200, 240, 200)` | 메시지 구간 `rect`, participant는 같은 색 `box` | `classDef added fill:#c8f0c8,stroke:#2e8b2e` |
  | 삭제 | 빨강 `rgb(250, 200, 200)` | 메시지 구간 `rect` + `-x` 화살표 + 라벨 앞 `(삭제)`, participant는 같은 색 `box` | `classDef removed fill:#fac8c8,stroke:#c03030,stroke-dasharray:4 3` |
  | 변경 | 노랑 `rgb(255, 233, 168)` | 메시지 구간 `rect` + `Note`에 `전: <이전 라벨>` | `classDef changed fill:#ffe9a8,stroke:#c08a00` |

  - 삭제는 색과 모양(`-x`, `(삭제)`, 점선 테두리) 둘로 표시한다 - 흑백 출력, 색약에서도 구분되게.
  - 변경 vs 삭제+추가는 [explain-change](../explain-change/SKILL.md) §4 기준(의미 판단 없이 기계적으로).
  - 캡션 끝에 실제로 쓴 색만 범례로 붙인다. 예) `초록=추가, 빨강=삭제`.
  - 변경 전에 없던 대상은 색 없이 한 장 + 캡션 앞에 `신규 흐름 - `. 전부 초록이면 구분 효과가 없다.
- **노드 상한 ~15.** 넘으면 가장 먼 홉, 변경과 무관한 잎부터 가지치기하고 캡션에 "외 N개 생략".
- **유효 엣지가 0이면 그리지 않는다.** 빈 다이어그램 금지(`tree`·`cross-section`은 노드만으로 성립).
- 방향: flowchart는 `LR` 기본, swimlane은 `TB` 고정. flowchart가 가로로 길어져 고정 폭 렌더에서 글자가 작아지면 `TD`.

## 문법 예시

### tree

```mermaid
treeView-beta
    Plugins/
        Build/
            NotificationService.cs ## sink 팬아웃
        GoogleChat/
            GoogleChatPlugin.cs :::highlight ## 진입점, 서비스 등록
            GoogleChatWebhookSender.cs :::highlight ## POST와 실패 격리
```

- 변경 파일과 그 파일을 이해하는 데 필요한 이웃 파일만. 저장소 전체를 펼치지 않는다.

### overview

```mermaid
swimlane-beta TB
  subgraph load [로드/등록]
    scan["ServerApp<br/>플러그인 DLL 로드"]
    reg["GoogleChatPlugin<br/>ConfigureServices"]
  end
  subgraph run [config 갱신 전송]
    fan["NotificationService<br/>sink 팬아웃"]
    send["GoogleChatWebhookSender<br/>webhook POST"]
  end
  scan -->|loads| reg
  fan -->|calls sink| send
  reg -->|registered sink| fan
  classDef changed fill:#ffe9a8,stroke:#c08a00
  class reg changed
  class send changed
```

- lane = 시점, lane 순서 = 시간 순서.
- 노드는 굵은 단계만. lane을 넘는 엣지 라벨은 앞 시점이 넘기는 것(등록된 객체, 바인딩된 설정 등).
- 노드는 lane 하나에만 속한다. 같은 노드를 두 lane에 쓰지 않는다.

### sequence

```mermaid
sequenceDiagram
  box Horde 호스트
    participant SA as ServerApp<br/>플러그인 로드
    participant PC as PluginCollection<br/>서비스 등록
  end
  box GoogleChat 플러그인
    participant GP as GoogleChatPlugin<br/>진입점
  end
  SA ->> PC: AddPlugin(assembly)
  PC ->> GP: ?ConfigureServices(services)
  GP ->> GP: AddSingleton(INotificationSink, GoogleChatNotificationSink)
```

- 시점 하나에 1장. 소유 경계(호스트/플러그인/외부)는 `box`로 묶는다.
- 분기는 `alt`/`else`, 반복은 `loop`.

### sequence 전/후 통합

```mermaid
sequenceDiagram
  participant View as SettingsView<br/>내보내기 버튼
  participant File as DebugLogFile<br/>아이폰 로그
  box rgb(200, 240, 200) 추가
    participant Merge as DebugLogMerge<br/>시각순 병합
  end
  View ->> File: makeExportFile()
  rect rgb(250, 200, 200)
  File -x File: (삭제) 이전 + 현재 파일 이어 붙이기
  end
  rect rgb(200, 240, 200)
  File ->> Merge: merged(ownLog, received)
  end
  rect rgb(255, 233, 168)
  File ->> View: exportURL
  Note over File,View: 전: exportFile
  end
```

- 캡션 예) `내보내기 때 이어 붙이기가 시각순 병합으로 바뀜 - 초록=추가, 빨강=삭제, 노랑=변경`.

### cross-section

```mermaid
block-beta
  columns 1
  a["UI - ind, rli<br/>헤더에 예산 표시"]
  b["상태 - state<br/>사용량 캐시와 갱신 조율"]
  c["경계 - fetch<br/>포털 API 호출, 인증"]
  d["외부 - agent-shell, url-queue"]
```

- 위가 사용자 쪽, 아래가 외부 쪽. 화살표를 그리지 않는다 - 흐름은 `sequence` 몫.

`state`·`er`·`logic`·`class`·`module`은 mermaid 표준 문법 그대로 쓰고 위 공통 표기만 지킨다.

## org 렌더

- org mermaid 블록: `#+begin_src mermaid :file <경로>.png`. 크기 옵션(`:width`, `:scale`)은 블록에 쓰지 않음 - doom config의 `org-babel-default-header-args:mermaid` 기본값(`:width "2048" :scale 3`)으로 통일. `:width`(mmdc `-w`)는 뷰포트 폭일 뿐 그림을 늘리지 않고, 해상도는 `:scale`(mmdc `-s`, device scale factor)이 정함.
- `:file` 이름에 kind를 넣는다. `sequence`가 여러 장이면 시점 slug를 붙여 겹치지 않게 한다(`<slug>-sequence-load.png`).
- 렌더는 온디맨드 - 사용자가 `C-c C-c`/export로 PNG를 만든다(pre-render하지 않는다).
