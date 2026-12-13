---
name: algorithmic-art
description: p5.js로 seed 기반 제너레이티브 아트(generative art)를 만들어 ~/algorithmic-art/에 저장. 알고리즘 철학 문서(.md)를 먼저 쓰고, templates/viewer.html을 바탕으로 파라미터 슬라이더와 seed 이동이 있는 HTML 파일 하나를 만든 뒤 headless 브라우저 스크린샷으로 렌더링을 확인. 사용자가 코드로 그림을 만들어 달라고 하거나 generative art, algorithmic art, flow field, particle system, p5.js 그림을 요청할 때 사용. 정적인 포스터나 한 장짜리 이미지면 canvas-design을 씀. 기존 작가 작품을 베끼지 않고 새로 만듦. 원본은 anthropics/skills의 algorithmic-art.
argument-hint: "만들고 싶은 그림의 주제나 분위기 (생략하면 묻는다)"
license: Complete terms in LICENSE.txt
---

# algorithmic-art

코드로 그림을 그리는 제너레이티브 아트를 만든다. 결과는 브라우저에서 바로 열리는 HTML 파일 하나다. 같은 seed면 항상 같은 그림이 나오고, 사용자는 seed와 파라미터를 바꿔 가며 변형을 둘러본다.

산출물은 둘이다.

- 알고리즘 철학 문서 - 어떤 규칙으로 그림이 생기는지 설명하는 글
- 인터랙티브 HTML - 철학을 p5.js 코드로 옮긴 것

원본은 [anthropics/skills](https://github.com/anthropics/skills)의 `skills/algorithmic-art`(커밋 `c82f95b`, Apache 2.0, `LICENSE.txt`). 이 SKILL.md는 원본을 한글로 다시 쓰고 수정한 파일이다 - 강조 문구 정리, 모순 정리, 저장 위치/렌더링 확인/보고 단계 추가. 템플릿 두 개와 `LICENSE.txt`는 원본 그대로다.

## 원칙

- 기존 작가나 작품을 베끼지 않는다. 사용자가 특정 작가 스타일을 요청해도 그 작가의 대표 작품을 재현하지 않고, 분위기만 참고한 새 알고리즘을 만든다.
- 철학이 알고리즘을 정한다. "어떤 패턴을 쓸까"(flow field, particle 등 목록에서 고르기)가 아니라 "이 철학을 코드로 어떻게 표현할까"로 생각한다. 템플릿의 flow field 예시를 그대로 쓰지 않는다.
- 같은 seed는 항상 같은 그림을 만든다. `random()`, `noise()`는 모두 seed를 고정한 뒤에만 쓴다. `Math.random()`은 Random seed 버튼에서만 쓴다.
- 코드는 90% 알고리즘, 10% 조절 가능한 파라미터. 파라미터는 "이 시스템에서 무엇을 조절할 수 있나"(개수, 크기, 속도, 확률, 비율, 각도, 임계값)로 정한다.

## 절차

### 1. 요청 확인

- 인자나 메시지에서 주제, 분위기, 색 취향을 읽는다. 아무것도 없으면 무엇을 그리고 싶은지 한 번 묻는다.
- 사용자 요청은 출발점이다. 철학과 알고리즘 선택을 좁게 묶지 않는다.

### 2. 알고리즘 철학 작성

그림이 생기는 규칙을 글로 먼저 정한다. 다음 단계의 구현은 이 글만 보고 한다.

- 사조 이름: 영어 1-2단어. 예) `Organic Turbulence`, `Sediment Memory`
- 본문: 한글 4-6단락. 아래 중 이 그림에 맞는 것을 골라 쓴다.
  - 계산 과정과 수학적 관계
  - noise 함수와 무작위 패턴
  - 입자 움직임과 힘의 장(field)
  - 시간에 따른 변화와 상태
  - 파라미터 변화로 생기는 복잡함
- 같은 개념을 반복하지 않는다. 방향은 구체적으로 쓰되, 구현에서 고를 여지를 남긴다.
- 마지막 단락에 품질 기준을 적는다 - 무엇을 신중하게 조정해야 그림이 완성되는지(예: 진폭, 간격, noise 배율).

철학 예시(축약 - 실제는 4-6단락):

- `Organic Turbulence` - 여러 octave의 Perlin noise로 만든 flow field를 수천 개 입자가 따라가며 궤적을 쌓는다. 빠른 입자는 밝게, 느린 입자는 어둡게.
- `Quantum Harmonics` - 격자 위 입자마다 sin 파동 위상을 갖는다. 가까운 입자끼리 위상이 간섭해 보강되면 밝은 점, 상쇄되면 빈 곳이 된다.
- `Recursive Whispers` - 황금비로 제한한 각도로 가지가 재귀적으로 갈라진다. 작은 noise로 완전한 대칭을 깨고, 깊어질수록 선이 가늘어진다.
- `Field Dynamics` - 수식이나 noise로 만든 vector field. 입자가 가장자리에서 생겨 field를 따라 흐르다 경계에서 사라지고, 흔적만 남는다.
- `Stochastic Crystallization` - 무작위 점에서 시작해 relaxation으로 원 채우기(circle packing)나 Voronoi 분할이 안정될 때까지 반복. 색은 셀 크기나 이웃 수로 정한다.

### 3. 숨은 주제 정하기

요청에서 읽히는 주제를 알고리즘 안에 드러나지 않게 넣는다. 그 주제를 아는 사람은 알아채고, 모르는 사람은 그냥 그림으로 본다. 파라미터 값, 움직임 규칙, 색 변화에 녹이고 제목이나 글자로 설명하지 않는다.

### 4. 저장 위치 준비

- `~/algorithmic-art/YYYY-MM-DD-HHMM-<slug>/`에 만든다. 디렉터리가 없으면 만든다.
  - `<slug>`: 사조 이름의 영어 소문자 kebab-case. 예) `sediment-memory`
  - 같은 이름이 있으면 덮어쓰지 않고 묻는다.
- 2단계 철학을 `philosophy.md`로 쓴다.

### 5. HTML 구현

`templates/viewer.html`을 Read로 읽고 **그 파일을 그대로 복사한 뒤 바꿀 곳만 고친다.** 처음부터 새로 쓰지 않는다. 저장 파일 이름은 `<slug>.html`.

고정 - 그대로 둔다:

- 레이아웃(sidebar + canvas 영역), sidebar 순서 Seed -> Parameters -> Colors -> Actions
- 스타일(Anthropic 색상, Poppins/Lora 폰트, 밝은 배경 그라데이션). 다크 테마나 다른 폰트로 바꾸지 않는다.
- Seed 영역과 seed 함수(`updateSeed`, `previousSeed`, `nextSeed`, `randomSeedAndUpdate`, `updateSeedDisplay`). seed 숫자 입력란에 번호를 넣으면 그 seed로 바로 이동한다.
- Actions 영역의 Reset 버튼

바꾼다:

- `<title>`, `<h1>`, subtitle - 사조 이름과 한 줄 설명
- `params` 객체 - 이 그림에 필요한 파라미터. `seed`는 항상 포함
- Parameters 영역 - 파라미터마다 `control-group` 슬라이더 하나. 이름, min/max/step을 그림에 맞게
- Colors 영역 - 색을 조절할 필요가 있을 때만. 단색이거나 색이 고정이면 영역째 뺀다
- p5.js 알고리즘 전체 - `setup`, `draw`, 클래스, `initializeSystem`
- `updateParam`, `updateColor`, `resetParameters` - 실제 파라미터에 맞게 채운다. 템플릿의 `// fill this in`을 하나도 남기지 않는다.

추가한다:

- Actions에 Download PNG 버튼 - `saveCanvas('<slug>-' + params.seed, 'png')`
- 애니메이션이면 Regenerate 버튼(같은 seed로 처음부터 다시 그림). 정지 그림(`noLoop()`)이면 넣지 않는다.

구현 기준:

- 캔버스 1200x1200. `setup()`에서 `canvas.parent('canvas-container')`
- `initializeSystem()` 맨 앞에서 `randomSeed(params.seed)`, `noiseSeed(params.seed)`. 정지 그림이면 `draw()` 맨 앞에서 seed를 고정하고 `redraw()`로 다시 그린다.
- 파라미터나 색을 바꾸면 바로 다시 그린다.
- 모든 코드는 HTML 안에 넣는다. 별도 .js 파일을 만들지 않는다. 외부 자원은 템플릿에 있는 p5.js CDN과 Google Fonts뿐이다.
- 이름 있는 상수를 쓰고, 템플릿 코드 스타일(`const`/`let`, 함수 이름)을 따른다.
- `templates/generator_template.js`는 구조 참고용이다(파라미터 정리, seed 사용, 클래스 구성). 패턴 목록으로 쓰지 않는다.

품질 기준:

- 균형 - 복잡하되 지저분하지 않게, 질서 있되 딱딱하지 않게
- 색 - 무작위 RGB가 아니라 정한 팔레트에서. 그림 색은 자유, UI 색은 템플릿 그대로
- 구도 - 무작위 안에서도 시선이 흐르는 방향이 있게
- 성능 - 애니메이션이면 실시간으로 부드럽게
- 재현성 - 같은 seed + 같은 파라미터 = 같은 그림

### 6. 사용자 요청 시 변형 기능

요청이 있을 때만 같은 HTML 안에 추가한다. 파일을 여러 개 만들지 않는다.

- seed 프리셋 버튼 - 예) "Variation 1: Seed 42"
- 갤러리 모드 - 여러 seed의 작은 그림을 나란히. "변형 100개" 같은 요청이면 seed 1-100

### 7. 렌더링 확인

headless Chrome으로 스크린샷을 찍어 Read로 직접 본다.

```bash
CHROME="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
"$CHROME" --headless=new --disable-gpu --hide-scrollbars --window-size=1400,1000 \
  --virtual-time-budget=8000 --screenshot="<출력 디렉터리>/screenshot.png" "file://<출력 디렉터리>/<slug>.html"
```

- `CVDisplayLink...` 오류 줄은 headless에서 나오는 경고라 무시한다. `bytes written` 줄이 있으면 성공.
- 확인할 것: 그림이 그려졌는지(빈 캔버스, 로딩 문구가 남았는지), sidebar 컨트롤이 파라미터와 맞는지, 철학에서 말한 모양이 보이는지.
- 문제가 있으면 고치고 다시 찍는다. Chrome이 없으면 확인을 건너뛰었다고 보고에 적는다.

### 8. 보고

- 출력 디렉터리 **절대 경로**(홈 아래면 `~`로 줄임)와 파일 목록
- 사조 이름과 그림 설명 2-3줄 - 무엇이 보이고, 파라미터가 무엇을 바꾸는지
- 써 볼 만한 조작 1-2개 - 예) 어떤 슬라이더를 끝까지 올리면 무엇이 달라지는지
- 렌더링 확인을 건너뛰었으면 그 사실

브라우저로 열지 묻지 않고 `open <html 경로>`로 연다.

## 파일

- `templates/viewer.html` - 5단계의 필수 출발점. 원본 그대로
- `templates/generator_template.js` - p5.js 코드 구조 참고용. 원본 그대로
- `LICENSE.txt` - Apache 2.0
