---
name: to-roam
description: 작업을 마친 뒤 사용자가 org-roam 노트를 직접 쓸 수 있게, 지금 대화 context에서 다시 쓸 지식(개념, 결정과 이유, gotcha, 버린 방식)만 뽑아 노드 제목 추천 3쌍(영어, 한글)과 출처 링크가 붙은 짧은 org 초안을 화면에 출력. 파일로 저장하지 않음.
disable-model-invocation: true
---

# to-roam

작업이 끝난 세션을 org-roam 노트로 정리할 재료를 화면에 출력한다. 노트는 사용자가 직접 쓴다 - 이 스킬은 제목 후보와 짧은 초안만 준다.

## 경계

- **지금 context만** 본다. jsonl 원본, 다른 세션은 읽지 않는다. compact되었으면 요약본까지가 재료다.
- **파일에 쓰지 않는다.** Write, Edit, 정렬 스크립트([org-formatting.md](../shared/org-formatting.md))를 쓰지 않는다.
- **다시 쓸 지식만** 담는다.
  - 담는 것: 개념, 결정과 그 이유, gotcha, 버린 방식과 이유
  - 빼는 것: 한 일 목록, 남은 일, 작업 상태. 커밋과 `session-notes`가 맡는다.
- `session-notes`와 다른 점: 그쪽은 빠짐없이 모아 파일로 저장하는 재료 노트다. 여기는 간략한 지식 노트를 화면에만 출력한다.

## 절차

### 1. 노트 나누기

- 기본은 노트 하나.
- 서로 관계없는 주제(예: git 설정과 에디터 keybinding)를 다뤘으면 주제마다 노트를 나눈다.
- 다시 쓸 지식이 없으면 그렇다고 한 줄로 알리고 끝낸다.

### 2. 제목 추천

노트마다 (영어, 한글) 제목 쌍 3개를 추천한다. 이유는 쌍마다 하나. 추천 1번이 가장 권하는 것.

- 사용자의 위키 제목 관례를 따른다: Wikipedia식 제목 + 한정어는 `/` 뒤.
  - 본 제목: 명사구, 단수, sentence case(첫 글자만 대문자). 여러 단어는 공백으로. 예) `Lambda calculus`
  - 한정어: 같은 이름의 다른 뜻과 겹칠 때만 붙인다. 영어 소문자 kebab-case. 예) `Closure/computer-programming`
  - 겹치지 않는 고유 이름은 한정어 없이. 예) `Git-crypt`
- 한글 제목: 본 제목만 한글, 한정어는 영어 그대로. 예) `클로저/computer-programming`
  - 굳어진 한글 번역이 없는 용어는 영어 그대로 쓴다(전역 CLAUDE.md 규칙).
- 노드에 title/alias를 어떻게 넣을지는 사용자가 정한다. 추천에서 정하지 않는다.

### 3. 본문 작성

- `#+title`을 넣지 않는다. org-roam capture가 만든 노드에 붙여 넣으므로 `*` heading부터 시작한다.
- heading은 주제(개념) 하나에 하나. 고정 분류 heading(개념/결정/gotcha)을 만들지 않는다.
- 본문은 [org-writing.md](../shared/org-writing.md) 규칙 - 한 bullet에 사실 하나, 깊이별 `-`/`+`, 최대 깊이 3, heading 요약.
- `commit-message` body 규칙을 가져온다.
  - 짧은 bullet. 산문 문단 금지
  - 결정이나 버린 방식은 첫 bullet이 이유
  - 명사형 종결. 서술형 어미 금지
  - 줄 폭 숫자 상한은 두지 않는다(org-writing의 의미 단위 규칙).

### 4. 출처

출처는 그것이 증명하는 bullet의 하위 bullet로 붙인다([org-writing.md](../shared/org-writing.md) "출처").

- 외부 문서: `[[URL][설명]]`. 섹션 anchor가 대화에 나왔으면 포함한다.
- 코드 위치: [code-locations.md](../shared/code-locations.md)의 "org 문서 안" 형식. 절대 경로 + 단일 라인 `[[file:C:/abs/path/foo.cpp::42][foo.cpp:42]]`.
- 커밋: hash 앞 10자 + 저장소 이름. 예) `커밋: 1b956f6a2c (dotfiles)`
- 대화 시각, 세션 id 같은 대화 출처는 넣지 않는다.
- 대화에 나오지 않은 URL이나 위치를 지어내지 않는다. 출처가 없는 지식은 출처 없이 둔다.

### 5. 연결 후보

노트마다 org-roam에서 링크로 걸 만한 개념 이름을 최대 5개 고른다. 노드 id는 알 수 없으므로 이름만, 본문 블록 밖에 일반 텍스트로.

## 출력 형식

노트마다 아래 순서. 제목 추천과 연결 후보는 일반 markdown 텍스트, 본문만 ```` ```org ```` 코드 블록 - 본문은 통째로 복사하고 제목은 골라서 옮기게.

````
## 노트 1 - <주제 한 줄>

제목 추천
1. `Closure/computer-programming` / `클로저/computer-programming` - <이유>
2. `Git-crypt` / `Git-crypt` - <이유>
3. ...

```org
* <주제> - <요약>

  - <사실>
    + 이유: <...>
    + [[https://example.com/doc#section][문서 이름 - 섹션]]

* <주제> - <요약>

  - <사실>
    + [[file:C:/abs/path/foo.cpp::42][foo.cpp:42]]
    + 커밋: 1b956f6a2c (dotfiles)
```

연결 후보: <개념>, <개념>, <개념>
````

- 노트가 여러 개면 `## 노트 2 - ...`로 같은 형식을 반복한다.
