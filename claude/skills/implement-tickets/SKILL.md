---
name: implement-tickets
description: 티켓 묶음의 블로킹 의존 관계를 따라 티켓을 순서대로 구현. 시작할 때 모든 티켓의 구현 합의를 한 번에 받고, 티켓마다 새 컨텍스트 서브에이전트가 implement 절차를 실행.
disable-model-invocation: true
---

# Implement Tickets

티켓 묶음을 의존 순서대로 하나씩 구현한다. 메인 세션은 순서 계산, 사용자 합의, 결과 확인만 맡고, 티켓 하나의 구현은 새 컨텍스트 서브에이전트가 [implement](../implement/SKILL.md) 절차로 한다. 티켓 크기가 "신선한 컨텍스트 윈도우 하나"([to-tickets](../to-tickets/SKILL.md)의 수직 슬라이스 규칙)에 맞춰져 있어서 티켓마다 컨텍스트를 새로 연다.

## 1. 입력

인자로 spec 폴더(`docs/specs/<slug>/`) 또는 티켓 폴더(`.../tickets/`, `docs/tickets/<slug>/`)를 받는다.

- 저장 위치(in-repo/외부)는 [project-docs-storage.md](../shared/project-docs-storage.md)로 판정한다. 외부 모드면 미러 트리에서 읽는다.
- 인자가 없으면 `docs/specs/*/tickets/`, `docs/tickets/*/`에서 미완료 티켓이 있는 폴더를 후보로 제시하고 사용자에게 고르게 한다. silent auto-pick 금지.

## 2. 시작 검사

- 작업 트리가 dirty면 시작하지 않고 멈춘다. 커밋되지 않은 변경이 첫 티켓 구현 커밋에 섞이는 것을 막는다.
  - 외부 모드 티켓 파일은 저장소 밖이라 검사 대상이 아니다.
- 각 티켓 파일의 `:STATUS:`와 "블로킹(Blocked by)" 줄을 읽는다.
  - Blocked by는 항목 앞 두 자리 번호로 해석한다.
  - status 어휘와 블로커 해제 규칙은 [to-tickets](../to-tickets/SKILL.md)의 "티켓 status"와 프론티어 규칙이 정본이다 - `done`, `ready-for-human`만 해제.
- 실행 대상: status가 `ready-for-agent`인 티켓.
- 실행 순서: 블로커 먼저(위상 정렬), 같은 단계는 번호순. 순차 실행만 한다 - 같은 브랜치에 커밋하므로 병렬 금지.
- 아래는 3단계 합의 라운드에서 함께 보여준다.
  - 해석 안 되는 Blocked by 항목, 순환 - 사용자 판단을 받는다
  - 블로커가 `wont-do`/`withdrawn`인 티켓 - 실행 대상에서 뺀다. 사용자가 Blocked by를 고치면 다시 판정한다
  - 블로커가 묶음 밖에 있고 해제되지 않은 티켓 - 실행 대상에서 뺀다

## 3. 일괄 합의

무인 구간에 들어가기 전에 사용자에게 물을 것을 **한 번의 확인 왕복**으로 모두 받는다. 이 왕복이 끝나면 마지막 보고까지 사용자에게 묻지 않는다.

- 실행 순서 목록과 2단계에서 모은 항목
- 실행 대상 티켓마다 implement의 합의 항목: 심(seam), 통합테스트 경로(또는 면제 이유), 인수 기준별 검증 방법, `walkthrough: 예/아니오`(기본 `예`)
  - 뒤 티켓의 심은 아직 없는 코드 위의 계획이다. 구현 중 어긋나면 서브에이전트가 멈춘다(implement의 "사전 합의" 절)
- 독자 프로필: `walkthrough: 예` 티켓 전체의 대상 언어, 프레임워크를 판정해 [reader-profile.md](../shared/reader-profile.md) 기록에 빠진 것을 이 왕복에서 함께 묻고 기록한다

이미 `* 구현 합의` 섹션이 있는 티켓(중단 후 재실행)은 기존 합의를 보여주기만 하고 다시 묻지 않는다. 사용자가 고치라고 하면 고친다.

합의가 끝나면:

- 각 티켓 파일에 `* 구현 합의` 섹션을 쓴다. 형식은 implement의 "사전 합의" 절이 정본이다.
- 정렬은 [org-formatting.md](../shared/org-formatting.md)를 따른다.
- in-repo면 합의 섹션을 쓴 티켓 파일만 스테이징해 별도 `docs:` 커밋 하나로 남긴다([project-docs-storage.md](../shared/project-docs-storage.md)의 "커밋"). 외부 모드면 커밋하지 않는다.

## 4. 티켓 실행 루프

실행 순서대로 티켓 하나씩:

1. 블로커를 다시 확인한다. 앞 티켓 결과로 status가 바뀌었을 수 있다.
2. 시작 커밋을 `git rev-parse HEAD`로 기록한다.
3. 서브에이전트를 **foreground**로 띄운다(`run_in_background: false`). 권한 프롬프트가 사용자에게 전달되고 전체 도구를 쓸 수 있다. 프롬프트에 넣을 것:
   - 티켓 파일 절대 경로
   - "`<implement/SKILL.md 절대 경로>`를 Read해 그 절차를 인라인으로 수행하라. 티켓의 `* 구현 합의` 섹션이 사전 합의다"
   - "보고 끝에 `결과: 완료 | 중단 - <원인>` 한 줄을 붙여라"
4. 결과를 직접 확인한다. 서브에이전트 보고만 믿지 않는다.
   - 티켓 `:STATUS:`가 `done` 또는 `ready-for-human`인가
   - in-repo면 `git log <시작 커밋>..HEAD`에 새 커밋이 있고, `git status`가 깨끗한가
   - 외부 모드면 status만 확인한다(implement가 커밋하지 않음)
5. 확인이 하나라도 실패하거나 서브에이전트가 중단을 보고하면 **전체를 중단**하고 5단계 보고로 간다. 작업 트리는 그대로 둔다 - 정리는 사용자 몫이다. 다시 실행하려면 사용자가 작업 트리를 정리해야 한다(2단계 dirty 검사).

블로커가 `ready-for-human`으로 끝나도 하류 티켓은 계속 진행한다. implement가 "미검증 블로커 위에서 진행" 경고를 남긴다.

## 5. 보고

- 티켓별 한 줄: 번호, 제목, status, 커밋 hash, walkthrough 문서 절대 경로(또는 생략 사유)
- 중단했으면: 중단한 티켓, 원인, 작업 트리 상태, 실행하지 못한 티켓 목록
- 경고 모음: 미검증 블로커 위에서 진행, `프로필 미기록: <이름>`, `walkthrough 생성 실패 - <원인>`
- 사용자 수동 검증 항목 모음: 티켓별로 남은 `- [ ]` 인수 기준
- 실행 대상에서 뺀 티켓과 이유
