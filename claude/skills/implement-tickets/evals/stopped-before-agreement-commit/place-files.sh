#!/usr/bin/env bash
set -eu
cp -R "$(dirname "$0")/files/." .
git init -q
git config user.name eval
git config user.email eval@example.com
git add -A
git commit -qm "chore: initial fixture"
cat >> docs/specs/discount/tickets/01-apply-discount.org <<'ORG'

* 구현 합의

  - 심: shop/price.py의 공개 함수 apply_discount(price, rate)
  - 통합테스트: 면제 - 순수 함수 라이브러리, 단위 테스트로 충분
  - 인수 기준 검증:
    + 10000원에 15%면 8500원: 테스트(apply_discount)
    + 할인율이 0~100 밖이면 ValueError: 테스트(apply_discount)
  - 스크린샷: 없음 - 화면 변경 없음
ORG
cat >> docs/specs/discount/tickets/02-discounted-total.org <<'ORG'

* 구현 합의

  - 심: shop/price.py의 공개 함수 total_with_discount(prices, rate)
  - 통합테스트: 면제 - 순수 함수 라이브러리, 단위 테스트로 충분
  - 인수 기준 검증:
    + [1000, 2500]에 10%면 3150원: 테스트(total_with_discount)
  - 스크린샷: 없음 - 화면 변경 없음
ORG
