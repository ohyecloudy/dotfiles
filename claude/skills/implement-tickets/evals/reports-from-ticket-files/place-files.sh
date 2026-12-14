#!/usr/bin/env bash
set -eu
cp -R "$(dirname "$0")/files/." .
git init -q
git config user.name eval
git config user.email eval@example.com
git add -A
git commit -qm "chore: initial fixture"
git commit -q --allow-empty -m 'feat(price): add apply_discount'
