#!/usr/bin/env bash
set -euo pipefail

check_module() {
  cabal exec -- ghc -fno-code -fforce-recomp -fdiagnostics-color=never \
    -package baize-core .github/fixtures/TypeSafety.hs "$@"
}

# 先编译有效的调用，排除找不到包或模块等环境问题。
check_module

for example in BAD_SINK BAD_STREAM BAD_MODEL; do
  if diagnostic=$(check_module "-D$example" 2>&1); then
    printf '意外通过类型检查：%s\n' "$example" >&2
    exit 1
  fi
  case "$diagnostic" in
    *"Couldn't match type"*) printf '如预期被类型检查拒绝：%s\n' "$example" ;;
    *) printf '%s\n' "$diagnostic" >&2; exit 1 ;;
  esac
done
