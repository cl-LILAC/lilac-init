#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
BIN="${REPO_DIR}/build/lilac-switch-root"

if [[ ! -x "$BIN" ]]; then
  make -C "$REPO_DIR" build-switch-root
fi

PASS=0
FAIL=0

assert_fail() {
  local name="$1" expected_rc="$2" expected_pat="$3"
  shift 3
  local out rc
  set +e
  out="$("$@" 2>&1)"
  rc=$?
  set -e
  if [[ "$rc" -eq "$expected_rc" ]] && grep -qE "$expected_pat" <<<"$out"; then
    echo "  [PASS] $name (rc=$rc)"
    PASS=$((PASS + 1))
  else
    echo "  [FAIL] $name (got rc=$rc expected=$expected_rc, out=$out)" >&2
    FAIL=$((FAIL + 1))
  fi
}

echo "Running lilac-switch-root safety & guardrail tests..."

assert_fail "missing arguments rejected" 2 "usage:" "$BIN"
assert_fail "single argument rejected" 2 "usage:" "$BIN" /sysroot
assert_fail "root '/' as newroot rejected" 2 "non-root" "$BIN" / /sbin/init
assert_fail "relative newroot rejected" 2 "absolute" "$BIN" sysroot /sbin/init
assert_fail "relative init path rejected" 2 "init path must be absolute" "$BIN" /sysroot sbin/init
assert_fail "non-PID-1 execution refused" 2 "PID == 1" "$BIN" /sysroot /sbin/init

# If unprivileged user+pid+mount namespaces are available, verify non-initramfs refusal even as PID 1!
if command -v unshare >/dev/null 2>&1 && unshare -Urmpf -- true 2>/dev/null; then
  assert_fail "PID 1 on real rootfs refused (non-ramfs/tmpfs)" 3 "non-initramfs" \
    unshare -Urmpf -- "$BIN" /tmp /bin/true
else
  echo "  [SKIP] unshare namespace check not available on this host"
fi

echo ""
echo "lilac-switch-root tests: $PASS passed, $FAIL failed."
[[ "$FAIL" -eq 0 ]]
