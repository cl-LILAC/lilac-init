# Agent Instructions (`cl-LILAC/lilac-init`)

`lilac-init` is the lean, unkillable Common Lisp PID 1 supervisor, folded zero-systemd early-boot initrd, and C11 `lilac-spawn` / `lilac-switch-root` trampoline for LILAC OS.

## Engineering Rules

1. **Work in a dedicated git worktree** on a feature branch; never edit directly on `main`.
2. **Strict PID 1 minimalism:** keep PID 1 single-threaded, zero-UI, zero-GPU FFI, zero-D-Bus, and free of disk-logging/policy bloat (persistent logging belongs in `lilac-logd` in `lilac-os`).
3. **0 B idle allocation gate:** keep the PID 1 idle loop (`reap-orphans` / `poll-fds`) allocation-free and all Lisp + C (`lilac-spawn`, `lilac-switch-root`) test suites green.

## Generix Handbook (Required on Every Change)

Whenever you add, modify, refactor, or remove user-visible behavior, apps, commands, settings, keybindings, Lisp APIs, wire protocols, or host/OS tools:

1. Check drift in the sibling [`cl-LILAC/generix-handbook`](https://github.com/cl-LILAC/generix-handbook) checkout (`make drift`, `make drift-os`, `make drift-repo REPO=<repo>`, or `bin/lilac-handbook which ...`).
2. Update, add, refactor, or remove the affected chapters under `generix-handbook/pages/` (plus `covers`, typed refs, `command-lines.sexp`, and `INVESTIGATIONS.md` when applicable) following `generix-handbook/CONTRIBUTING.md`.
3. Verify with `make test lint` and `make check` (plus the relevant volume/integration tests). Only advance a chapter's `verified` commit after running its checks against that revision.

Use `make drift-repo REPO=lilac-init` in `../generix-handbook` to catch affected chapters under `pages/system/`.

## Post-Merge Packaging & Releases

- Changes affecting PID 1 behavior, supervisor control protocol, initrd, or host binaries shipped with LILAC OS must be coordinated with `../lilac-os` (and its QEMU boot/host rehearsals).
- When a merged change affects shipped host/OS packages, automatically prepare and preflight the next Herbarium host/generation release via `../lilac-os/scripts/lilac-release` (`init`, `build`, `audit`, `verify-workers`, VM rehearsal, `fixture`, `preflight`), then **ask the operator for explicit confirmation before publishing**.
