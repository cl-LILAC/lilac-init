# Architecture & Design Review Notes (Before Slice 2)

Captured after completing **Slice 1** (real child process supervision, non-blocking Unix domain socket control server/client, crash-loop backoff & pending interactive fault restarts, async event subscriptions, 25/25 passing tests, and 39 MB standalone SBCL executable core).

These four design decisions should be settled or consciously chosen as we begin **Slice 2** (real Linux PID 1 syscalls + first Arch `mkosi` QEMU serial boot).

---

## 1. Single-Threaded Event Loop → `poll(2)` / `epoll` Idle

- **Current state (Slice 1):** `run-supervisor` in `lisp/supervisor.lisp` runs a single-threaded non-blocking loop with a 20ms sleep tick. Keeping PID 1 single-threaded eliminates lock-ordering deadlocks and makes `supervisor-step` deterministic and directly unit-testable.
- **Target for Slice 2/3:** Replace `(sleep 0.02)` with `poll(2)` / `epoll` over:
  - the control Unix socket listening fd and active client fds,
  - `signalfd` (`SIGCHLD`, `SIGTERM`, `SIGINT`, `SIGUSR1`/`SIGUSR2`),
  - netlink `NETLINK_KOBJECT_UEVENT` fd,
  - active child stdout/stderr pipes,
  - timeout computed from the nearest scheduled `:backoff` restart timestamp.
- **Payoff:** Identical single-threaded simplicity with **0 idle CPU wakeups/sec**.

---

## 2. SBCL `sb-ext:run-program` vs. PID 1 Orphan Reaping

- **Subtlety:** Slice 1 spawns supervised services with `sb-ext:run-program` (`:wait nil`), whose built-in SBCL `SIGCHLD` handler reaps its own managed PIDs in `sb-impl::*active-processes*`. As real PID 1, `cl-init` must *also* reap orphaned grandchildren reparented to PID 1. Calling `waitpid(-1, WNOHANG)` naively alongside `sb-ext:run-program` can steal exit statuses out from under SBCL's internal process table.
- **Options for Slice 2:**
  - **Option A (Quickest for first QEMU spike):** Keep `sb-ext:run-program` for supervised services and use `waitid(P_ALL, 0, &siginfo, WEXITED | WNOHANG | WNOWAIT)` to peek at exited PIDs without consuming any owned by active services—only calling `waitpid(pid, WNOHANG)` on true orphans.
  - **Option B (Cleaner long-term PID 1):** Swap `%spawn-service-now` to direct `posix_spawn` (or a tiny `sb-alien` / C spawn helper) so `cl-init` owns a **single authoritative `waitpid(-1, WNOHANG)` reaper** and can also configure `setsid` / process groups / `cgroup2` membership cleanly before `exec`.

---

## 3. Atomic Service Teardown via `cgroup2` (`cgroup.kill`)

- **Current state (Slice 1):** `stop-service` sends `SIGTERM` (then `SIGKILL`) to the direct child PID only. If a service spawns grandchild processes (e.g., a shell wrapper without `exec`), grandchildren can outlive the direct child.
- **Target for Slice 2:** Place each supervised service into `/sys/fs/cgroup/cl-init/<service-name>/`. On modern Arch kernels, atomic teardown of an entire service tree is a single write of `"1"` to `cgroup.kill` after the `SIGTERM` grace period—guaranteeing zero leaked grandchildren.
- **Bonus:** Per-service memory/CPU telemetry becomes a trivial `/sys/fs/cgroup/cl-init/<name>/*.stat` read exposed straight through `control.sock` into `lisp-de` Presentations.

---

## 4. Control Socket vs. Live Code Eval Inside PID 1

- **Current state (Slice 1):** `/run/cl-init/control.sock` strictly accepts pure-data s-expression protocol messages (`*read-eval* nil`, 64 KiB line cap, `:nosignal t` so disconnected clients can never raise `SIGPIPE` against PID 1).
- **Design stance:** Keep `control.sock` strictly data/protocol-only to preserve PID 1's blast-radius isolation and keep the wire protocol language-agnostic.
- **Live Lisp-machine hackability:** Expose any live Lisp eval / Swank / Slynk live-redefinition channel inside PID 1 as a **separate, explicitly gated admin endpoint** (e.g., opt-in / root-only socket or debug toggle) rather than conflating arbitrary `eval` with the general OS control bus.
