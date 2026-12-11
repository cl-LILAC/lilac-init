# cl-init Architecture

## 1. Why a Dedicated PID 1 Image (Never Combine with `lisp-de`)

On Linux, if PID 1 exits or dies from a signal (such as `SIGSEGV`), the kernel immediately panics. Desktop compositors necessarily link against large C stacks (`wlroots`, Mesa/Vulkan drivers, FreeType, libinput). Isolating PID 1 into its own minimal SBCL image guarantees:

1. **Compositor faults are survivable:** A GPU driver crash or compositor bug kills `lisp-de`, not the kernel. `cl-init` captures the exit status and logs, notifies the operator, and restarts `lisp-de` or falls back to a known-good core generation.
2. **Low memory overhead:** When both `cl-init` and `lisp-de` share a base SBCL build/read-only core spaces, Linux shares clean mapped pages across processes.
3. **Tiny trusted computing base:** PID 1 depends only on SBCL + glibc/Linux kernel syscalls (and a thin syscall FFI module when needed).

## 2. Core PID 1 Responsibilities

When invoked with `PID == 1`:

1. **Early Filesystems:** Mount `proc` (`/proc`), `sysfs` (`/sys`), `devtmpfs` (`/dev`), `tmpfs` (`/run`), `devpts` (`/dev/pts`), `tmpfs` (`/dev/shm`), and `cgroup2` (`/sys/fs/cgroup`).
2. **Basic Host Environment:** Set hostname, bring up `lo` loopback, configure `/dev/console` / recovery VT, and initialize the bounded structured log ring.
3. **Zombie Reaping & Signals:** Handle `SIGCHLD` via non-blocking `waitpid(-1, WNOHANG)` so orphaned grandchildren never accumulate; handle `SIGINT` (Ctrl-Alt-Del), `SIGTERM`, `SIGUSR1`/`SIGUSR2` for controlled halt/reboot.
4. **Control Socket:** Bind `/run/cl-init/control.sock` (mode `0660`, appropriate group/seat permissions) serving the s-expression control protocol ([docs/control-protocol.md](control-protocol.md)).
5. **Service Supervision:** Topologically start registered CLOS `service` instances, each placed in its own `cgroup2` slice for clean teardown and resource inspection.
6. **Hotplug & Events:** Read kernel `NETLINK_KOBJECT_UEVENT` messages and publish structured device events to subscribers (`cl-lblm` / `lisp-de`).
7. **Desktop Session Watchdog:** Supervise `lisp-de` (or the active desktop generation). Track startup stability; if a newly promoted Lisp core generation crashes repeatedly within a grace window, mark it unhealthy and boot the previous known-good generation.
8. **Clean Shutdown / Reboot:** Send `SIGTERM` to service cgroups, wait boundedly, `SIGKILL` stragglers, `sync()`, unmount writable mounts read-only, and call `reboot(2)`.

## 3. CLOS Service & Condition Model

Instead of static INI unit files and unstructured text logs:

- Every service is a live CLOS instance (`cl-init:service`) with slots for `:name`, `:command`, `:dependencies`, `:state` (`:stopped`, `:starting`, `:running`, `:degraded`, `:failed`), `:pid`, `:cgroup-path`, `:restart-policy`, and `:last-fault`.
- Service failures raise structured `service-fault` conditions with named restarts (`retry-service`, `mark-failed`, `disable-service`).
- Over `control.sock`, an interactive client (`lisp-de`'s Object/Fault Inspector via `cl-lblm`) can inspect the live fault object and invoke a restart directly—turning system administration into interactive Lisp debugging.
- All supervisor events are recorded as structured `log-record` CLOS objects in a bounded ring buffer (zero unbounded memory growth inside PID 1) and optionally streamed out to persistent storage by a non-PID-1 logger service.

## 4. Dry-Run & Unprivileged Testing

`cl-init` detects whether it is actually PID 1. In normal development (`make test` or `--dry-run`), all service-graph, log-ring, condition/restart, and control-protocol logic executes in-process without touching real mounts or syscalls.
