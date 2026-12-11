# lilac-init (`cl-init`)

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) project alongside [lilac-os](https://github.com/cl-LILAC/lilac-os) and [generix](https://github.com/cl-LILAC/generix).

A minimal, unkillable Common Lisp (SBCL on amd64) **PID 1 and system supervisor** for Linux—the foundational init layer of LILAC.

## Architectural Role

`cl-init` sits directly above the Linux kernel and strictly **below** the desktop (`lisp-de`) and OS userspace wrappers (`cl-lblm`):

```text
                cl-lblm
    (Lisp userspace wrappers, OS-protocol adapters,
     persistent-world tooling, Arch/mkosi image builder)
               /       \
              v         v
          cl-init      lisp-de
       (Lean PID 1    (Desktop, Presentations,
        supervisor +   apps + generic OS-object
        control sock)  presentation hooks)
```

### Hard Design Constraints
- **Zero UI / zero GPU FFI:** If PID 1 crashes in Linux, the kernel panics (`Attempted to kill init!`). `wlroots`, Mesa, FreeType, and user desktop sessions **never** run inside `cl-init`.
- **Lean, inspectable, self-contained:** Minimal dependencies; boots fast and degrades gracefully to a minimal recovery listener if `lisp-de` fails.
- **Standalone testable:** Every subsystem (service graph, structured log ring, condition/restart supervision, control socket protocol) can be tested in normal unprivileged SBCL or inside a 2-second QEMU boot without `lisp-de`.

## Relationship to the 4 Pillars

`cl-init` is the bedrock for the four Linux-Based Lisp Machine objectives (documented in full in `../cl-lblm/docs/objectives-and-architecture.md`):
1. **Unified Live Object Graph All the Way Down** — Services, cgroups, hotplug events, and structured logs exist as live CLOS objects exposed over `/run/cl-init/control.sock`, raising structured Conditions/Restarts on fault.
2. **Persistent, Rollbackable World** — Supervises versioned desktop/system Lisp core generations and automatically rolls back to the last-known-good generation on boot or compositor crash loops.
3. **Radical Simplicity & Total Inspectability** — A small, readable Common Lisp init & supervisor that you can inspect live from the desktop's Document Examiner.
4. **Clean Host / Foreign-App Boundary** — Provides cgroup v2 & namespace containment primitives so `cl-lblm` can manage foreign Linux apps (browsers, etc.) safely.

## Documents

- [docs/architecture.md](docs/architecture.md) — PID 1 responsibilities, blast-radius isolation, service lifecycle, and generation rollback contract.
- [docs/control-protocol.md](docs/control-protocol.md) — Draft s-expression RPC & event stream protocol over `/run/cl-init/control.sock`.

## Building & Testing

```bash
make test         # Run unit tests (service graph, log ring, conditions/restarts, control protocol)
make build-image  # Dump standalone SBCL executable core to build/cl-init
```

## Roadmap

- [x] **Milestone 0 (Scaffold):** ASDF system, CLOS `service` registry & dependency graph, bounded structured `log-record` ring, `service-fault` condition/restarts, pure-Lisp control protocol dispatcher, unit tests.
- [ ] **Milestone 1 (QEMU PID 1 Bring-Up):** Linux syscalls (`mount`, `waitpid` zombie reaping, `SIGCHLD`/`SIGTERM`, `reboot`), `/run/cl-init/control.sock` Unix domain socket server, and first boot as `init=/usr/local/bin/cl-init` in QEMU.
- [ ] **Milestone 2 (Supervision & Hotplug):** Real process spawning into `cgroup2`, stdout/stderr capture into structured logs, netlink `uevent` listener, and DRM/seat handoff to `lisp-de`.
- [ ] **Milestone 3 (Generations & Recovery):** Core-generation health watchdog (automatic rollback if `lisp-de` fails to stay healthy) and emergency TTY recovery listener.
