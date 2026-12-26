# lilac-init (`cl-init`)

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) stack alongside [lilac-os](https://github.com/cl-LILAC/lilac-os) and [generix](https://github.com/cl-LILAC/generix).

A minimal, unkillable Common Lisp (SBCL on `x86_64` / `aarch64`) **PID 1 and service supervisor** for Linux—the foundational init layer of LILAC OS. The ASDF system and compiled executable retain the concise name `cl-init`.

## Architectural Role

`lilac-init` sits directly above the Linux kernel and strictly **below** the desktop ([generix](https://github.com/cl-LILAC/generix)) and OS userspace layer ([lilac-os](https://github.com/cl-LILAC/lilac-os)):

```text
                    lilac-os
    (CLOS os-protocol & host daemons, signed generation/world tooling,
     Arch/mkosi image profiles, UEFI bootloader)
                 /              \
                v                v
          lilac-init          generix
        (Lean PID 1          (Desktop, Presentations,
         supervisor +         Super-Workbench, apps +
         control sock)        OS-object hooks)
```

### Hard Design Constraints
- **Zero UI / zero GPU FFI:** If PID 1 exits or faults on Linux, the kernel panics (`Attempted to kill init!`). `wlroots`, Mesa, FreeType, and desktop sessions **never** run inside `cl-init`.
- **Lean, inspectable, self-contained:** Depends only on SBCL (`sb-posix`, `sb-bsd-sockets`) plus two small C11 helpers (`c/lilac_spawn.c` and `c/lilac_switch_root.c`); builds into a low-RAM standalone executable (`SBCL_HEAP_MB=64`) with zero-allocation idle reaping/polling.
- **Standalone testable:** Service graphs, bounded structured log rings, condition/restart supervision, and the control protocol all run unprivileged (`make test`, `--dry-run`, `--serve`, `--ctl`) without booting a VM.

## Relationship to the 4 Pillars

`lilac-init` is the bedrock for the four LILAC OS objectives (documented in [lilac-os `docs/objectives-and-architecture.md`](https://github.com/cl-LILAC/lilac-os/blob/main/docs/objectives-and-architecture.md)):

1. **Unified Live Object Graph All the Way Down** — Services, cgroups, hotplug events, and structured logs exist as live CLOS objects exposed over `/run/cl-init/control.sock`, raising structured Conditions and Restarts on fault.
2. **Persistent, Rollbackable World** — Supervises versioned desktop/system generations and automatically rolls back to the last-known-good generation on boot or compositor crash loops.
3. **Radical Simplicity & Total Inspectability** — A small, readable Common Lisp init and supervisor that you can inspect live from Generix's Document Examiner.
4. **Clean Host / Foreign-App Boundary** — Provides `cgroup2` and process isolation primitives via `lilac-spawn` so `lilac-os` can manage services and contained guests cleanly.

## Implemented Capabilities

- **PID 1 & Initrd Boot (`lisp/linux.lisp`, `lisp/initrd.lisp`, `c/lilac_switch_root.c`):** Mounts early virtual filesystems (`proc`, `sysfs`, `devtmpfs`, `devpts`, `tmpfs`, `cgroup2`, `efivarfs`), sets up `/dev/fd` symlinks, supports `--initrd` generation root selection (including opt-in GPT swap activation) and `switch_root`, handles `SIGCHLD` orphan reaping, `lilac.log_dev` console routing, and clean shutdown/reboot.
- **Service Supervision & Cgroup2 Isolation (`lisp/service.lisp`, `lisp/manifest.lisp`, `lisp/supervisor.lisp`, `c/lilac_spawn.c`):** Declarative S-expression service manifests, topological dependency startup, `lilac-spawn` process launching into delegated `cgroup2` slices (never `fork()`ing SBCL), restart policies, and `service-fault` conditions with interactive restarts.
- **Control Socket & Peer Auth (`lisp/socket.lisp`, `lisp/protocol.lisp`):** S-expression RPC and event stream over `/run/cl-init/control.sock` with `SO_PEERCRED` caller identification and mutation authorization gating.
- **Hotplug, Generations & Sleep/Resume (`lisp/uevent.lisp`, `lisp/generations.lisp`, `lisp/resume.lisp`, `lisp/log.lisp`):** Kernel `NETLINK_KOBJECT_UEVENT` listener, bounded structured `log-record` ring buffer, trial-generation grace watchdog with automatic rollback, and safe sleep/resume validation coordinated with `lilac-hostd`.

## Documentation

- [docs/architecture.md](docs/architecture.md) — PID 1 responsibilities, blast-radius isolation, service lifecycle, and generation rollback contract.
- [docs/control-protocol.md](docs/control-protocol.md) — S-expression RPC and event stream protocol over `/run/cl-init/control.sock`.

## Building & Testing

```bash
make all               # Build build/lilac-spawn, build/lilac-switch-root, and standalone build/cl-init
make test              # Build C helpers and run Lisp unit tests (service graph, log ring, protocol, supervision)
make test-spawn        # Run C helper tests for lilac-spawn
make test-switch-root  # Run C helper tests for lilac-switch-root
make build-image       # Pre-compile FASLs and dump 64 MiB standalone SBCL core to build/cl-init
```

When run unprivileged (PID ≠ 1), `build/cl-init` exposes dry-run, local server, and control client modes:

```bash
./build/cl-init --dry-run
./build/cl-init --serve --socket /tmp/cl-init.sock --manifest-dir /path/to/manifests
./build/cl-init --ctl /tmp/cl-init.sock list
```

## Next Focus

- Continued hardening of initrd/real-hardware boot paths (x86-64 and ARM64) and encrypted/Btrfs root handoff.
- Expanding structured event streaming and low-overhead telemetry to `lilac-logd` and `lilac-hostd`.
