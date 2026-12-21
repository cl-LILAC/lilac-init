# cl-init Control Protocol (Draft v0)

`cl-init` exposes a live, self-describing s-expression control protocol over a Unix domain socket:

- **Default path:** `/run/cl-init/control.sock`
- **Framing (v0):** One canonical s-expression per newline-delimited message (UTF-8), using standard Common Lisp reader syntax with `*read-eval*` strictly `NIL`. (Length-prefixed framing can be negotiated later if binary payloads are ever needed.)
- **Design rule:** Pure data + opaque object handles + structured condition/restart descriptors. `cl-init` knows nothing about UI widgets or `lisp-de`.

## Request Envelope

```lisp
(:id 1
 :op :list-services
 :args nil)
```

## Response Envelope

Success:
```lisp
(:id 1
 :ok t
 :result ((:name :dbus-broker :state :running :pid 412 :dependencies nil)
          (:name :lisp-de     :state :running :pid 508 :dependencies (:dbus-broker))))
```

Error / Condition:
```lisp
(:id 2
 :ok nil
 :error (:type :service-not-found
         :message "No service named :NO-SUCH-SERVICE"
         :restarts nil))
```

## Core Operations (v0)

| Op | Args | Purpose |
| :--- | :--- | :--- |
| `:ping` | `nil` | Liveness check + protocol version + PID/uptime. |
| `:list-services` | `nil` | Return summary plists for all registered services. |
| `:inspect-object` | `(:kind :service \| :fault :name <sym\|id>)` | Return full structured slot snapshot of an OS object or pending fault. |
| `:start-service` | `(:name <sym>)` | Start a service (and its dependencies). |
| `:stop-service` | `(:name <sym>)` | Gracefully stop a service and its cgroup. |
| `:restart-service` | `(:name <sym>)` | Restart a service cleanly. |
| `:notify-ready` | `(:name <sym>)` | Mark a `:control-ack` (or `:starting`) service as ready (`:running`). |
| `:list-faults` | `nil` | Return all pending interactive `service-fault` records awaiting operator restarts. |
| `:recent-logs` | `(:limit 50 :subsystem nil)` | Return recent structured `log-record` snapshots. |
| `:invoke-restart` | `(:fault-id <int> :restart <sym>)` | Resolve a pending interactive `service-fault` condition (`:retry-service`, `:disable-service`, `:mark-failed`). |
| `:subscribe-events` | `(:topics (:service :uevent :log :generation))` | Stream async event envelopes on this connection. |
| `:list-generations` | `(:slot <sym\|nil>)` | List known per-slot generations (`:slot`, `:id`, `:command`, `:description`, `:status`, `:active-p`, `:known-good-p`, `:trial-p`, `:unhealthy-p`, `:created-at`, `:metadata`). |
| `:activate-generation` | `(:slot <sym> :id <str> :trial <bool> :grace-seconds <num\|nil> :max-trial-failures <int\|nil>)` | Activate target generation for `:slot` (as a trial by default) and restart any bound service. |
| `:rollback-generation` | `(:slot <sym> :id <str\|nil>)` | Roll `:slot` back to `:known-good` (or explicit `:id`) and restart any bound service. |
| `:confirm-generation-healthy` | `(:slot <sym>)` | Immediately promote `:slot`'s active/trial generation to `:known-good`. |
| `:system-power` | `(:action :reboot \| :poweroff \| :halt \| :stop)` | Request shutdown. Suspend and hibernate belong to lilac-hostd and return `:invalid-power-action` here. |

## Async Event Envelope (Subscribed Clients)

```lisp
(:event :service-state-changed
 :topic :service
 :timestamp 3981234567
 :data (:name :lisp-de :from :starting :to :running :pid 508))
```

Topics and events emitted:
- `:service` — `:service-state-changed`, `:service-ready`, `:service-fault`, `:service-fault-pending`
- `:log` — `:log-entry` (live structured `log-record` stream for external loggers like `lilac-logd`)
- `:uevent` — `:kernel-uevent` (parsed `NETLINK_KOBJECT_UEVENT` hotplug frames)
- `:generation` — `:generation-activated`, `:generation-promoted`, `:generation-rolled-back`

## Early restore

An optional kernel argument, `lilac.resume=PARTUUID=<GUID>`, selects one
dedicated Linux swap partition on the same fixed GPT disk as root. Use
a trusted disk and boot chain. Swap can contain sensitive data and the
kernel may restore its contents as executable state. Keep other boot
entries and operating systems off these filesystems while hibernated.

The initrd checks the header and zero offset before the first root mount,
including Btrfs generation selection. A failed restore enters recovery.
A clean swap header permits activation and a per-boot `/run/lilac-resume`
handoff to hostd. Omit the argument for ordinary boots. Do not mix it with
kernel resume options. To abandon an image, invalidate it offline before
booting without the argument. The root init and control socket never
attempt restoration. Rebuild the initrd when updating this code.
