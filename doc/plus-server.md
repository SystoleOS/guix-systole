# PlusServer service

`plus-server-service-type`, in `(systole services plus-server-service)`,
runs [PlusServer](https://plustoolkit.github.io/) from PlusToolkit as
Shepherd services.  Each instance reads one device-set configuration,
acquires from its devices (ultrasound scanners, trackers, frame
grabbers) and broadcasts the data over OpenIGTLink, for example to 3D
Slicer's OpenIGTLinkIF module.

## Configuration

The service takes a list of `plus-server-configuration` records, one per
device set:

```scheme
(use-modules (systole services plus-server-service))

(service plus-server-service-type
         (list (plus-server-configuration
                (name "us")
                (device-set (local-file "PlusDeviceSet_Server_MyScanner.xml")))))
```

| Field | Default | Meaning |
|---|---|---|
| `name` | `"default"` | Names the service, `plus-server-NAME`, and its directory |
| `device-set` | (required) | Device-set XML: a file-like object or a file name |
| `package` | `pluslib` | Package providing `bin/PlusServer` |
| `image-directory` | pluslibdata `TestImages` | Where relative `SequenceFile` names are looked up |
| `model-directory` | pluslibdata `CADModels` | Where CAD models are looked up |
| `log-level` | `3` | 1 errors, 2 warnings, 3 info, 4 debug, 5 trace |
| `auto-start?` | `#t` | Start at boot |

`pluslib` holds a part that may be used on non-commercial terms only, so
it is never offered prebuilt: Guix builds it on the machine that installs
or deploys the service.

The OpenIGTLink port is part of the device set
(`<PlusOpenIGTLinkServer ListeningPort="18944">`); give each instance its
own.

The pluslibdata package ships ready-made device sets under
`share/PlusLib-2.9/ConfigFiles/`, both for real devices and simulated
ones; `PlusDeviceSet_Server_Sim_NwirePhantom.xml`, for instance, replays
a recorded tracked ultrasound sequence and needs no hardware.

## Running

- Each instance runs as the `plus` system user, a member of `video`
  (frame grabbers) and `dialout` (serial trackers).  Devices needing
  other access, such as USB devices without a udev rule granting it to
  these groups, need that rule added to the system.
- Its state lives in `/var/lib/plus-server/NAME/`: `config/PlusToolkit/`
  holds the `PlusConfig.xml` PlusServer reads (installed afresh at each
  activation from the configuration above) and `output/` its recordings
  and logs.  The service log is `/var/log/plus-server-NAME.log`.
- PlusServer listens on every network interface, and OpenIGTLink has no
  authentication: any client that reaches the port receives the data and
  can send commands (start and stop recording, volume reconstruction,
  and so on).  Outside an isolated network, allow the port only from the
  hosts that need it, with a firewall such as `nftables-service-type`.
- `herd configuration plus-server-NAME` prints the device set the
  instance runs, or last ran.
- `herd stop plus-server-NAME` sends SIGINT, which PlusServer handles by
  stopping its devices and closing client connections; it is killed if
  it has not exited after 10 seconds.

## Trying it without hardware

The simulated device sets in pluslibdata make a complete pipeline to
check a system, or a Slicer setup, against before any scanner is
connected.  Add an instance replaying the N-wire phantom sequence:

```scheme
(use-modules (systole packages plustoolkit)
             (systole services plus-server-service))

(service plus-server-service-type
         (list (plus-server-configuration
                (name "sim")
                (device-set
                 (file-append pluslibdata
                              "/share/PlusLib-2.9/ConfigFiles/"
                              "PlusDeviceSet_Server_Sim_NwirePhantom.xml")))))
```

After `guix system reconfigure`, check that it runs:

```sh
herd status plus-server-sim
grep 'Server(s) are running' /var/log/plus-server-sim.log
```

It broadcasts on port 18944.  In Slicer, add a client connector to
`localhost`, port 18944, in the OpenIGTLinkIF module and activate it:
the replayed ultrasound image arrives as the volume `Image_Reference`
and the tracking as the transforms `ProbeToTracker`,
`ReferenceToTracker` and `ProbeToReference`.  The sequence repeats
endlessly.

To try another simulation, switch device sets as described below.
`herd configuration plus-server-sim` shows the configured file; its
directory holds the others, for example
`PlusDeviceSet_Server_Sim_3d.xml`, which replays a 3D ultrasound
sequence:

```sh
herd restart plus-server-sim /gnu/store/…-pluslibdata-…/share/PlusLib-2.9/ConfigFiles/PlusDeviceSet_Server_Sim_3d.xml
```

## Switching device sets

To make a change permanent, change `device-set`, run
`guix system reconfigure`, then `herd restart plus-server-NAME`;
reconfiguring does not restart running services.

At the bench, to try another device set without rebuilding the system,
pass its absolute file name to `start` or `restart`:

```sh
herd restart plus-server-us /home/me/PlusDeviceSet_Server_Phantom.xml
herd configuration plus-server-us   # shows it, and the configured one
herd restart plus-server-us         # back to the configured device set
```

The file must be readable by the `plus` user, and relative file names
in it are resolved against the configured image and model directories.
The switch lasts until the service is next started without an argument,
which includes every reboot.

## Testing

`./scripts/run-vm-tests.sh plus-server` boots a VM running the simulated
N-wire phantom device set and checks that the service starts, accepts
an OpenIGTLink client and sends it messages, switches to another device
set and back, and shuts down cleanly.
