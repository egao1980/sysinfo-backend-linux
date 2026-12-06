# sysinfo-backend-linux

Linux backend for [sysinfo-protocol](https://github.com/egao1980/sysinfo-protocol):
CPU, memory, disks, network and processes through procfs, sysfs and statvfs.
Uses libc only, so there is nothing native to install.

```lisp
(asdf:load-system "sysinfo-backend-linux")   ; on Linux sets *sysinfo-backend*
(sysinfo-protocol:virtual-memory)
(sysinfo-protocol:process-info nil)
```

- Loads on every OS; supports nothing off Linux.
- `sysinfo-backend-linux:*procfs-path*` points the backend at another procfs mount.
- Tests run the protocol suite and compare with psutil on the same machine (`uv run --with psutil`; skipped without uv).

Alpha quality. MIT.
