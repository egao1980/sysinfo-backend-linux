(in-package #:sysinfo-backend-linux)

;;; Loading on Linux makes this the default backend unless one is set.
#+linux
(unless si:*sysinfo-backend*
  (use-linux-sysinfo-backend))
