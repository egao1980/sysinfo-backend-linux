(defpackage #:sysinfo-backend-linux
  (:use #:cl)
  (:local-nicknames (#:si #:sysinfo-protocol))
  (:export #:linux-sysinfo-backend
           #:make-linux-sysinfo-backend
           #:use-linux-sysinfo-backend
           #:*procfs-path*))

(in-package #:sysinfo-backend-linux)
