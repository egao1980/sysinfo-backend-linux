(defsystem "sysinfo-backend-linux"
  :version "0.1.1"
  :description "Linux backend for sysinfo-protocol (procfs, sysfs, statvfs)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; libc only: already in the process, nothing to load or ship.
  :depends-on ((:version "sysinfo-protocol" "0.1.2") "cffi" "babel")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend")
               (:file "ffi" :if-feature :linux)
               (:file "procfs" :if-feature :linux)
               (:file "cpu" :if-feature :linux)
               (:file "memory" :if-feature :linux)
               (:file "disk" :if-feature :linux)
               (:file "net" :if-feature :linux)
               (:file "process" :if-feature :linux)
               (:file "register"))
  :in-order-to ((test-op (test-op "sysinfo-backend-linux/tests"))))

(defsystem "sysinfo-backend-linux/tests"
  :depends-on ("sysinfo-backend-linux" "sysinfo-protocol/suite" "sysinfo-protocol/parity"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "suite-test")
               (:file "parity-test")
               (:file "backend-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
