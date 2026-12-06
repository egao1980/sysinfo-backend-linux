(in-package #:sysinfo-backend-linux/tests)

;;; sysinfo-protocol/suite: every check passes on this machine.

(deftest-linux linux-suite
  (multiple-value-bind (failures passed skipped) (suite:run-sysinfo-suite :backend (backend))
    (ok (null failures) (report failures))
    (ok (>= (length passed) 13) (format nil "passed ~s" passed))
    ;; cpu-frequency: absent in many VMs and containers.
    (ok (subsetp skipped '(suite::cpu-frequency)) (format nil "skipped ~s" skipped))))

(deftest-linux linux-default-backend
  (ok (typep si:*sysinfo-backend* 'sysinfo-backend-linux:linux-sysinfo-backend)
      "loading sets *sysinfo-backend*"))
