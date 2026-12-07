(in-package #:sysinfo-backend-linux/tests)

;;; psutil on the same machine (uv run --with psutil). Skipped without uv.

(deftest linux-psutil-parity
  (cond ((not (linux-p)) (skip "Linux only"))
        ((not (parity:psutil-available-p))
         ;; CI installs uv (test.yml): a skip there would hide a broken setup.
         (if (uiop:getenv "CI")
             (fail "uv / psutil not available in CI")
             (skip "uv / psutil not available")))
        (t (multiple-value-bind (failures passed skipped)
               (parity:run-psutil-parity :backend (backend))
             (ok (null failures) (report failures))
             (ok (null skipped) (format nil "skipped ~s" skipped))
             (ok (>= (length passed) 14) (format nil "passed ~s" passed))))))
