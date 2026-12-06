(defpackage #:sysinfo-backend-linux/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:si #:sysinfo-protocol)
                    (#:suite #:sysinfo-protocol/suite)
                    (#:parity #:sysinfo-protocol/parity)))

(in-package #:sysinfo-backend-linux/tests)

(defun linux-p () (member :linux *features*))

(defun backend () (sysinfo-backend-linux:make-linux-sysinfo-backend))

(defun report (failures)
  (format nil "~{~s~^~%~}" failures))

(defmacro deftest-linux (name &body body)
  `(deftest ,name
     (if (not (linux-p)) (skip "Linux only") (progn ,@body))))
