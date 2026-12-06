(in-package #:sysinfo-backend-linux/tests)

;;; Pure parsing. The helpers live in Linux-only files, so Linux only.

(deftest-linux mount-field-escapes
  (ok (equal "/mnt/my disk" (sysinfo-backend-linux::%unescape-mount-field "/mnt/my\\040disk")))
  (ok (equal "a\\b" (sysinfo-backend-linux::%unescape-mount-field "a\\134b")))
  (ok (equal "plain" (sysinfo-backend-linux::%unescape-mount-field "plain"))))

(defun octets (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(deftest-linux cmdline-parsing
  (let ((nul (string (code-char 0))))
    (ok (equal '("ls" "-l") (sysinfo-backend-linux::%cmdline-list
                             (octets (concatenate 'string "ls" nul "-l" nul)))))
    (ok (equal '("nginx:" "worker" "process")
               (sysinfo-backend-linux::%cmdline-list (octets "nginx: worker process")))
        "rewritten argv without NULs splits on spaces")
    (ok (null (sysinfo-backend-linux::%cmdline-list (octets ""))) "kernel thread")))

(deftest-linux stat-parsing
  (multiple-value-bind (comm fields)
      (sysinfo-backend-linux::%parse-stat (octets "42 (a (b) c) S 1 42 42 0 -1"))
    (ok (equal "a (b) c" comm))
    (ok (equal '("S" "1" "42" "42" "0" "-1") fields))))

;;; Live.

(deftest-linux process-errors
  (let ((b (backend)))
    (ok (signals (si:backend-process-info b 99999999) 'si:no-such-process))
    (ok (signals (si:backend-process-cmdline b 99999999) 'si:no-such-process))
    (ok (signals (si:backend-disk-usage b "/no/such/dir-4b1f") 'si:sysinfo-error))))
