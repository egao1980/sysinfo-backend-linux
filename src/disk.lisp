(in-package #:sysinfo-backend-linux)

;;; psutil _pslinux.disk_partitions: /proc/self/mounts (or /etc/mtab),
;;; filtered by the non-"nodev" types of /proc/filesystems (plus zfs).

(defun %unescape-mount-field (s)
  "getmntent decodes \\040 (space), \\011, \\012, \\134."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length s))
          do (if (and (char= (char s i) #\\) (<= (+ i 4) (length s))
                      (every (lambda (c) (digit-char-p c 8)) (subseq s (1+ i) (+ i 4))))
                 (progn (write-char (code-char (parse-integer s :start (1+ i) :end (+ i 4)
                                                                :radix 8))
                                    out)
                        (incf i 4))
                 (progn (write-char (char s i) out) (incf i))))))

(defun %physical-fstypes ()
  (loop for line in (read-file-lines (proc-path "filesystems"))
        for fields = (split-whitespace line)
        if (and (= 1 (length fields))) collect (first fields)
        else if (and (string= "nodev" (first fields)) (equal "zfs" (second fields)))
               collect "zfs"))

(defun %mounts-path ()
  (if (and (string= *procfs-path* "/proc") (probe-file "/etc/mtab"))
      "/etc/mtab"
      (proc-path "self" "mounts")))

(defmethod si:backend-disk-partitions ((b linux-sysinfo-backend) all)
  (let ((types (unless all (%physical-fstypes))))
    (loop for line in (read-file-lines (%mounts-path))
          for fields = (split-whitespace line)
          when (>= (length fields) 4)
            nconc (destructuring-bind (device mountpoint fstype opts &rest rest) fields
                    (declare (ignore rest))
                    (let ((device (%unescape-mount-field device)))
                      (when (string= device "none") (setf device ""))
                      (when (or all
                                (and (plusp (length device))
                                     (member fstype types :test #'string=)))
                        (list (si:make-disk-partition
                               :device device
                               :mountpoint (%unescape-mount-field mountpoint)
                               :fstype fstype
                               :options (split-sequence #\, opts)))))))))

(defmethod si:backend-disk-usage ((b linux-sysinfo-backend) path)
  ;; struct statvfs (64-bit): f_bsize 0, f_frsize 8, f_blocks 16, f_bfree 24,
  ;; f_bavail 32 (glibc and musl).
  (cffi:with-foreign-pointer (buf 128)
    (unless (zerop (%statvfs path buf))
      (os-error (format nil "statvfs ~a" path)))
    (let* ((frsize (cffi:mem-ref buf :unsigned-long 8))
           (total (* frsize (cffi:mem-ref buf :uint64 16)))
           (used (- total (* frsize (cffi:mem-ref buf :uint64 24))))
           (free (* frsize (cffi:mem-ref buf :uint64 32))))
      (si:make-disk-usage :total total :used used :free free
                          :percent (si:usage-percent used (+ used free))))))
