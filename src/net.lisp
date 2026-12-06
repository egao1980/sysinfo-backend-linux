(in-package #:sysinfo-backend-linux)

(defmethod si:backend-net-io-counters ((b linux-sysinfo-backend))
  ;; /proc/net/dev: two header lines, then "name: 16 counters".
  (loop for line in (nthcdr 2 (read-file-lines (proc-path "net" "dev")))
        for colon = (position #\: line :from-end t)
        when colon
          collect (let ((v (mapcar #'parse-integer (split-whitespace (subseq line (1+ colon))))))
                    (flet ((f (i) (nth i v)))
                      (si:make-net-io-counters
                       :name (string-trim '(#\Space #\Tab) (subseq line 0 colon))
                       :bytes-recv (f 0) :packets-recv (f 1) :errin (f 2) :dropin (f 3)
                       :bytes-sent (f 8) :packets-sent (f 9) :errout (f 10) :dropout (f 11))))))
