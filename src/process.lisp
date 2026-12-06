(in-package #:sysinfo-backend-linux)

;;; psutil _pslinux.Process: /proc/<pid>/stat, statm, status, exe, cmdline.

(defparameter +status-keywords+
  '((#\R . :running) (#\S . :sleeping) (#\D . :disk-sleep) (#\T . :stopped)
    (#\t . :tracing-stop) (#\Z . :zombie) (#\X . :dead) (#\x . :dead)
    (#\K . :wake-kill) (#\W . :waking) (#\I . :idle) (#\P . :parked))
  "/proc/<pid>/stat state letter → keyword (psutil PROC_STATUSES).")

(defmethod si:backend-current-pid ((b linux-sysinfo-backend))
  (%getpid))

(defun %pid-alive-p (pid)
  (or (zerop pid)
      (zerop (%kill pid 0))
      (= (errno) +eperm+)))

(defmethod si:backend-pid-exists-p ((b linux-sysinfo-backend) pid)
  (and (<= pid #x7fffffff) (%pid-alive-p pid)))

(defmethod si:backend-pids ((b linux-sysinfo-backend))
  (sort (loop for name in (list-directory *procfs-path*)
              when (and (plusp (length name)) (every #'digit-char-p name))
                collect (parse-integer name))
        #'<))

(defun %lookup-error (pid what)
  "A /proc/<pid> file could not be read: gone, or not ours."
  (if (%pid-alive-p pid)
      (error 'si:access-denied :pid pid :message what)
      (error 'si:no-such-process :pid pid)))

(defmacro with-proc-file ((var pid &rest parts) &body body)
  `(let ((,var (handler-case (read-file-octets (proc-path ,pid ,@parts))
                 (file-error () (%lookup-error ,pid ,(format nil "~{~a~^/~}" parts))))))
     ,@body))

(defun %parse-stat (octets)
  "→ (values comm fields-after-comm). comm may hold spaces and parens."
  (let* ((open (position 40 octets))              ; (
         (close (position 41 octets :from-end t))) ; )
    (values (decode octets :start (1+ open) :end close)
            (split-whitespace (decode octets :start (+ 2 close))))))

(defun %status-uid (pid)
  (let ((s (read-file-or-nil (proc-path pid "status"))))
    (when s
      (loop for line in (split-sequence #\Newline s)
            when (and (> (length line) 4) (string= "Uid:" line :end2 4))
              return (parse-int (second (split-whitespace line)))))))

(defun %exe (pid status)
  "readlink /proc/<pid>/exe. Kernel threads (and zombies) have none → \"\"
\(psutil); refused → NIL."
  (or (readlink (proc-path pid "exe"))
      (let ((e (errno)))
        (cond ((= e +enoent+) (if (or (eq status :zombie) (%pid-alive-p pid)) "" nil))
              (t nil)))))

(defun %cmdline-list (octets)
  "NUL-separated argv; processes that rewrote it with spaces (no NULs) are
split on spaces, as psutil does."
  (let* ((s (decode octets))
         (s (if (and (plusp (length s)) (char= (char s (1- (length s))) (code-char 0)))
                (subseq s 0 (1- (length s)))
                s)))
    (cond ((zerop (length s)) '())
          ((find (code-char 0) s) (split-sequence (code-char 0) s))
          ((find #\Space s) (split-sequence #\Space s :remove-empty t))
          (t (list s)))))

(defmethod si:backend-process-cmdline ((b linux-sysinfo-backend) pid)
  (when (> pid #x7fffffff) (error 'si:no-such-process :pid pid))
  (with-proc-file (octets pid "cmdline")
    (%cmdline-list octets)))

(defun %full-name (pid comm)
  "comm is cut at 15 chars; psutil then takes argv[0]'s basename when it
starts with comm."
  (if (< (length comm) 15)
      comm
      (let ((argv (handler-case (%cmdline-list (read-file-octets (proc-path pid "cmdline")))
                    (file-error () nil))))
        (or (and argv
                 (let* ((a0 (first argv))
                        (base (subseq a0 (1+ (or (position #\/ a0 :from-end t) -1)))))
                   (and (> (length base) (length comm))
                        (string= comm base :end2 (length comm))
                        base)))
            comm))))

(defmethod si:backend-process-info ((b linux-sysinfo-backend) pid)
  (when (> pid #x7fffffff) (error 'si:no-such-process :pid pid))
  (with-proc-file (stat pid "stat")
    (multiple-value-bind (comm f) (%parse-stat stat)
      ;; f: 0 state, 1 ppid, 11 utime, 12 stime, 16 nice, 17 num_threads,
      ;; 19 starttime (ticks after boot).
      (let* ((status (cdr (assoc (char (first f) 0) +status-keywords+)))
             (ticks (clock-ticks))
             (statm (handler-case (split-whitespace (read-file-string (proc-path pid "statm")))
                      (file-error () nil)))
             (uid (%status-uid pid)))
        (si:make-process-info
         :pid pid
         :ppid (parse-integer (nth 1 f))
         :name (%full-name pid comm)
         :exe (%exe pid status)
         :status status
         :uid uid
         :username (and uid (username uid))
         :create-time (+ (si:backend-boot-time b) (/ (parse-integer (nth 19 f)) ticks))
         :num-threads (parse-integer (nth 17 f))
         :rss (and statm (* (page-size) (parse-integer (second statm))))
         :vms (and statm (* (page-size) (parse-integer (first statm))))
         :cpu-user (/ (parse-integer (nth 11 f)) ticks)
         :cpu-system (/ (parse-integer (nth 12 f)) ticks)
         :nice (parse-integer (nth 16 f)))))))
