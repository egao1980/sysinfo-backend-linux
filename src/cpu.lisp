(in-package #:sysinfo-backend-linux)

;;; psutil _pslinux: /proc/stat, sysfs topology and cpufreq.

(defun %cpu-line->times (fields)
  ;; user nice system idle iowait irq softirq [steal [guest [guest_nice]]]
  (let ((v (mapcar (lambda (s) (/ (parse-integer s) (clock-ticks))) (rest fields))))
    (flet ((f (i) (nth i v)))
      (si:make-cpu-times :user (f 0) :nice (f 1) :system (f 2) :idle (f 3)
                         :iowait (f 4) :irq (f 5) :softirq (f 6)
                         :steal (f 7) :guest (f 8) :guest-nice (f 9)))))

(defun %stat-lines ()
  (mapcar #'split-whitespace (read-file-lines (proc-path "stat"))))

(defmethod si:backend-cpu-times ((b linux-sysinfo-backend))
  (%cpu-line->times (find "cpu" (%stat-lines) :key #'first :test #'string=)))

(defmethod si:backend-per-cpu-times ((b linux-sysinfo-backend))
  (loop for fields in (%stat-lines)
        for name = (first fields)
        when (and (> (length name) 3) (string= "cpu" name :end2 3))
          collect (%cpu-line->times fields)))

(defmethod si:backend-boot-time ((b linux-sysinfo-backend))
  (let ((line (find "btime" (%stat-lines) :key #'first :test #'string=)))
    (unless line (error 'si:sysinfo-error :message "no btime in /proc/stat"))
    (float (parse-integer (second line)) 1d0)))

(defun %cpu-dirs ()
  "cpu0, cpu1, … under /sys/devices/system/cpu."
  (remove-if-not (lambda (n) (and (> (length n) 3) (string= "cpu" n :end2 3)
                                  (every #'digit-char-p (subseq n 3))))
                 (list-directory "/sys/devices/system/cpu")))

(defun %physical-cores ()
  "Distinct core_cpus_list (or thread_siblings_list) values; then
/proc/cpuinfo physical id × cpu cores; else NIL (psutil cpu_count_cores)."
  (flet ((distinct (file)
           (let ((seen '()))
             (dolist (cpu (%cpu-dirs) (length seen))
               (let ((s (read-file-or-nil
                         (format nil "/sys/devices/system/cpu/~a/topology/~a" cpu file))))
                 (when s (pushnew (string-trim '(#\Newline #\Space) s) seen
                                  :test #'string=)))))))
    (let ((n (distinct "core_cpus_list")))
      (when (zerop n) (setf n (distinct "thread_siblings_list")))
      (if (plusp n)
          n
          (let ((cores (make-hash-table :test #'equal)) (id nil))
            (dolist (line (read-file-lines (proc-path "cpuinfo")))
              (let* ((colon (position #\: line))
                     (key (and colon (string-trim '(#\Space #\Tab) (subseq line 0 colon))))
                     (val (and colon (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))
                (cond ((equalp key "physical id") (setf id val))
                      ((and id (equalp key "cpu cores"))
                       (setf (gethash id cores) (parse-int val))))))
            (let ((sum (loop for v being the hash-values of cores sum (or v 0))))
              (and (plusp sum) sum)))))))

(defmethod si:backend-cpu-count ((b linux-sysinfo-backend) logical)
  (if logical
      (let ((n (%sysconf +sc-nprocessors-onln+)))
        (and (plusp n) n))
      (%physical-cores)))

(defmethod si:backend-load-average ((b linux-sysinfo-backend))
  (destructuring-bind (a b c &rest rest)
      (split-whitespace (read-file-string (proc-path "loadavg")))
    (declare (ignore rest))
    (flet ((num (s) (let ((*read-default-float-format* 'double-float))
                      (float (let ((*read-eval* nil)) (read-from-string s)) 1d0))))
      (values (num a) (num b) (num c)))))

;;; Frequency: sysfs cpufreq policies, else /proc/cpuinfo "cpu MHz".

(defun %cpufreq-dirs ()
  (let ((policies (list-directory "/sys/devices/system/cpu/cpufreq")))
    (if (some (lambda (n) (and (> (length n) 6) (string= "policy" n :end2 6))) policies)
        (loop for n in policies
              when (and (> (length n) 6) (string= "policy" n :end2 6))
                collect (format nil "/sys/devices/system/cpu/cpufreq/~a" n))
        (loop for cpu in (%cpu-dirs)
              for dir = (format nil "/sys/devices/system/cpu/~a/cpufreq" cpu)
              when (list-directory dir) collect dir))))

(defun %sysfs-khz (dir file)
  (let ((s (read-file-or-nil (format nil "~a/~a" dir file))))
    (and s (parse-int s))))

(defun %cpuinfo-mhz ()
  (loop for line in (read-file-lines (proc-path "cpuinfo"))
        for colon = (position #\: line)
        when (and colon (equalp "cpu MHz" (string-trim '(#\Space #\Tab) (subseq line 0 colon))))
          collect (let ((*read-default-float-format* 'double-float) (*read-eval* nil))
                    (float (read-from-string (subseq line (1+ colon))) 1d0))))

(defun cpu-frequency-available-p ()
  (or (%cpufreq-dirs) (%cpuinfo-mhz)))

(defun %mean (xs) (/ (reduce #'+ xs) (float (length xs) 1d0)))

(defmethod si:backend-cpu-frequency ((b linux-sysinfo-backend))
  (let ((dirs (%cpufreq-dirs)))
    (if dirs
        (let ((cur (remove nil (mapcar (lambda (d) (or (%sysfs-khz d "scaling_cur_freq")
                                                       (%sysfs-khz d "cpuinfo_cur_freq")))
                                       dirs)))
              (min (remove nil (mapcar (lambda (d) (%sysfs-khz d "cpuinfo_min_freq")) dirs)))
              (max (remove nil (mapcar (lambda (d) (%sysfs-khz d "cpuinfo_max_freq")) dirs))))
          (si:make-cpu-frequency
           :current (if cur (/ (%mean cur) 1000) (%mean (%cpuinfo-mhz)))
           :min (if min (/ (%mean min) 1000) 0d0)
           :max (if max (/ (%mean max) 1000) 0d0)))
        (let ((mhz (%cpuinfo-mhz)))
          (unless mhz (call-next-method))
          (si:make-cpu-frequency :current (%mean mhz))))))
