(in-package #:sysinfo-backend-linux)

(defclass linux-sysinfo-backend (si:sysinfo-backend) ()
  (:documentation "procfs, sysfs and a few libc calls. Off Linux the class exists
but supports nothing."))

(defun make-linux-sysinfo-backend ()
  (make-instance 'linux-sysinfo-backend))

(defun use-linux-sysinfo-backend ()
  "Make a Linux backend the default (*SYSINFO-BACKEND*). → the backend."
  (setf si:*sysinfo-backend* (make-linux-sysinfo-backend)))

(defvar *procfs-path* "/proc"
  "procfs mount (psutil.PROCFS_PATH): point it at a container's /proc.")

(defparameter +linux-metrics+
  '(:cpu-count :cpu-times :per-cpu-times :load-average
    :virtual-memory :swap-memory :disk-partitions :disk-usage
    :net-io-counters :boot-time :pids :process-info :process-cmdline)
  ":cpu-frequency when sysfs cpufreq or /proc/cpuinfo has it (not in most VMs).")

(defmethod si:backend-supports-p ((b linux-sysinfo-backend) metric)
  #+linux
  (or (and (member metric +linux-metrics+) t)
      (and (eq metric :cpu-frequency) (cpu-frequency-available-p)))
  #-linux
  (progn metric nil))
