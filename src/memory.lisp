(in-package #:sysinfo-backend-linux)

;;; psutil _pslinux.virtual_memory / swap_memory (procps "free").

(defun %meminfo ()
  (key-value-table (proc-path "meminfo") :multiplier 1024))

(defmethod si:backend-virtual-memory ((b linux-sysinfo-backend))
  (let* ((m (%meminfo))
         (total (gethash "MemTotal" m 0))
         (free (gethash "MemFree" m 0))
         (buffers (gethash "Buffers" m 0))
         (cached (+ (gethash "Cached" m 0) (gethash "SReclaimable" m 0)))
         (avail (let ((a (gethash "MemAvailable" m 0)))
                  ;; Kernels < 3.14 (or containers reporting 0): free + cache.
                  (if (zerop a) (+ free cached buffers) a))))
    (when (> avail total) (setf avail free)) ; LXC with host values
    (si:make-virtual-memory
     :total total
     :available avail
     :used (- total avail)
     :free free
     :percent (si:usage-percent (- total avail) total)
     :active (gethash "Active" m 0)
     :inactive (gethash "Inactive" m 0)
     :buffers buffers
     :cached cached
     :shared (gethash "Shmem" m 0)
     :slab (gethash "Slab" m 0))))

(defmethod si:backend-swap-memory ((b linux-sysinfo-backend))
  (let* ((m (%meminfo))
         (total (gethash "SwapTotal" m 0))
         (free (gethash "SwapFree" m 0))
         (used (- total free))
         (vm (handler-case (key-value-table (proc-path "vmstat"))
               (file-error () nil))))
    (si:make-swap-memory
     :total total :used used :free free
     :percent (si:usage-percent used total)
     ;; psutil: pswpin / pswpout × 4 KiB.
     :sin (and vm (gethash "pswpin" vm) (* 4096 (gethash "pswpin" vm)))
     :sout (and vm (gethash "pswpout" vm) (* 4096 (gethash "pswpout" vm))))))
