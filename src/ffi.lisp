(in-package #:sysinfo-backend-linux)

;;; libc through CFFI (glibc or musl, 64-bit layouts).

(cffi:defcfun ("__errno_location" %errno-location) :pointer)

(defun errno () (cffi:mem-ref (%errno-location) :int))

(cffi:defcfun ("strerror" %strerror) :string (errnum :int))

(defconstant +eperm+ 1)
(defconstant +enoent+ 2)
(defconstant +esrch+ 3)
(defconstant +eacces+ 13)

(defun os-error (what &optional (code (errno)))
  (error 'si:sysinfo-error
         :message (format nil "~a: ~a" what (%strerror code))
         :cause code))

(cffi:defcfun ("sysconf" %sysconf) :long (name :int))
(defconstant +sc-clk-tck+ 2)
(defconstant +sc-pagesize+ 30)
(defconstant +sc-nprocessors-onln+ 84)

(cffi:defcfun ("getpid" %getpid) :int)
(cffi:defcfun ("kill" %kill) :int (pid :int) (sig :int))
(cffi:defcfun ("readlink" %readlink) :long (path :string) (buf :pointer) (size :size))
(cffi:defcfun ("statvfs" %statvfs) :int (path :string) (buf :pointer))

(cffi:defcfun ("opendir" %opendir) :pointer (name :string))
(cffi:defcfun ("readdir" %readdir) :pointer (dir :pointer))
(cffi:defcfun ("closedir" %closedir) :int (dir :pointer))

(defun list-directory (path)
  "Entry names in directory PATH (no . and ..), or NIL when it cannot be
opened. readdir, so no truename on each entry (a /proc pid may be gone)."
  (let ((dir (%opendir path)))
    (unless (cffi:null-pointer-p dir)
      (unwind-protect
           (loop for ent = (%readdir dir)
                 until (cffi:null-pointer-p ent)
                 ;; struct dirent: d_name at +19 (glibc and musl, 64-bit).
                 for name = (cffi:foreign-string-to-lisp (cffi:inc-pointer ent 19))
                 unless (member name '("." "..") :test #'string=)
                   collect name)
        (%closedir dir)))))

(defun readlink (path)
  "Target of symlink PATH, or NIL (errno says why)."
  (cffi:with-foreign-pointer (buf 4096)
    (let ((n (%readlink path buf 4096)))
      (and (>= n 0)
           (let ((babel-encodings:*suppress-character-coding-errors* t))
             (cffi:foreign-string-to-lisp buf :count n))))))

(cffi:defcfun ("getpwuid_r" %getpwuid-r) :int
  (uid :uint32) (pwd :pointer) (buf :pointer) (buflen :size) (result :pointer))

(defun username (uid)
  "Login name for UID, or the uid as a string when there is none (psutil)."
  (cffi:with-foreign-objects ((pwd :uint8 64) (buf :char 4096) (result :pointer))
    (if (and (zerop (%getpwuid-r uid pwd buf 4096 result))
             (not (cffi:null-pointer-p (cffi:mem-ref result :pointer))))
        (cffi:foreign-string-to-lisp (cffi:mem-ref pwd :pointer))  ; pw_name @0
        (princ-to-string uid))))

(defvar *clock-ticks* nil)
(defvar *page-size* nil)

(defun clock-ticks ()
  (or *clock-ticks* (setf *clock-ticks* (float (%sysconf +sc-clk-tck+) 1d0))))

(defun page-size ()
  (or *page-size* (setf *page-size* (%sysconf +sc-pagesize+))))
