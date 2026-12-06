(in-package #:sysinfo-backend-linux)

;;; Reading procfs / sysfs files. They report length 0, so read to EOF.

(defun read-file-octets (path)
  "All bytes of PATH. Signals FILE-ERROR (CL) when it cannot be read."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((out (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
          (buf (make-array 4096 :element-type '(unsigned-byte 8))))
      (loop for n = (read-sequence buf in)
            while (plusp n)
            do (loop for i below n do (vector-push-extend (aref buf i) out)))
      out)))

(defun decode (octets &key (start 0) end)
  (let ((babel-encodings:*suppress-character-coding-errors* t))
    (babel:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                            :start start :end end :encoding :utf-8)))

(defun read-file-string (path)
  (decode (read-file-octets path)))

(defun read-file-lines (path)
  (split-sequence #\Newline (read-file-string path) :remove-empty t))

(defun read-file-or-nil (path)
  "Contents of PATH, or NIL when it does not exist / is unreadable."
  (handler-case (read-file-string path)
    (file-error () nil)
    (stream-error () nil)))

(defun split-sequence (char string &key remove-empty)
  (loop with start = 0
        for pos = (position char string :start start)
        for part = (subseq string start pos)
        unless (and remove-empty (zerop (length part))) collect part
        while pos do (setf start (1+ pos))))

(defun split-whitespace (string)
  (loop with len = (length string)
        with i = 0
        while (< i len)
        if (member (char string i) '(#\Space #\Tab #\Newline #\Return))
          do (incf i)
        else
          collect (let ((start i))
                    (loop while (and (< i len)
                                     (not (member (char string i)
                                                  '(#\Space #\Tab #\Newline #\Return))))
                          do (incf i))
                    (subseq string start i))))

(defun proc-path (&rest parts)
  (format nil "~a~{/~a~}" *procfs-path* parts))

(defun parse-int (string)
  (parse-integer string :junk-allowed t))

(defun key-value-table (path &key (multiplier 1))
  "Lines \"Key: value [kB]\" → hash table key → integer × MULTIPLIER."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line (read-file-lines path) table)
      (let ((fields (split-whitespace line)))
        (when (and (second fields) (parse-int (second fields)))
          (setf (gethash (string-right-trim ":" (first fields)) table)
                (* multiplier (parse-int (second fields)))))))))
