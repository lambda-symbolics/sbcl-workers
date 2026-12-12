(in-package #:sbcl-workers)

(defparameter *worker-output-character-limit* 12000
  "The number of captured characters to retain, excluding the omission notice.")

(defclass worker-capture-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((limit :initform      *worker-output-character-limit*
          :documentation "Maximum retained characters for this request.")
   (buffer :initform      ""
           :documentation "A fixed prefix followed by a circular suffix.")
   (written :initform      0
            :documentation "Total characters received, including discarded output.")
   (column :initform 0 :reader trivial-gray-streams:stream-line-column
           :documentation "Current column for formatting and FRESH-LINE."))
  (:documentation "Bound request output during collection, even on failure."))

(defun worker-capture--reserve (stream size)
  "Grow on demand up to the request limit, avoiding a full buffer for short output."
  (with-slots (buffer limit) stream
    (when (< (length buffer) (min size limit))
      (let ((capacity (min limit (max size 64 (* 2 (length buffer))))))
        (setf buffer (replace (make-string capacity) buffer))))))

(defun worker-capture--index (limit position)
  "Map an absolute character position into the prefix or wrapping suffix."
  (if (< position limit)
      position
      (+ (ceiling limit 2) (mod (- position limit) (floor limit 2)))))

(defmethod trivial-gray-streams:stream-write-char ((stream worker-capture-stream) character)
  "Append one character without allocating a temporary string."
  (with-slots (buffer limit written column) stream
    (when (or (< written limit) (> limit 1))
      (worker-capture--reserve stream (1+ written))
      (setf (char buffer (worker-capture--index limit written)) character))
    (incf written)
    (setf column (if (char= character #\Newline) 0 (1+ column))))
  character)

(defmethod trivial-gray-streams:stream-write-string
    ((stream worker-capture-stream) string &optional (start 0) end)
  "Copy the retained spans directly, skipping any overwritten middle."
  (with-slots (buffer limit written column) stream
    (let* ((end     (or end (length string)))
           (size    (- end start))
           (total   (+ written size))
           (newline (position #\Newline string :start start :end end :from-end t))
           (head    (ceiling limit 2))
           (tail    (floor limit 2)))
      (worker-capture--reserve stream total)
      (when (< written head)
        (replace buffer string :start1 written :end1 (min head total)
                               :start2 start :end2 end))
      ;; Only the last TAIL characters can survive this write. At most two
      ;; spans are needed, split where the circular part wraps to HEAD.
      (let ((position (max written head (- total tail))))
        (when (< position total)
          (let* ((index  (worker-capture--index limit position))
                 (source (+ start (- position written)))
                 (split  (min end (+ source (- limit index)))))
            (replace buffer string :start1 index :start2 source :end2 split)
            (when (< split end)
              (replace buffer string :start1 head :start2 split :end2 end)))))
      (setf written total
            column (if newline (- end newline 1) (+ column size)))))
  string)

(defun worker--captured-output (stream)
  "Return the retained text in order with the exact omitted character count."
  (with-slots (buffer limit written) stream
    (if (<= written limit)
        (subseq buffer 0 written)
        (let* ((head   (ceiling limit 2))
               (oldest (if (> limit 1) (worker-capture--index limit written) head)))
          (with-output-to-string (output)
            (write-string buffer output :end head)
            (format output "~%[... ~D characters dropped ...]~%" (- written limit))
            (write-string buffer output :start oldest)
            (write-string buffer output :start head :end oldest))))))
