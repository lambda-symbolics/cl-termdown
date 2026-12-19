(in-package #:termdown)

(defstruct (markdown-stream (:constructor markdown-stream-create (renderer)))
  "Own a Markdown renderer and its uncommitted logical line."
  (renderer nil :type markdown-renderer :read-only t)
  (pending (make-array 0 :element-type 'character :adjustable t :fill-pointer 0) :type string :read-only t)
  (plain-p t :type boolean)
  (start 0 :type (integer 0))
  (retained-rows 0 :type (integer 0)))

(-> markdown-stream--append (markdown-stream string &key (:start (integer 0)) (:end (integer 0))) null)
(defun markdown-stream--append (stream chunk &key start end)
  "Append the given range of CHUNK and check whether it can affect earlier rows."
  (let* ((pending (markdown-stream-pending stream))
         (offset  (length pending))
         (size    (+ offset (- end start))))
    (when (and (markdown-stream-plain-p stream) (< start end))
      (setf (markdown-stream-plain-p stream)
            (and (or (plusp offset)
                     ;; No block syntax or indentation can follow this first character.
                     (let ((character (char chunk start)))
                       (or (char<= #\A character #\Z) (char<= #\a character #\z))))
                 (loop for index from start below end
                       for character = (char chunk index)
                       always (and (<= 32 (char-code character) 126)
                                   (not (find character "\\`[*")))))))
    (when (> size (array-total-size pending))
      (adjust-array pending (max size (* 2 (array-total-size pending)))))
    (setf (fill-pointer pending) size)
    (replace pending chunk :start1 offset :start2 start :end2 end))
  nil)

(-> markdown-stream--commit (markdown-stream) list)
(defun markdown-stream--commit (stream)
  "Commit the retained logical line and reset the speculative cursor."
  (prog1 (markdown-render-line (markdown-stream-renderer stream)
                               (copy-seq (markdown-stream-pending stream)))
    (setf (fill-pointer (markdown-stream-pending stream)) 0
          (markdown-stream-plain-p stream) t
          (markdown-stream-start stream) 0
          (markdown-stream-retained-rows stream) 0)))

(-> markdown-stream--plain-row (string integer integer) list)
(defun markdown-stream--plain-row (text start end)
  "Return the ordinary two-space prose prefix and one plain span for the slice."
  (list (make-span ':plain "  ") (make-span ':plain (subseq text start end))))

(-> markdown-stream--plain-tail (markdown-stream) list)
(defun markdown-stream--plain-tail (stream)
  "Render from the first unstable plain row and save the cursor at the next one.

All pending characters are single-cell ASCII graphemes with one style. A row is
stable once a character beyond its cell budget is available. Match the regular
wrapper's break at a space, removal of trailing spaces at a break, and skip of
leading spaces after a break. The final row preserves spaces if there is no break."
  (let* ((text  (markdown-stream-pending stream))
         (width (max 8 (- (markdown-renderer-width (markdown-stream-renderer stream)) 2)))
         (end   (length text))
         (start (markdown-stream-start stream))
         (rows  nil))
    (loop
      (when (plusp (markdown-stream-retained-rows stream))
        (setf start (or (position-if-not (lambda (character) (char= character #\Space)) text :start start)
                        end)
              (markdown-stream-start stream) start))
      (when (= start end)
        (return))
      (let ((limit (+ start width)))
        (if (>= limit end)
            (progn
              (push (markdown-stream--plain-row text start end) rows)
              (return))
            (let* ((space   (position #\Space text :start start :end limit :from-end t))
                   (next    (cond
                              ((char= (char text limit) #\Space)
                               limit)
                              (space
                               (1+ space))
                              (t
                               limit)))
                   (visible (1+ (position-if-not (lambda (character) (char= character #\Space))
                                                 text :start start :end next :from-end t))))
              (push (markdown-stream--plain-row text start visible) rows)
              (incf (markdown-stream-retained-rows stream))
              (setf start next (markdown-stream-start stream) start)))))
    (nreverse rows)))

(-> markdown-stream-feed (markdown-stream string &key (:finished-p boolean) (:trailing-empty-p boolean))
    (values list (integer 0) list))
(defun markdown-stream-feed (stream chunk &key finished-p trailing-empty-p)
  "Return newly committed rows, the count of old preview rows to keep, and new preview rows.

Replace the previous preview after the retained row count with the new preview.
The count cannot decrease except to zero, which discards the entire preview.
If any logical lines commit, the count is zero. FINISHED-P commits a final
nonempty line and flushes open fences. TRAILING-EMPTY-P also commits an empty
final line. Read MARKDOWN-STREAM-PENDING before the next feed if necessary and do
not modify or retain its buffer. Do not separately advance the owned renderer."
  (let* ((renderer (markdown-stream-renderer stream))
         (pending  (markdown-stream-pending stream))
         (start    0)
         (rows     nil))
    (flet ((collect-rows (next)
             (dolist (row next) (push row rows))))
      (loop for newline = (position #\Newline chunk :start start)
            while newline
            do (markdown-stream--append stream chunk :start start :end newline)
               (collect-rows (markdown-stream--commit stream))
               (setf start (1+ newline)))
      (markdown-stream--append stream chunk :start start :end (length chunk))
      (cond
        (finished-p
         (when (or (plusp (length pending)) trailing-empty-p)
           (collect-rows (markdown-stream--commit stream)))
         (collect-rows (markdown-render-finish renderer))
         (values (nreverse rows) 0 nil))
        ((and (markdown-stream-plain-p stream) (plusp (length pending))
              (not (markdown-renderer-code-open-p renderer))
              (not (markdown-renderer-inline-decorator renderer)))
         (values (nreverse rows) (markdown-stream-retained-rows stream) (markdown-stream--plain-tail stream)))
        (t
         (multiple-value-bind (committed preview)
             (markdown-render-partial renderer (copy-seq pending))
           (collect-rows committed)
           (values (nreverse rows) 0 preview)))))))
