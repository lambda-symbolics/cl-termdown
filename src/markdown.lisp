(in-package #:termdown)

;;;; -- Markdown Renderer Object --

(defclass markdown-renderer ()
  ((width
    :initarg       :width
    :reader        markdown-renderer-width
    :type          (integer 24)
    :documentation "The total cell budget for one rendered row including indents.")
   (heading-role-function
    :initarg       :heading-role-function
    :initform      nil
    :reader        markdown-renderer-heading-role-function
    :type          (or null function)
    :documentation "Optional role mapper for ATX headings, including previews.")
   (inline-decorator
    :initarg       :inline-decorator
    :initform      nil
    :reader        markdown-renderer-inline-decorator
    :type          (or null function)
    :documentation "Optional pure function restyling unwrapped inline semantic items.")
   (link-destination-function
    :initarg       :link-destination-function
    :initform      nil
    :reader        markdown-renderer-link-destination-function
    :type          (or null function)
    :documentation "An optional pure function from parsed link destinations to action destinations.")
   (fence-widget-function
    :initarg       :fence-widget-function
    :initform      nil
    :reader        markdown-renderer-fence-widget-function
    :type          (or null function)
    :documentation "Optional pure factory accepting exact fenced source and copy label.")
   (raw-fence-p
    :initarg       :raw-fence-p
    :initform      nil
    :accessor      markdown-renderer-raw-fence-p
    :type          boolean
    :documentation "Whether Mermaid rendering is disabled for raw fence fallback.")
   (code-open-p
    :initform      nil
    :accessor      markdown-renderer-code-open-p
    :type          boolean
    :documentation "Whether rendering is inside a fenced code block.")
   (code-fence
    :initform      "```"
    :accessor      markdown-renderer-code-fence
    :type          string
    :documentation "The fence that opened the current code block.")
   (code-line-number
    :initform      1
    :accessor      markdown-renderer-code-line-number
    :type          (integer 1)
    :documentation "The gutter number given to the next fenced code line.")
   (code-language
    :initform      nil
    :accessor      markdown-renderer-code-language
    :type          (or null language)
    :documentation "The resolved language of the open fenced code block.")
   (code-source
    :initform      nil
    :accessor      markdown-renderer-code-source
    :type          list
    :documentation "The open fenced code block's raw lines, newest first.")
   (mermaid-buffer-p
    :initform      nil
    :accessor      markdown-renderer-mermaid-buffer-p
    :type          boolean
    :documentation "Whether an open Mermaid fence is buffered speculatively.")
   (mermaid-source-length
    :initform      0
    :accessor      markdown-renderer-mermaid-source-length
    :type          (integer 0)
    :documentation "Characters retained for the open Mermaid fence.")
   (mermaid-source
    :initform      nil
    :accessor      markdown-renderer-mermaid-source
    :type          list
    :documentation "Buffered Mermaid fence lines, newest first.")
   (closed-code-source
    :initform nil
    :accessor markdown-renderer-closed-code-source
    :type     (or null string)
    :documentation
    "The raw source of the most recently closed fenced code block, until the next fence opens.")
   (table-column-count
    :initform      nil
    :accessor      markdown-renderer-table-column-count
    :type          (or null (integer 2))
    :documentation "The column count of the pipe table currently being rendered.")
   (table-column-widths
    :initform      nil
    :accessor      markdown-renderer-table-column-widths
    :type          list
    :documentation "The fixed cell widths selected from the current table header.")
   (table-header-p
    :initform      nil
    :accessor      markdown-renderer-table-header-p
    :type          boolean
    :documentation "Whether the most recent pipe row is a possible table header."))
  (:documentation
   "A line-oriented renderer turning a restrained markdown subset into styled rows."))

(-> markdown-renderer-create
    (&key (:width integer) (:raw-fence-p boolean) (:inline-decorator (option function))
          (:heading-role-function (option function)) (:fence-widget-function (option function))
          (:link-destination-function (option function)))
    markdown-renderer)
(defun markdown-renderer-create (&key (width 80) raw-fence-p inline-decorator
                                      heading-role-function fence-widget-function
                                      link-destination-function)
  "Create a renderer within WIDTH cells with optional presentation hooks.
HEADING-ROLE-FUNCTION maps heading roles. INLINE-DECORATOR takes a list of
unwrapped inline spans and widgets after block role mapping and returns items
with exactly the same concatenated text. This includes headings and table cells,
but excludes fenced blocks, indentation and table borders. Leave literal spans
and existing widget actions intact when restyling prose.
LINK-DESTINATION-FUNCTION takes a parsed link destination string and returns
the destination string for the link action.
FENCE-WIDGET-FUNCTION takes the exact original source and displayed label on
fence close and returns an item. Hooks must be pure, including in previews."
  (make-instance 'markdown-renderer
                 :width                     (max 24 width)
                 :raw-fence-p               raw-fence-p
                 :inline-decorator          inline-decorator
                 :heading-role-function     heading-role-function
                 :fence-widget-function     fence-widget-function
                 :link-destination-function link-destination-function))

(-> markdown--copy-renderer (markdown-renderer) markdown-renderer)
(defun markdown--copy-renderer (renderer)
  "Return an independent copy of RENDERER for speculative presentation."
  (let ((copy (make-instance 'markdown-renderer
                             :width       (markdown-renderer-width renderer)
                             :raw-fence-p (markdown-renderer-raw-fence-p renderer)
                             :inline-decorator
                             (markdown-renderer-inline-decorator renderer)
                             :link-destination-function
                             (markdown-renderer-link-destination-function renderer)
                             :heading-role-function
                             (markdown-renderer-heading-role-function renderer)
                             :fence-widget-function
                             (markdown-renderer-fence-widget-function renderer))))
    (setf (markdown-renderer-code-open-p copy)
          (markdown-renderer-code-open-p renderer)
          (markdown-renderer-code-fence copy)
          (markdown-renderer-code-fence renderer)
          (markdown-renderer-code-line-number copy)
          (markdown-renderer-code-line-number renderer)
          (markdown-renderer-code-language copy)
          (markdown-renderer-code-language renderer)
          (markdown-renderer-code-source copy)
          (copy-list (markdown-renderer-code-source renderer))
          (markdown-renderer-mermaid-buffer-p copy)
          (markdown-renderer-mermaid-buffer-p renderer)
          (markdown-renderer-mermaid-source-length copy)
          (markdown-renderer-mermaid-source-length renderer)
          (markdown-renderer-mermaid-source copy)
          (copy-list (markdown-renderer-mermaid-source renderer))
          (markdown-renderer-closed-code-source copy)
          (markdown-renderer-closed-code-source renderer)
          (markdown-renderer-table-column-count copy)
          (markdown-renderer-table-column-count renderer)
          (markdown-renderer-table-column-widths copy)
          (copy-list (markdown-renderer-table-column-widths renderer))
          (markdown-renderer-table-header-p copy)
          (markdown-renderer-table-header-p renderer))
    copy))


;;;; -- Inline Emphasis Spans --

(-> markdown--last-closers (string integer function) (values integer integer))
(defun markdown--last-closers (text start item-end)
  "Return the last possible closing positions for * and ** in TEXT, or -1.
Scan once from START. Skip escapes, code and links up to the exclusive end
returned by ITEM-END so their markers cannot close surrounding emphasis."
  (loop with single = -1
        with double = -1
        for index = start then (or (funcall item-end index) (1+ index))
        while (< index (length text))
        when (and (char= (char text index) #\*) (char/= (char text (1- index)) #\Space))
          do (setf single index)
             (when (and (< (1+ index) (length text)) (char= (char text (1+ index)) #\*))
               (setf double index))
        finally (return (values single double))))

(-> markdown--link-delimiters (string) vector)
(defun markdown--link-delimiters (text)
  "Index unescaped closing positions by opener, leaving unmatched entries NIL.

Labels nest brackets independently of the parentheses nested in destinations."
  (let ((matches  (make-array (length text) :initial-element nil))
        (brackets nil)
        (parens   nil))
    (loop for index below (length text)
          do (case (char text index)
               (#\\
                (incf index))
               (#\[
                (push index brackets))
               (#\]
                (when brackets (setf (aref matches (pop brackets)) index)))
               (#\(
                (push index parens))
               (#\)
                (when parens (setf (aref matches (pop parens)) index)))))
    matches))

(-> markdown--escapable-p (character) boolean)
(defun markdown--escapable-p (character)
  "Return true when CHARACTER may be escaped in Markdown text."
    (not (null (find character "\\`*_{}[]()#+-.!<>|~" :test #'char=))))

(-> markdown--unescape (string) string)
(defun markdown--unescape (text)
  "Remove Markdown escapes without changing backslashes before ordinary text."
  (with-output-to-string (stream)
    (loop for index from 0 below (length text)
          for character = (char text index)
          do (if (and (char= character #\\)
                      (< (1+ index) (length text))
                      (markdown--escapable-p (char text (1+ index))))
                 (progn
                   (write-char (char text (1+ index)) stream)
                   (incf index))
                 (write-char character stream)))))

(-> markdown--link-at (string integer vector)
    (values (option integer) (option string) (option string)))
(defun markdown--link-at (text index matches)
  "Return the end, raw label and unescaped destination for the opener at INDEX."
  (let* ((close   (aref matches index))
         (open    (and close (1+ close)))
         (url-end (and open (< open (length text)) (char= (char text open) #\()
                       (aref matches open))))
    (when url-end
      (let ((url (markdown--unescape (subseq text (1+ open) url-end))))
        (when (and (plusp (length url))
                   (not (find-if (lambda (character)
                                   (or (< (char-code character) 32)
                                       (= (char-code character) 127)))
                                 url)))
          (values (1+ url-end) (subseq text (1+ index) close) url))))))

(-> markdown--link-role (keyword) keyword)
(defun markdown--link-role (role)
  "Return the link style for inline ROLE."
  (ecase role
    (:plain
     ':link)
    (:strong
     ':link-strong)
    (:emphasis
     ':link-emphasis)
    (:code
     ':link-code)))

(-> markdown--parse-inline
    (string &key (:link-destination-function (option function)) (:label-p boolean))
    (values string vector))
(defun markdown--parse-inline (text &key link-destination-function label-p)
  "Return TEXT without inline markers and the style of each visible character.

Apply LINK-DESTINATION-FUNCTION once per link. Parse each raw label separately
with LABEL-P true so its delimiters are local and its brackets are literal."
  (let ((rendered    (make-array (length text) :element-type 'character
                                 :adjustable t :fill-pointer 0))
        (styles      (make-array (length text) :adjustable t :fill-pointer 0))
        (matches     nil)
        (mode        ':plain)
        (last-single nil)
        (last-double nil)
        (index       0))
    (labels ((emit (&optional (style mode))
               (vector-push-extend (char text index) rendered)
               (vector-push-extend style styles)
               (incf index))

             (item-end (at)
               "Return the end of an indivisible item, plus the raw label and URL for links."
               (case (char text at)
                 (#\\
                  (when (and (< (1+ at) (length text)) (markdown--escapable-p (char text (1+ at))))
                    (+ at 2)))
                 (#\`
                  (let ((end (position #\` text :start (1+ at))))
                    (when end (1+ end))))
                 (#\[
                  (unless label-p
                    (unless matches
                      (setf matches (markdown--link-delimiters text)))
                    (markdown--link-at text at matches)))))

             (emphasis-marker ()
               (unless last-single
                 (multiple-value-setq (last-single last-double)
                   (markdown--last-closers text (1+ index) #'item-end)))
               (let* ((double-p (and (< (1+ index) (length text)) (char= (char text (1+ index)) #\*)))
                      (width    (if double-p 2 1))
                      (after    (+ index width)))
                 (cond
                   ((eq mode ':plain)
                    (if (and (<= after (if double-p last-double last-single))
                             (char/= (char text after) #\Space))
                        (setf mode (if double-p ':strong ':emphasis) index after)
                        (loop repeat width do (emit))))
                   ((and (or double-p (eq mode ':emphasis)) (char/= (char text (1- index)) #\Space))
                    (incf index (if (eq mode ':strong) 2 1))
                    (setf mode ':plain))
                   (t
                    (emit)))))

             (emit-link (label url)
               (multiple-value-bind (visible roles) (markdown--parse-inline label :label-p t)
                 (loop with destination = (if link-destination-function
                                              (the string (funcall link-destination-function url))
                                              url)
                       with style = nil
                       for character across visible
                       for role across roles
                       for link-role = (markdown--link-role (if (eq role ':plain) mode role))
                       unless (eq link-role (first style))
                         do (setf style (cons link-role destination))
                       do (vector-push-extend character rendered)
                          (vector-push-extend style styles)))))
      (loop while (< index (length text))
            do (multiple-value-bind (end label url) (item-end index)
                 (cond
                   (url
                    (emit-link label url)
                    (setf index end))
                   ((and end (char= (char text index) #\`))
                    (incf index)
                    (loop while (< index (1- end)) do (emit ':code))
                    (setf index end))
                   (end
                    (incf index)
                    (emit))
                   ((char= (char text index) #\*)
                    (emphasis-marker))
                   (t
                    (emit))))))
    (values (coerce rendered 'string) styles)))

(-> markdown--style-span (t string) t)
(defun markdown--style-span (style text)
  "Turn STYLE and visible TEXT into a span or widget."
  (cond
    ((widget-p style)
     (item-with-text style text))
    ((consp style)
     (make-widget (first style) text (list ':open-url (rest style))))
    (t
     (make-span style text))))

(-> markdown--style-runs
    (string vector &key (:start integer) (:end integer))
    list)
(defun markdown--style-runs (rendered styles &key (start 0) (end (length rendered)))
  "Return spans for RENDERED between START and END grouped by equal style."
  (let ((spans     nil)
        (run-start start))
    (loop for position from start below end
          when (and (> position run-start)
                    (not (equal (aref styles position)
                                (aref styles (1- position)))))
            do (push (markdown--style-span (aref styles (1- position))
                                           (subseq rendered run-start position))
                     spans)
               (setf run-start position))
    (when (< run-start end)
      (push (markdown--style-span (aref styles (1- end))
                       (subseq rendered run-start end))
            spans))
    (nreverse spans)))

(-> markdown--inline-layout (markdown-renderer string &optional (option function)) (values string vector))
(defun markdown--inline-layout (renderer text &optional style-function)
  "Return inline text and character styles after role mapping and decoration."
  (multiple-value-bind (rendered styles)
      (markdown--parse-inline text
                              :link-destination-function (markdown-renderer-link-destination-function renderer))
    (when style-function
      (map-into styles style-function styles))
    (let ((decorate (markdown-renderer-inline-decorator renderer)))
      (when decorate
        (let ((offset 0))
          (dolist (item (funcall decorate (markdown--style-runs rendered styles)))
            (let* ((text (item-text item))
                   (end  (+ offset (length text))))
              (unless (and (<= end (length rendered))
                           (string= text rendered :start2 offset :end2 end))
                (error 'markdown-inline-decoration-error
                       :position       offset
                       :format-control "Markdown inline decoration changed the rendered text."))
              (fill styles (if (widget-p item) item (item-role item)) :start offset :end end)
              (setf offset end)))
          (unless (= offset (length rendered))
            (error 'markdown-inline-decoration-error
                   :position       offset
                   :format-control "Markdown inline decoration removed rendered text.")))))
    (values rendered styles)))


;;;; -- Line Classification --

(-> markdown--fence-line-p (string) (values boolean string))
(defun markdown--fence-line-p (line)
  "Return whether LINE is a code fence, plus its trimmed language tag."
  (if (or (uiop:string-prefix-p "```" line)
          (uiop:string-prefix-p "~~~" line))
      (values t (string-trim " `~" (subseq line 3)))
      (values nil "")))

(-> markdown--closing-fence-p (markdown-renderer string) boolean)
(defun markdown--closing-fence-p (renderer line)
  "Return true when LINE closes RENDERER's open code block."
  (let ((opening (markdown-renderer-code-fence renderer))
        (fence   (string-right-trim '(#\Space #\Tab #\Return) line)))
    (and (markdown-renderer-code-open-p renderer)
         (uiop:string-prefix-p opening fence)
         (every (lambda (character) (char= character (char opening 0))) fence))))

(-> markdown--fence-language (string) (option language))
(defun markdown--fence-language (information)
  "Resolve the leading language tag from fenced-block INFORMATION."
  (let ((trimmed (string-trim '(#\Space #\Tab) information)))
    (and (plusp (length trimmed))
         (language-find
          (subseq trimmed 0
                  (or (position-if (lambda (character)
                                     (find character '(#\Space #\Tab)))
                                   trimmed)
                      (length trimmed)))
          :errorp nil))))

(-> markdown--leading-spaces (string) integer)
(defun markdown--leading-spaces (line)
  "Return the number of leading space characters in LINE."
  (or (position #\Space line :test-not #'char=)
      (length line)))

(-> markdown--bullet-content (string) (values (option string) integer))
(defun markdown--bullet-content (line)
  "Return LINE's bullet item content and leading indent, or NIL and zero."
  (let ((lead (markdown--leading-spaces line)))
    (if (and (< (1+ lead) (length line))
             (find (char line lead) "-*+")
             (char= (char line (1+ lead)) #\Space))
        (values (subseq line (+ lead 2)) lead)
        (values nil 0))))

(-> markdown--numbered-content (string) (values (option string) integer string))
(defun markdown--numbered-content (line)
  "Return LINE's numbered item content, leading indent, and marker text."
  (block nil
    (let* ((lead       (markdown--leading-spaces line))
           (digits-end (loop for position from lead below (length line)
                             while (digit-char-p (char line position))
                             finally (return position))))
      (unless (and (> digits-end lead)
                   (<= (- digits-end lead) 3)
                   (< (1+ digits-end) (length line))
                   (find (char line digits-end) ".)")
                   (char= (char line (1+ digits-end)) #\Space))
        (return (values nil 0 "")))
      (values (subseq line (+ digits-end 2))
              lead
              (subseq line lead (1+ digits-end))))))

(-> markdown--line-layout (string) (values string list list))
(defun markdown--line-layout (line)
  "Return LINE's inline content plus its first-row and continuation prefixes."
  (multiple-value-bind (bullet-content bullet-lead)
      (markdown--bullet-content line)
    (multiple-value-bind (numbered-content numbered-lead numbered-marker)
        (markdown--numbered-content line)
      (cond
        (bullet-content
         (let ((lead (make-string (+ 2 bullet-lead) :initial-element #\Space)))
           (values bullet-content
                   (list (make-span ':plain lead)
                         (make-span ':brand "• "))
                   (list (make-span ':plain
                                        (concatenate 'string lead "  "))))))
        (numbered-content
         (let ((lead   (make-string (+ 2 numbered-lead) :initial-element #\Space))
               (marker (concatenate 'string numbered-marker " ")))
           (values numbered-content
                   (list (make-span ':plain lead)
                         (make-span ':brand marker))
                   (list (make-span
                          ':plain
                          (concatenate 'string
                                       lead
                                       (make-string (length marker)
                                                    :initial-element #\Space)))))))
        (t
         (values line
                 (list (make-span ':plain "  "))
                 (list (make-span ':plain "  "))))))))


;;;; -- Pipe Tables --

(-> markdown--table-cells (string) (option list))
(defun markdown--table-cells (line)
  "Return trimmed cells when LINE is a complete pipe-table row."
  (let ((trimmed (string-trim '(#\Space #\Tab) line)))
    (when (and (>= (length trimmed) 3)
               (char= (char trimmed 0) #\|)
               (char= (char trimmed (1- (length trimmed))) #\|))
      (let ((cells
              (mapcar (lambda (cell)
                        (string-trim '(#\Space #\Tab) cell))
                      (uiop:split-string
                       (subseq trimmed 1 (1- (length trimmed)))
                       :separator '(#\|)))))
        (and (>= (length cells) 2) cells)))))

(-> markdown--table-separator-cell-p (string) boolean)
(defun markdown--table-separator-cell-p (cell)
  "Return true when CELL is a relaxed Markdown table delimiter.

Two or more hyphens are accepted because model-generated tables commonly use
that compact form even though stricter Markdown dialects require three."
  (let* ((trimmed (string-trim '(#\Space #\Tab) cell))
         (start   (if (and (plusp (length trimmed))
                           (char= (char trimmed 0) #\:))
                      1
                      0))
         (end     (if (and (< start (length trimmed))
                           (char= (char trimmed (1- (length trimmed))) #\:))
                      (1- (length trimmed))
                      (length trimmed))))
    (and (>= (- end start) 2)
         (loop for index from start below end
               always (char= (char trimmed index) #\-)))))

(-> markdown--table-separator-p (list) boolean)
(defun markdown--table-separator-p (cells)
  "Return true when every entry in CELLS is a table delimiter."
  (and cells (every #'markdown--table-separator-cell-p cells)))

(-> markdown--table-column-widths (markdown-renderer list) list)
(defun markdown--table-column-widths (renderer cells)
  "Return fixed content-aware widths for the table containing CELLS."
  (or (markdown-renderer-table-column-widths renderer)
      (setf (markdown-renderer-table-column-widths renderer)
            (column-widths
             (list cells)
             (- (markdown-renderer-width renderer) 2)
             :gap-width 3
             :minimum-widths
             (make-list (length cells) :initial-element 3)
             :fill-p    t))))

(-> markdown--table-cell-rows (markdown-renderer string integer &key (:header-p boolean)) list)
(defun markdown--table-cell-rows (renderer cell width &key header-p)
  "Return CELL wrapped to WIDTH as rows of inline items."
  (multiple-value-bind (rendered styles)
      (markdown--inline-layout
       renderer cell
       (when header-p
         (let ((decorate (markdown-renderer-inline-decorator renderer)))
           (lambda (style)
             (if (or (consp style) (and decorate (eq style ':code)))
                 style
                 ':strong)))))
    (let ((rows   nil)
          (cursor 0))
      (dolist (row-text (wrap-text rendered width))
        (let* ((start (if (zerop (length row-text)) cursor
                          (search row-text rendered :start2 cursor)))
               (end   (+ start (length row-text))))
          (push (markdown--style-runs rendered styles :start start :end end) rows)
          (setf cursor end)))
      (or (nreverse rows) (list nil)))))

(-> markdown--table-rows (markdown-renderer list boolean) list)
(defun markdown--table-rows (renderer cells header-p)
  "Render CELLS as a bounded table row, styling it as a header when HEADER-P."
  (let* ((widths  (markdown--table-column-widths renderer cells))
         (columns (loop for cell in cells
                        for width in widths
                        collect (markdown--table-cell-rows renderer cell width :header-p header-p)))
         (height  (loop for column in columns maximize (length column))))
    (loop for row-index below height
          collect
          (loop with row = (list (make-span ':plain "  "))
                for column in columns
                for width in widths
                for column-index from 0
                for spans = (or (nth row-index column) nil)
                for visible-width = (spans-width spans)
                do (setf row
                         (append row
                                 spans
                                 (when (< visible-width width)
                                   (list
                                    (make-span
                                     ':plain
                                     (make-string (- width visible-width)
                                                  :initial-element #\Space))))
                                 (when (< column-index (1- (length columns)))
                                   (list (make-span ':dim " │ ")))))
                finally (return row)))))

(-> markdown--table-divider-row (markdown-renderer list) list)
(defun markdown--table-divider-row (renderer cells)
  "Return one dim divider row for the table containing CELLS."
  (let ((widths (markdown--table-column-widths renderer cells)))
    (list
     (list
      (make-span
       ':dim
       (format nil "  ~{~A~^─┼─~}"
               (mapcar (lambda (width)
                         (make-string width :initial-element #\─))
                       widths)))))))

(-> markdown--reset-table (markdown-renderer) null)
(defun markdown--reset-table (renderer)
  "Leave any pipe table currently tracked by RENDERER."
  (setf (markdown-renderer-table-column-count renderer) nil
        (markdown-renderer-table-column-widths renderer) nil
        (markdown-renderer-table-header-p renderer) nil)
  nil)

(-> markdown--render-table-line
    (markdown-renderer string)
    (values (option list) boolean))
(defun markdown--render-table-line (renderer line)
  "Render LINE as a pipe-table row and report whether it was consumed."
  (let ((cells (markdown--table-cells line)))
    (block nil
      (unless cells
        (return (values nil nil)))
      (let ((column-count  (length cells))
            (tracked-count (markdown-renderer-table-column-count renderer)))
        (cond
          ((markdown--table-separator-p cells)
           (if (and (markdown-renderer-table-header-p renderer)
                    (eql tracked-count column-count))
               (progn
                 (setf (markdown-renderer-table-header-p renderer) nil)
                 (values (markdown--table-divider-row renderer cells)
                         t))
               (values nil nil)))
          ((eql tracked-count column-count)
           (let ((header-p (markdown-renderer-table-header-p renderer)))
             (setf (markdown-renderer-table-header-p renderer) nil)
             (values (markdown--table-rows renderer cells header-p) t)))
          (t
           (setf (markdown-renderer-table-column-count renderer) column-count
                 (markdown-renderer-table-header-p renderer) t)
           (values (markdown--table-rows renderer cells t) t)))))))


;;;; -- Row Assembly --

(-> markdown--code-prefixes (markdown-renderer) (values list list))
(defun markdown--code-prefixes (renderer)
  "Return RENDERER's numbered first-row and unnumbered continuation gutters."
  (let* ((prefix (format nil "  ~3D │ " (markdown-renderer-code-line-number renderer)))
         (blank  (substitute-if #\Space #'digit-char-p prefix)))
    (values (list (make-span ':dim prefix))
            (list (make-span ':dim blank)))))

(-> markdown--wrapped-rows
    (markdown-renderer string
     &key (:first-prefix list) (:continuation-prefix list) (:style-function (option function)))
    list)
(defun markdown--wrapped-rows (renderer content &key first-prefix continuation-prefix style-function)
  "Return CONTENT as wrapped, prefixed, styled transcript rows."
  (multiple-value-bind (rendered styles)
      (markdown--inline-layout renderer content style-function)
    (let* ((prefix-width  (max (spans-width first-prefix)
                               (spans-width continuation-prefix)))
           (content-width (max 8 (- (markdown-renderer-width renderer)
                                    prefix-width)))
           (rows          nil)
           (cursor        0))
      (loop for row-text in (wrap-text rendered content-width)
            for first-row-p = t then nil
            do (let ((start (if (zerop (length row-text))
                                cursor
                                (search row-text rendered :start2 cursor))))
                 (push (append (if first-row-p
                                   first-prefix
                                   continuation-prefix)
                               (markdown--style-runs rendered
                                                     styles
                                                     :start start
                                                     :end   (+ start
                                                               (length row-text))))
                       rows)
                 (setf cursor (+ start (length row-text)))))
      (nreverse rows))))

(-> markdown--code-rows (markdown-renderer string) list)
(defun markdown--code-rows (renderer line)
  "Return fenced code LINE as syntax-highlighted, gutter-numbered rows."
  (multiple-value-bind (first-prefix continuation-prefix)
      (markdown--code-prefixes renderer)
    (let* ((highlighted
             (highlight-lines
              line
              :language      (markdown-renderer-code-language renderer)
              :span-function #'make-span))
           (line-spans
             (or (and highlighted
                      (= (length highlighted) 1)
                      (aref highlighted 0))
                 (and (plusp (length line))
                      (list (make-span ':plain line)))))
           (content-width (max 1 (- (markdown-renderer-width renderer)
                                    (spans-width first-prefix))))
           (rows          nil)
           (cursor        0))
      (loop for row-text in (wrap-text line content-width)
            for first-row-p = t then nil
            do (let ((start (if (zerop (length row-text))
                                cursor
                                (search row-text line :start2 cursor))))
                 (push (append (if first-row-p
                                   first-prefix
                                   continuation-prefix)
                               (when (plusp (length row-text))
                                 (termdown--spans-subseq
                                  line-spans
                                  start
                                  (+ start (length row-text)))))
                       rows)
                 (setf cursor (+ start (length row-text)))))
      (incf (markdown-renderer-code-line-number renderer))
      (nreverse rows))))


;;;; -- Public Rendering Operations --
(-> markdown-inline-spans (string) list)
(defun markdown-inline-spans (text)
  "Return sanitized, unwrapped inline Markdown TEXT as semantic items."
  (multiple-value-bind (rendered styles)
      (markdown--parse-inline (sanitize-text text))
    (markdown--style-runs rendered styles)))

(-> markdown-render-inline (string integer) list)
(defun markdown-render-inline (text width)
  "Return TEXT as wrapped rows with inline Markdown styles within WIDTH cells."
  (multiple-value-bind (rendered styles)
      (markdown--parse-inline (sanitize-text text))
    (let ((rows nil) (cursor 0))
      (dolist (row-text (wrap-text rendered (max 1 width)) (nreverse rows))
        (let ((start (if (zerop (length row-text)) cursor
                        (search row-text rendered :start2 cursor))))
          (push (markdown--style-runs rendered styles :start start
                                      :end                   (+ start (length row-text))) rows)
          (setf cursor (+ start (length row-text))))))))

(-> markdown--mermaid-p ((option string)) boolean)
(defun markdown--mermaid-p (language)
  "Return T when the fence LANGUAGE names Mermaid."
  (and language (string-equal language "mermaid")))

(-> markdown--mermaid-source (markdown-renderer) string)
(defun markdown--mermaid-source (renderer)
  "Return the body of RENDERER's buffered Mermaid fence, without its opening line."
  (let ((lines (reverse (markdown-renderer-mermaid-source renderer))))
    (format nil "~{~A~^~%~}" (rest lines))))

(-> markdown--ordinary-fence-rows (markdown-renderer list) list)
(defun markdown--ordinary-fence-rows (renderer lines)
  "Return LINES rendered as an ordinary fenced code block at RENDERER's width."
  (let ((copy (markdown-renderer-create
               :width (markdown-renderer-width renderer) :raw-fence-p t
               :heading-role-function (markdown-renderer-heading-role-function renderer)
               :fence-widget-function (markdown-renderer-fence-widget-function renderer)))
        (rows nil))
    (dolist (line lines (nreverse rows))
      (setf rows (nconc (nreverse (markdown-render-line copy line)) rows)))))

(-> markdown--clear-mermaid (markdown-renderer) null)
(defun markdown--clear-mermaid (renderer)
  "Discard RENDERER's buffered Mermaid fence."
  (setf (markdown-renderer-mermaid-buffer-p renderer) nil
        (markdown-renderer-mermaid-source-length renderer) 0
        (markdown-renderer-mermaid-source renderer) nil))

(-> markdown--mermaid-rows (markdown-renderer string) list)
(defun markdown--mermaid-rows (renderer source)
  "Render Mermaid source through Clermaid's direct semantic-span API."
  (let ((rows (render-mermaid-spans
               source :width (max 1 (- (markdown-renderer-width renderer) 2)))))
    (mapcar (lambda (row)
              (cons (make-span :plain "  ")
                    (mapcar (lambda (span)
                              (make-span (first span) (sanitize-text (rest span))))
                            row)))
            rows)))

(defvar *markdown-preview-p* nil
  "Whether the current render is speculative and must omit failure notices.")

(-> markdown--mermaid-notice (markdown-renderer string) list)
(defun markdown--mermaid-notice (renderer reason)
  "Return sanitized, cell-wrapped notice rows for a confirmed Mermaid failure."
  (unless *markdown-preview-p*
    (mapcar (lambda (text) (list (make-span :notice text)))
            (wrap-text (sanitize-text
                        (format nil "Mermaid source fallback: ~A" reason)
                        :single-line-p t)
                       (markdown-renderer-width renderer)))))

(-> markdown--mermaid-error-notice (markdown-renderer condition) list)
(defun markdown--mermaid-error-notice (renderer condition)
  "Present Clermaid's typed failure category and condition report as a notice."
  (markdown--mermaid-notice
   renderer
   (format nil "~A: ~A"
           (typecase condition
             (clermaid:unsupported-syntax
              "unsupported syntax")
             (clermaid:invalid-diagram
              "invalid diagram")
             (clermaid:diagram-too-wide
              "terminal width")
             (clermaid:resource-limit-exceeded
              "resource limit")
             (t
              "rendering error"))
           condition)))

(-> markdown--fence-close-row (markdown-renderer) list)
(defun markdown--fence-close-row (renderer)
  "Return a fence footer, creating an application widget when requested."
  (let ((factory (markdown-renderer-fence-widget-function renderer)))
    (list (make-span ':dim "  ``` ")
          (if factory
              (funcall factory (markdown-renderer-closed-code-source renderer) "⧉ copy")
              (make-span ':code-copy "⧉ copy")))))

(-> markdown--heading-p (string) boolean)
(defun markdown--heading-p (line)
  "Return true for an ATX heading of level one through six."
  (let* ((start (or (position-if-not (lambda (character) (char= character #\Space)) line)
                    (length line)))
         (end   (or (position-if-not (lambda (character) (char= character #\#)) line :start start)
                    (length line))))
    (and (<= start 3) (<= 1 (- end start) 6)
         (or (= end (length line))
             (not (null (find (char line end) '(#\Space #\Tab))))))))

(-> markdown--heading-rows (markdown-renderer string) list)
(defun markdown--heading-rows (renderer line)
  "Render heading markup and inline items, mapping ordinary roles."
  (let ((mapper (markdown-renderer-heading-role-function renderer)))
    (cond
      ((null mapper)
       (markdown--wrapped-rows renderer line))
      ((markdown-renderer-inline-decorator renderer)
       (markdown--wrapped-rows renderer line
                               :style-function (lambda (style)
                                                 (if (keywordp style)
                                                     (funcall mapper style)
                                                     style))))
      (t
       (loop for row in (markdown--wrapped-rows renderer line)
             collect (loop for item in row
                           collect (if (widget-p item) item
                                       (item-with-text item (item-text item)
                                                       :role (funcall mapper (item-role item))))))))))

(-> markdown--close-mermaid (markdown-renderer) list)
(defun markdown--close-mermaid (renderer)
  "Close RENDERER's Mermaid fence and return its diagram rows.

When Clermaid cannot render the diagram, return a notice followed by the
source as an ordinary fenced code block."
  (let* ((body         (markdown--mermaid-source renderer))
         (source-lines (reverse (markdown-renderer-mermaid-source renderer)))
         (notice       nil)
         (rows         (handler-case
                           (markdown--mermaid-rows renderer body)
                         (mermaid-error (condition)
                           (setf notice (markdown--mermaid-error-notice renderer condition))
                           nil))))
    (setf (markdown-renderer-closed-code-source renderer) body
          (markdown-renderer-code-open-p renderer) nil
          (markdown-renderer-code-language renderer) nil
          (markdown-renderer-code-source renderer) nil)
    (markdown--clear-mermaid renderer)
    (if rows
        (append rows (list (markdown--fence-close-row renderer)))
        (append notice
                (markdown--ordinary-fence-rows
                 renderer
                 (append source-lines (list (markdown-renderer-code-fence renderer))))))))

(-> markdown-render-line (markdown-renderer string) list)
(defun markdown-render-line (renderer line)
  "Return sanitized logical LINE as styled transcript rows, updating RENDERER."
  (multiple-value-bind (fence-p language)
      (markdown--fence-line-p line)
    (cond
      ((and (not (markdown-renderer-raw-fence-p renderer))
            (markdown--closing-fence-p renderer line)
            (markdown-renderer-mermaid-buffer-p renderer))
       (markdown--reset-table renderer)
       (markdown--close-mermaid renderer))
      ((markdown--closing-fence-p renderer line)
       (markdown--reset-table renderer)
       (setf (markdown-renderer-code-open-p renderer) nil
             (markdown-renderer-code-language renderer) nil
             (markdown-renderer-closed-code-source renderer)
             (format nil "~{~A~^~%~}"
                     (reverse (markdown-renderer-code-source renderer)))
             (markdown-renderer-code-source renderer) nil)
       (list (markdown--fence-close-row renderer)))
      ((and (not (markdown-renderer-raw-fence-p renderer))
            (markdown-renderer-code-open-p renderer)
            (markdown-renderer-mermaid-buffer-p renderer))
       (let ((new-length (+ (markdown-renderer-mermaid-source-length renderer)
                            (length line) 1)))
         (if (> new-length 65536)
             (let* ((source-lines (reverse (markdown-renderer-mermaid-source renderer)))
                    (body-lines   (rest source-lines))
                    (rows         (append
                                   (markdown--mermaid-notice
                                    renderer "source limit exceeded (65536 characters).")
                                   (list (list (make-span ':dim (first source-lines)))))))
               (setf (markdown-renderer-mermaid-buffer-p renderer) nil
                     (markdown-renderer-mermaid-source-length renderer) 0
                     (markdown-renderer-mermaid-source renderer) nil
                     (markdown-renderer-code-language renderer) nil
                     (markdown-renderer-code-source renderer)
                     (cons line (reverse body-lines))
                     (markdown-renderer-code-line-number renderer) 1)
               (dolist (body-line body-lines)
                 (setf rows (nconc rows (markdown--code-rows renderer body-line))))
               (nconc rows (markdown--code-rows renderer line)))
             (progn
               (push line (markdown-renderer-mermaid-source renderer))
               (incf (markdown-renderer-mermaid-source-length renderer)
                     (+ (length line) 1))
               nil))))
      ((markdown-renderer-code-open-p renderer)
       (push line (markdown-renderer-code-source renderer))
       (markdown--code-rows renderer line))
      (fence-p
       (markdown--reset-table renderer)
       (setf (markdown-renderer-code-open-p renderer) t
             (markdown-renderer-code-fence renderer)
             (subseq line 0 (position (char line 0) line :test-not #'char=))
             (markdown-renderer-code-line-number renderer) 1
             (markdown-renderer-code-language renderer)
             (markdown--fence-language language)
             (markdown-renderer-code-source renderer) nil
             (markdown-renderer-closed-code-source renderer) nil)
       (if (and (not (markdown-renderer-raw-fence-p renderer))
                (markdown--mermaid-p language)
                (<= (+ 1 (length line)) 65536))
           (progn
             (setf (markdown-renderer-mermaid-buffer-p renderer) t
                   (markdown-renderer-mermaid-source renderer) (list line)
                   (markdown-renderer-mermaid-source-length renderer)
                   (+ 1 (length line)))
             nil)
           (append
            (when (and (not (markdown-renderer-raw-fence-p renderer))
                       (markdown--mermaid-p language))
              (markdown--mermaid-notice
               renderer "source limit exceeded (65536 characters)."))
            (list (list (make-span ':dim (format nil "  ```~A" language)))))))
      ((markdown--heading-p line)
       (markdown--reset-table renderer)
       (markdown--heading-rows renderer line))
      ((zerop (length (string-trim " " line)))
       (markdown--reset-table renderer)
       (list nil))
      (t
       (multiple-value-bind (table-rows table-p)
           (markdown--render-table-line renderer line)
         (if table-p
             table-rows
             (progn
               (markdown--reset-table renderer)
               (multiple-value-bind (content first-prefix continuation-prefix)
                   (markdown--line-layout line)
                 (markdown--wrapped-rows renderer content
                                          :first-prefix        first-prefix
                                          :continuation-prefix continuation-prefix)))))))))

(-> markdown-render-finish (markdown-renderer) list)
(defun markdown-render-finish (renderer)
  "Flush an open fence, returning raw fallback rows when it is incomplete.
The operation resets only buffered Mermaid state and is idempotent."
  (if (and (markdown-renderer-code-open-p renderer)
           (markdown-renderer-mermaid-buffer-p renderer))
      (let ((rows (markdown--ordinary-fence-rows
                   renderer (reverse (markdown-renderer-mermaid-source renderer)))))
        (setf (markdown-renderer-code-open-p renderer) nil
              (markdown-renderer-code-language renderer) nil
              (markdown-renderer-code-source renderer) nil
              (markdown-renderer-closed-code-source renderer)
              (markdown--mermaid-source renderer))
        (markdown--clear-mermaid renderer)
        rows)
      nil))

(-> markdown-render-partial (markdown-renderer string) (values list list string))
(defun markdown-render-partial (renderer partial)
  "Return no committed rows, speculative live rows, and retained PARTIAL."
  (let ((preview-renderer     (markdown--copy-renderer renderer))
        (*markdown-preview-p* t))
    (if (and (markdown-renderer-code-open-p preview-renderer)
             (markdown-renderer-mermaid-buffer-p preview-renderer))
        (let* ((lines   (reverse (markdown-renderer-mermaid-source preview-renderer)))
               (all     (append lines (unless (zerop (length partial)) (list partial))))
               (preview (markdown--ordinary-fence-rows preview-renderer all)))
          (values nil preview partial))
        (let ((preview-rows (markdown-render-line preview-renderer partial)))
          (values nil (unless (equal preview-rows '(nil)) preview-rows) partial)))))

(-> markdown-render-chunk
    (markdown-renderer string &key (:pending string) (:finished-p boolean) (:trailing-empty-p boolean))
    (values list list string))
(defun markdown-render-chunk (renderer chunk &key (pending "") finished-p trailing-empty-p)
  "Consume CHUNK after PENDING, returning committed rows, live rows and retained text.
Complete logical lines commit once. Finish the retained line and flush buffered
fences when FINISHED-P. TRAILING-EMPTY-P renders an empty final logical line."
  (let ((text  (if (zerop (length pending)) chunk (concatenate 'string pending chunk)))
        (start 0)
        (rows  nil))
    (flet ((collect-rows (next)
             (dolist (row next) (push row rows))))
      (loop for newline = (position #\Newline text :start start)
            while newline
            do (collect-rows (markdown-render-line renderer (subseq text start newline)))
               (setf start (1+ newline)))
      (let ((retained (subseq text start)))
        (if finished-p
            (progn
              (when (or (plusp (length retained)) trailing-empty-p)
                (collect-rows (markdown-render-line renderer retained)))
              (collect-rows (markdown-render-finish renderer))
              (values (nreverse rows) nil ""))
            (multiple-value-bind (committed live remainder)
                (markdown-render-partial renderer retained)
              (collect-rows committed)
              (values (nreverse rows) live remainder)))))))

(-> markdown-render-source (markdown-renderer string &key (:trailing-empty-p boolean)) list)
(defun markdown-render-source (renderer source &key trailing-empty-p)
  "Render complete SOURCE and flush buffered fences, returning semantic rows.
Set TRAILING-EMPTY-P to include an empty final logical line, including for
empty SOURCE. Retain original fenced source exactly for widget factories."
  (nth-value 0 (markdown-render-chunk renderer source :finished-p    t
                                                   :trailing-empty-p trailing-empty-p)))


;;;; -- Conditions --

(define-condition markdown-inline-decoration-error (simple-error)
  ((position
    :initarg       :position
    :reader        markdown-inline-decoration-error-position
    :type          (integer 0)
    :documentation "The start offset of the changed item or omitted suffix."))
  (:documentation "An inline decoration that changes or removes rendered text."))
