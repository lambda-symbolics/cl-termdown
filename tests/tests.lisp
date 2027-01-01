(defpackage #:termdown/tests
  (:documentation "Test the termdown package.")
  (:use #:cl)
  (:import-from #:clinedi
                #:*presentation-enabled*
                #:text-cell-width)
  (:import-from #:serapeum
                #:->)
  (:import-from #:termdown
                #:make-span
                #:render-spans
                #:spans-text
                #:widget-action
                #:widget-p
                #:markdown-render-inline
                #:markdown-render-line
                #:markdown-render-partial
                #:markdown-renderer-closed-code-source
                #:markdown-renderer-create
                #:span-role
                #:span-text
                #:spans-width))

(in-package #:termdown/tests)

(defvar *test-count* 0
  "The number of assertions executed by the current test run.")

(-> test-assert (t string) null)
(defun test-assert (condition description)
  "Count and require CONDITION, reporting DESCRIPTION on failure."
  (incf *test-count*)
  (unless condition
    (error "Test failed: ~A" description))
  nil)

;;;; -- Markdown Test Helpers --

(-> markdown-tests--row-text (list) string)
(defun markdown-tests--row-text (row)
  "Return ROW's concatenated visible text."
  (apply #'concatenate 'string (mapcar #'span-text row)))

(-> markdown-tests--syntax-span-p (cons) boolean)
(defun markdown-tests--syntax-span-p (span)
  "Return true when SPAN carries one of cl-termdown's semantic syntax roles."
  (not
   (null
    (member (span-role span)
            '(:syntax-comment :syntax-keyword :syntax-string :syntax-escape
              :syntax-number :syntax-type :syntax-function :syntax-property
              :syntax-heading :syntax-link)))))


;;;; -- Focused Markdown Tests --

(-> test-markdown-inline-spans () null)
(defun test-markdown-inline-spans ()
  "Test emphasis, strong, and code span parsing with literal fallbacks."
  (let* ((text     "a\\*bc\\[\\]**bold**")
         (expected (list (make-span :plain "a*bc[]") (make-span :strong "bold"))))
    (test-assert (equal (first (markdown-render-inline text 40)) expected)
                 "inline escapes preserve following letters, escapes and markup")
    (test-assert (equal (first (markdown-render-line (markdown-renderer-create) text))
                        (cons (make-span :plain "  ") expected))
                 "committed lines consume only the escaped pair"))
  (let* ((renderer (markdown-renderer-create :width 60))
         (row      (first (markdown-render-line
                           renderer
                           "plain **bold** *soft* `code` end"))))
    (test-assert (find (make-span :strong "bold") row :test #'equal)
                 "paired double asterisks render a strong span")
    (test-assert (find (make-span :emphasis "soft") row :test #'equal)
                 "paired single asterisks render an emphasis span")
    (test-assert (find (make-span :code "code") row :test #'equal)
                 "paired backticks render an inline code span")
    (test-assert (not (find #\* (markdown-tests--row-text row)))
                 "paired inline markers are consumed"))
  (let* ((rows  (markdown-render-inline
                 "**<thought>** compare the available paths"
                 16))
         (spans (apply #'append rows)))
    (test-assert (find (make-span :strong "<thought>")
                       spans
                       :test #'equal)
                 "inline-only rendering preserves strong spans")
    (test-assert (and (> (length rows) 1)
                      (every (lambda (row)
                               (<= (spans-width row) 16))
                             rows))
                 "inline-only rendering wraps within its exact width"))
  (let* ((renderer (markdown-renderer-create :width 60))
         (row      (first (markdown-render-line
                           renderer
                           "3. **Bump to `0.10.1`**"))))
    (test-assert
     (string= (markdown-tests--row-text row) "  3. Bump to 0.10.1")
     "inline code inside strong text consumes both outer delimiters")
    (test-assert (find (make-span :strong "Bump to ") row :test #'equal)
                 "strong styling resumes around nested inline code")
    (test-assert (find (make-span :code "0.10.1") row :test #'equal)
                 "nested inline code keeps its code style"))
  (let* ((renderer (markdown-renderer-create :width 60))
         (row      (first (markdown-render-line
                           renderer
                           "*inspect `src/startup/main.lisp` now*"))))
    (test-assert
     (string= (markdown-tests--row-text row) "  inspect src/startup/main.lisp now")
     "inline code inside emphasis consumes both outer delimiters")
    (test-assert (find (make-span :emphasis "inspect ") row :test #'equal)
                 "emphasis styling precedes nested inline code")
    (test-assert (find (make-span :emphasis " now") row :test #'equal)
                 "emphasis styling resumes after nested inline code"))
  (let ((literal-cases '(("2 * 3 * 4" "spaced asterisks stay literal")
                         ("unclosed **bold" "unclosed markers stay literal")
                         ("lonely ` backtick" "unpaired backticks stay literal"))))
    (loop for (line description) in literal-cases
          do (let ((renderer (markdown-renderer-create :width 60)))
               (test-assert
                (string= (markdown-tests--row-text
                          (first (markdown-render-line renderer line)))
                         (format nil "  ~A" line))
                description))))
  (let* ((renderer (markdown-renderer-create :width 60))
         (row      (first (markdown-render-line renderer "`keep *stars*` out"))))
    (test-assert (find (make-span :code "keep *stars*") row :test #'equal)
                 "inline code protects markers inside it"))
  nil)

(-> test-markdown-lists () null)
(defun test-markdown-lists ()
  "Test bullet and numbered items with hanging continuation indents."
  (let* ((renderer (markdown-renderer-create :width 30))
         (rows     (markdown-render-line
                    renderer
                    "- item one that is long enough to wrap")))
    (test-assert (= (length rows) 2)
                 "long list items wrap into multiple rows")
    (test-assert (uiop:string-prefix-p "  • item one"
                                       (markdown-tests--row-text (first rows)))
                 "bullets render with an item marker")
    (test-assert (uiop:string-prefix-p "    "
                                       (markdown-tests--row-text (second rows)))
                 "list continuations align under the item text")
    (test-assert (find (make-span :brand "• ") (first rows) :test #'equal)
                 "bullet markers carry the brand style"))
  (let* ((renderer (markdown-renderer-create :width 40))
         (rows     (markdown-render-line renderer "12. twelfth item")))
    (test-assert (string= (markdown-tests--row-text (first rows))
                          "  12. twelfth item")
                 "numbered items keep their original marker"))
  (let* ((renderer (markdown-renderer-create :width 40))
         (rows     (markdown-render-line renderer "  - nested item")))
    (test-assert (string= (markdown-tests--row-text (first rows))
                          "    • nested item")
                 "nested bullets keep their extra indent"))
  nil)

(-> test-markdown-code-blocks () null)
(defun test-markdown-code-blocks ()
  "Test fenced code blocks with syntax, numbered gutters, and state resets."
  (let ((renderer (markdown-renderer-create :width 24)))
    (markdown-render-line renderer "```")
    (dotimes (i 998) (markdown-render-line renderer ""))
    (let ((before (markdown-render-line renderer "abcdefghijklmnop"))
          (after  (markdown-render-line renderer "abcdefghijklmnop")))
      (test-assert (and (= 1 (length before)) (= 2 (length after))
                        (every (lambda (row) (<= (spans-width row) 24)) (append before after)))
                   "four-digit line numbers reduce the available wrapping width")
      (test-assert (= (position #\a (spans-text (first after)))
                      (position #\p (spans-text (second after))))
                   "continuations align with the four-digit gutter")))
  (let ((renderer (markdown-renderer-create :width 40)))
    (test-assert (string= (markdown-tests--row-text
                           (first (markdown-render-line renderer "```lisp")))
                          "  ```lisp")
                 "opening fences show their language dim")
    (test-assert (string= (markdown-tests--row-text
                           (first (markdown-render-line renderer
                                                        "(defun foo ()")))
                          "    1 │ (defun foo ()")
                 "code lines render behind a numbered gutter")
    (test-assert (string= (markdown-tests--row-text
                           (first (markdown-render-line renderer "  42)")))
                          "    2 │   42)")
                 "code line numbers advance per logical line")
    (test-assert (null (markdown-renderer-closed-code-source renderer))
                 "an open fence has no closed source yet")
    (let ((closing (first (markdown-render-line renderer "```"))))
      (test-assert (string= (markdown-tests--row-text closing) "  ``` ⧉ copy")
                   "closing fences terminate the block with a copy affordance")
      (test-assert (find ':code-copy closing :key #'span-role)
                   "the copy affordance carries its own role"))
    (test-assert (string= (markdown-renderer-closed-code-source renderer)
                          (format nil "(defun foo ()~%  42)"))
                 "closing a fence exposes its raw source")
    (test-assert (string= (markdown-tests--row-text
                           (first (markdown-render-line renderer
                                                        "*after* block")))
                          "  after block")
                 "inline parsing resumes after a code block")
    (markdown-render-line renderer "```")
    (test-assert (null (markdown-renderer-closed-code-source renderer))
                 "opening a new fence clears the previous closed source")
    (test-assert (string= (markdown-tests--row-text
                           (first (markdown-render-line renderer "(new)")))
                          "    1 │ (new)")
                 "a new fence restarts line numbering"))
  (dolist (case '(("rust" "fn main() { let answer: i32 = 42; }")
                  ("c" "int main(void) { return 0; }")
                  ("lisp" "(defun answer () 42)")
                  ("go" "package main")))
    (destructuring-bind (language source) case
      (let ((renderer (markdown-renderer-create :width 80)))
        (markdown-render-line renderer (format nil "```~A" language))
        (let ((row (first (markdown-render-line renderer source))))
          (test-assert
           (some #'markdown-tests--syntax-span-p row)
           (format nil "the ~A fence applies semantic syntax highlighting"
                   language))))))
  (dolist (fence '("```" "```unsupported-language"))
    (let ((renderer (markdown-renderer-create :width 40)))
      (markdown-render-line renderer fence)
      (let ((row (first (markdown-render-line renderer "plain source"))))
        (test-assert
         (find (make-span ':plain "plain source") row :test #'equal)
         "untagged and unsupported fences remain plain"))))
  (let ((renderer (markdown-renderer-create :width 24)))
    (markdown-render-line renderer "```rust title=example")
    (let ((rows (markdown-render-line
                 renderer
                 "fn remarkably_long_function_name() { 42 }")))
      (test-assert
       (and (> (length rows) 1)
            (every (lambda (row)
                     (<= (text-cell-width (markdown-tests--row-text row)) 24))
                   rows)
            (some #'markdown-tests--syntax-span-p (apply #'append rows)))
       "wrapped code keeps syntax spans and honors the renderer width")))
  (dolist (fence '("````" "~~~"))
    (let ((renderer (markdown-renderer-create :width 40))
          (body     '("Some text" "```lisp" "(print 1)" "```" "More text")))
      (dolist (line (append (list (format nil "~Amarkdown" fence)) body (list fence)))
        (markdown-render-line renderer line))
      (test-assert (equal (markdown-renderer-closed-code-source renderer)
                          (format nil "~{~A~^~%~}" body))
                   (format nil "a ~A fence can contain a ``` block" fence))))
  nil)

(-> test-markdown-tables () null)
(defun test-markdown-tables ()
  "Test bounded pipe tables, relaxed separators, wrapping, and state exit."
  (let ((renderer (markdown-renderer-create :width 48)))
    (let ((header (first (markdown-render-line
                          renderer
                          "| Property | Clasp’s approach |"))))
      (test-assert (find (make-span ':strong "Property")
                         header
                         :test #'equal)
                   "table headers render as strong cells")
      (test-assert (search " │ " (markdown-tests--row-text header))
                   "table headers use a visible column boundary")
      (test-assert (not (find #\| (markdown-tests--row-text header)))
                   "source pipe markers do not leak into rendered tables"))
    (let ((divider (first (markdown-render-line renderer "|:--|:--|"))))
      (test-assert (search "┼" (markdown-tests--row-text divider))
                   "two-hyphen model table separators render as dividers"))
    (let ((rows (markdown-render-line
                 renderer
                 "| Main tradeoff | Considerably more machinery than a small standalone Lisp |")))
      (test-assert (> (length rows) 1)
                   "long table cells wrap within their assigned column")
      (test-assert (every (lambda (row)
                           (<= (text-cell-width (markdown-tests--row-text row))
                               48))
                         rows)
                   "wrapped table rows stay inside the renderer width"))
    (let ((ordinary (first (markdown-render-line renderer "after table"))))
      (test-assert (string= (markdown-tests--row-text ordinary)
                            "  after table")
                   "ordinary rendering resumes after a table")))
  nil)

(-> test-markdown-partial-streaming () null)
(defun test-markdown-partial-streaming ()
  "Test speculative wrapped tails retain enough source for correct completion."
  (let ((renderer (markdown-renderer-create :width 24)))
    (multiple-value-bind (rows tail-rows retained)
        (markdown-render-partial renderer "alpha beta gamma delta epsilon")
      (test-assert (null rows)
                   "unfinished logical lines do not commit wrapped rows")
      (test-assert (= (length tail-rows) 2)
                   "the live tail retains every speculative wrapped row")
      (test-assert (string= (markdown-tests--row-text (first tail-rows))
                            "  alpha beta gamma delta")
                   "the live tail previews the first speculative row")
      (test-assert (search "epsilon"
                           (markdown-tests--row-text (second tail-rows)))
                   "the live tail previews the unfinished remainder")
      (test-assert (string= retained "alpha beta gamma delta epsilon")
                   "retained source keeps the complete logical line"))
    (let ((rows (markdown-render-line
                 renderer
                 "alpha beta gamma delta epsilon zeta")))
      (test-assert (string= (markdown-tests--row-text (first rows))
                            "  alpha beta gamma delta")
                   "committing the completed line renders its first row")
      (test-assert (search "epsilon zeta"
                           (markdown-tests--row-text (second rows)))
                   "committing the completed line renders its continuation")))
  (let ((renderer (markdown-renderer-create :width 24)))
    (multiple-value-bind (rows tail retained)
        (markdown-render-partial renderer "")
      (test-assert (and (null rows)
                        (null tail)
                        (string= retained ""))
                   "an empty pending line has no speculative live row")))
  (let ((renderer (markdown-renderer-create :width 24)))
    (multiple-value-bind (rows tail-rows retained)
        (markdown-render-partial renderer
                                 "**bold text that goes on and on**")
      (test-assert (null rows)
                   "styled wrapped rows remain speculative")
      (test-assert (and (= (length tail-rows) 2)
                        (every (lambda (row)
                                 (find ':strong row
                                       :key #'span-role))
                               tail-rows))
                   "every speculative wrapped row retains inline styling")
      (test-assert (string= retained "**bold text that goes on and on**")
                   "retained source preserves paired delimiters")))
  (let* ((renderer       (markdown-renderer-create :width 24))
         (first-fragment "123456789012345678901*X"))
    (multiple-value-bind (rows tail retained)
        (markdown-render-partial renderer first-fragment)
      (declare (ignore tail))
      (test-assert (null rows)
                   "a delimiter split after a visual wrap commits nothing")
      (multiple-value-bind (more-rows more-tail complete)
          (markdown-render-partial renderer
                                   (concatenate 'string retained "*"))
        (declare (ignore more-tail))
        (test-assert (null more-rows)
                     "closing a delimiter remains speculative until newline")
        (let ((committed (markdown-render-line renderer complete)))
          (test-assert
           (find (make-span :emphasis "X")
                 committed
                 :test (lambda (span rows)
                         (find span rows :test #'equal)))
           "a delimiter split at a wrap boundary styles its completed text")
          (test-assert
           (not (find #\* (format nil "~{~A~}"
                                  (mapcar #'markdown-tests--row-text
                                          committed))))
           "paired delimiters never leak into committed scrollback")))))
  (let ((renderer (markdown-renderer-create :width 40)))
    (markdown-render-line renderer "```rust")
    (multiple-value-bind (rows tail-rows retained)
        (markdown-render-partial renderer "fn partial() { 42 }")
      (let ((tail (first tail-rows)))
        (test-assert (null rows)
                     "short partial code lines commit nothing")
        (test-assert (search "1 │ fn partial" (markdown-tests--row-text tail))
                     "the code tail previews its upcoming line number")
        (test-assert (string= retained "fn partial() { 42 }")
                     "partial code lines stay pending")
        (test-assert (and (find (make-span ':syntax-keyword "fn")
                                tail
                                :test #'equal)
                          (find (make-span ':syntax-number "42")
                                tail
                                :test #'equal))
                     "partial code previews retain the fence language")))
    (test-assert (string= (markdown-tests--row-text
                           (first (markdown-render-line renderer
                                                        "fn committed() {}")))
                          "    1 │ fn committed() {}")
                 "completed code lines number from the preserved counter")
    (multiple-value-bind (rows tail-rows retained)
        (markdown-render-partial renderer "```")
      (declare (ignore rows retained))
      (test-assert (and (find ':code-copy (first tail-rows) :key #'span-role)
                        (null (markdown-renderer-closed-code-source renderer)))
                   "a speculative closing fence never exposes source from the live renderer"))
    (markdown-render-line renderer "```")
    (test-assert (string= (markdown-renderer-closed-code-source renderer)
                          "fn committed() {}")
                 "the committed closing fence exposes exactly the committed lines"))
  nil)

(-> test-markdown-links () null)
(defun test-markdown-links ()
  "Test link destinations, labels, plain rendering, and OSC 8 presentation."
  (let* ((prefix (make-string 4096 :initial-element #\[))
         (text   (concatenate 'string prefix "[a\\]b](page(one))"))
         (row    (first (markdown-render-inline text (length text))))
         (link   (find-if #'widget-p row)))
    (test-assert (string= (spans-text row) (concatenate 'string prefix "a]b"))
                 "unmatched outer brackets stay literal before a valid inner label")
    (test-assert (and link (equal (widget-action link) '(:open-url "page(one)")))
                 "escaped brackets and nested parentheses keep the inner destination"))
  (dolist (specification '(("**" :strong :link-strong) ("*" :emphasis :link-emphasis)))
    (destructuring-bind (marker role link-role) specification
      (let* ((source (format nil "[~Adocs~A](https://example.com/x)" marker marker))
             (items  (termdown:markdown-inline-spans source)))
        (test-assert (and (string= (spans-text items) "docs")
                          (eq (termdown:item-role (first items)) link-role))
                     "paired markers inside a link style the visible label"))
      (dolist (prefix '("" "1. " "- "))
        (let* ((source (format nil "~A~Abefore [docs](https://example.com/x) after~A"
                               prefix marker marker))
               (row    (first (markdown-render-line
                               (markdown-renderer-create :width 80) source)))
               (link   (find-if #'widget-p row)))
          (test-assert (search "before docs after" (spans-text row))
                       "emphasized links render their labels in paragraphs and lists")
          (test-assert (and link
                            (eq (termdown:item-role link) link-role)
                            (equal (widget-action link)
                                   '(:open-url "https://example.com/x")))
                       "emphasized links retain their explicit destination")
          (test-assert (and (find (make-span role "before ") row :test #'equal)
                            (find (make-span role " after") row :test #'equal))
                       "surrounding text retains its emphasis on both sides of a link")))
      (dolist (specification
               '(("[broken](https://example.com" "[broken](https://example.com")
                 ("`[code](https://example.com)`" "[code](https://example.com)")))
        (destructuring-bind (source expected) specification
          (let ((row (first (markdown-render-inline
                             (format nil "~A~A~A" marker source marker) 80))))
            (test-assert (and (string= (spans-text row) expected)
                              (not (find-if #'widget-p row)))
                         "incomplete and code links inside emphasis render literally"))))))
  (let ((items (termdown:markdown-inline-spans "**open [**bold**](url) [*a\\*](url)")))
    (test-assert (equal (termdown:presentation-spans items)
                        '((:plain . "**open ") (:link-strong . "bold") (:plain . " ") (:link . "*a*")))
                 "markers inside labels and escaped stars cannot close unmatched emphasis"))
  (let* ((calls    nil)
         (renderer (markdown-renderer-create
                    :link-destination-function
                    (lambda (url) (push url calls) (concatenate 'string "file:///" url))))
         (source   "[**a\\]b** and *c* `**d**` \\*e\\* [f](g) *h](guide.md)!")
         (row      (first (markdown-render-line renderer source)))
         (links    (remove-if-not #'widget-p row)))
    (test-assert (equal (termdown:presentation-spans links)
                        '((:link-strong . "a]b") (:link . " and ") (:link-emphasis . "c")
                          (:link . " ") (:link-code . "**d**") (:link . " *e* [f](g) *h")))
                 "inline labels respect escapes, code, nested brackets and unmatched markers")
    (test-assert (and (equal calls '("guide.md"))
                      (every (lambda (link) (equal (widget-action link) '(:open-url "file:///guide.md")))
                             links))
                 "all parts of a label share one transformed destination"))
  (let* ((row  (first (markdown-render-line (markdown-renderer-create) "| [**doc**](url) | Title |")))
         (link (find-if #'widget-p row)))
    (test-assert (and link (eq (termdown:item-role link) ':link-strong)
                      (equal (widget-action link) '(:open-url "url")))
                 "a table header preserves formatted link widgets without renderer hooks"))
  (let* ((renderer (markdown-renderer-create
                    :link-destination-function
                    (lambda (destination) (concatenate 'string "https://example.com/" destination))))
         (source   "[docs](guide.md)")
         (preview  (nth-value 1 (markdown-render-partial renderer source)))
         (rows     (markdown-render-line renderer source))
         (link     (find-if #'widget-p (first rows))))
    (test-assert (equalp preview rows)
                 "preview and committed rows use the same link destination")
    (test-assert (equal (widget-action link) '(:open-url "https://example.com/guide.md"))
                 "the link action uses the transformed destination")
    (let* ((*presentation-enabled* t)
           (styled                 (render-spans
                                    (first rows) :style-function
                                    (lambda (role text) (format nil "~A:~A" role text)))))
      (test-assert (and (search (format nil "~C]8;;https://example.com/guide.md" #\Escape) styled)
                        (search "LINK:docs" styled))
                   "OSC 8 uses the transformed destination around the styled label"))
    (let* ((items (first (markdown-render-line renderer "| [docs](guide.md) | Notes |")))
           (link  (find-if #'widget-p items)))
      (test-assert (and link (equal (widget-action link) '(:open-url "https://example.com/guide.md"))
                        (find (make-span ':strong "Notes") items :test #'equal))
                   "a table header retains the transformed link and strong text")))
  (let* ((row  (first (markdown-render-inline "See [docs](https://example.com/x)." 80)))
         (link (find-if #'widget-p row)))
    (test-assert (string= (spans-text row) "See docs.") "markdown links expose only their labels")
    (test-assert (and link (equal (widget-action link) '(:open-url "https://example.com/x")))
                 "markdown links retain their destination as an action")
    (test-assert (not (find #\Escape (render-spans row))) "plain rendering emits no terminal controls")
    (let ((*presentation-enabled* t))
      (let ((styled (render-spans row :style-function
                                  (lambda (role text) (declare (ignore role)) text))))
        (test-assert (and (search (format nil "~C]8;;https://example.com/x" #\Escape)
                                 styled)
                          (search "docs" styled))
                    "styled rendering emits an OSC 8 hyperlink")))
    (test-assert (string= (spans-text (first (markdown-render-inline "`[code](https://example.com)`" 80)))
                          "[code](https://example.com)")
                 "code spans do not create links")
    (dolist (destination '("materials/2026/basic/lecture-03-traits-generics-iterators/index.html"
                           "main.pdf" "lesson.md" "docs/annealing.org"
                           "file:///tmp/lesson.md" "custom:target" "javascript:alert(1)"))
      (let* ((row  (first (markdown-render-inline (format nil "[file](~A)" destination) 80)))
             (link (find-if #'widget-p row)))
        (test-assert (and link (equal (widget-action link) (list ':open-url destination)))
                     "link destinations are preserved without a scheme whitelist")))
    (test-assert (not (find-if #'widget-p
                                (first (markdown-render-inline "\\[docs](https://example.com)" 80))))
                 "escaped opening brackets do not create links")
    (test-assert (string= (spans-text (first (markdown-render-inline "[a [nested]](https://example.com)" 80)))
                          "a [nested]")
                 "nested link labels are parsed and unescaped")
    (let ((rows (markdown-render-inline "[**a long visible label**](https://example.com)" 12)))
      (test-assert (and (equal (mapcar #'spans-text rows) '("a long" "visible" "label"))
                        (loop for row in rows
                              always (and (eq (termdown:item-role (first row)) ':link-strong)
                                          (equal (widget-action (first row)) '(:open-url "https://example.com")))))
                   "each wrapped line retains the label style and destination"))
    (let* ((row                    (first (markdown-render-inline "[unicode](https://例え.example/)" 80)))
           (*presentation-enabled* t)
           (styled                 (render-spans row :style-function
                                                 (lambda (role text) (declare (ignore role)) text))))
      (test-assert (not (find #\Escape styled))
                   "non-ASCII destinations remain plain text"))))

(-> markdown-tests--stream-rows (list) list)
(defun markdown-tests--stream-rows (rows)
  "Compare exact text, role, and widget actions without relying on structure identity."
  (loop for row in rows
        collect (loop for item in row
                      collect (list (termdown:item-role item) (termdown:item-text item)
                                    (and (widget-p item) (widget-action item))))))

(-> test-markdown-stream-deltas () null)
(defun test-markdown-stream-deltas ()
  "Compare every live delta and its final commit with the complete-preview API."
  (dolist (width '(9 15 24 80))
    (dolist (source (list "Alphabetabcdefghijklmnopqrstu    ABC DEFGHIJ   KLM     "
                          "A        B         C          D        "
                          "Long ordinary words, and punctuation! (Only prose.)    "
                          "abcdefghijklmnopqrstuvwxyz0123456789xyz  **late bold** `code`"
                          "abcdefghijklmnopqrstuvwxyz0123456789 [**late** *link*](https://example.com)"
                          (format nil "Alphabet    ~C~%wide 猫 and emoji 👩‍💻~%| A | B |~%| --- | --- |" #\Return)
                          (format nil "```mermaid~%graph TD~%A-->B")
                          (format nil "```lisp~%(+ 1 2)~%```~%Ordinary prose after a fence  ")))
      (dolist (chunk-size '(1 7 31))
        (let* ((baseline (markdown-renderer-create :width width))
               (stream   (termdown:markdown-stream-create (markdown-renderer-create :width width)))
               (pending  "")
               (preview  nil))
          (flet ((compare-feed (chunk &key finished-p)
                   (multiple-value-bind (rows tail next-pending)
                       (termdown:markdown-render-chunk baseline chunk :pending          pending
                                                                      :finished-p       finished-p
                                                                      :trailing-empty-p t)
                     (multiple-value-bind (committed retained replacement)
                         (termdown:markdown-stream-feed stream chunk :finished-p finished-p :trailing-empty-p t)
                       (let ((next (append (subseq preview 0 retained) replacement)))
                         (test-assert (and (equal (markdown-tests--stream-rows rows)
                                                  (markdown-tests--stream-rows committed))
                                           (equal (markdown-tests--stream-rows tail)
                                                  (markdown-tests--stream-rows next))
                                           (string= next-pending (termdown:markdown-stream-pending stream)))
                                      (format nil "Streaming matches full preview at width ~D after ~S and ~S"
                                              width pending chunk))
                         (setf preview next pending next-pending))))))
            (loop for start from 0 below (length source) by chunk-size
                  do (compare-feed (subseq source start (min (+ start chunk-size) (length source)))))
            (compare-feed "")
            (compare-feed "" :finished-p t))))))
  (let* ((stream (termdown:markdown-stream-create (markdown-renderer-create :width 24)))
         (first  (nth-value 2 (termdown:markdown-stream-feed stream (make-string 45 :initial-element #\a))))
         (saved  (loop for row in first
                       collect (loop for item in row collect (copy-seq (termdown:item-text item))))))
    (multiple-value-bind (committed retained replacement) (termdown:markdown-stream-feed stream "rstu")
      (test-assert (and (null committed) (= retained 2) (= 1 (length replacement)))
                   "Overflowed prose rows are retained and only the unstable tail is replaced."))
    (test-assert (equal (mapcar (lambda (row) (mapcar #'termdown:item-text row)) first) saved)
                 "Text in rows from earlier feeds is unchanged."))
  (let* ((pending   (make-string 60 :initial-element #\a))
         (decorator (lambda (items)
                      (let ((text (spans-text items)))
                        (list (make-span (if (char= (char text (1- (length text))) #\z) ':strong ':plain)
                                         text)))))
         (stream    (termdown:markdown-stream-create (markdown-renderer-create :inline-decorator decorator))))
    (termdown:markdown-stream-feed stream pending)
    (multiple-value-bind (rows retained replacement) (termdown:markdown-stream-feed stream "z")
      (test-assert (and (null rows) (zerop retained) (eq ':strong (span-role (second (first replacement)))))
                   "An inline decorator can change text styles at the start of the preview.")))
  nil)

(-> run-tests () boolean)
(defun run-tests ()
  "Run all cl-termdown tests and return true on success."
  (setf *test-count* 0)
  (test-layout-column-widths)
  (test-layout-fit-text)
  (test-span-presentation)
  (test-widget-regions)
  (test-span-items)
  (test-markdown-stream-deltas)
  (test-markdown-source-chunks)
  (test-markdown-inline-decoration)
  (test-markdown-inline-spans)
  (test-markdown-links)
  (test-markdown-lists)
  (test-markdown-code-blocks)
  (test-markdown-tables)
  (test-markdown-partial-streaming)
  (test-markdown-mermaid)
  (test-selector-table-rows)
  (format t "~&~D cl-termdown tests passed.~%" *test-count*)
  t)


;;;; -- Cell-Aware Layout Tests --

(-> test-layout-column-widths () null)
(defun test-layout-column-widths ()
  "Test bounded columns preserve small cells and share constrained space."
  (test-assert (equal (termdown:column-widths
                       '(("id" "description")
                         ("longer-id" "a considerably longer description"))
                       30
                       :gap-width 2)
                      '(9 19))
               "column layout preserves the short label column before wrapping values")
  (test-assert (= (reduce #'+
                          (termdown:column-widths
                           '(("first" "second"))
                           24
                           :gap-width 3
                           :fill-p    t))
                  21)
               "filled cell widths account for their inter-column gap")
  (test-assert (equal (termdown:column-widths
                       '(("a" "b" "c"))
                       2
                       :gap-width 1)
                      '(0 0 0))
               "impossibly narrow layouts never exceed their width")
  nil)

(-> test-layout-fit-text () null)
(defun test-layout-fit-text ()
  "Test cell-aware clipping, padding, and alignment."
  (test-assert (string= (termdown:fit-text "ab" 4) "ab  ")
               "left-aligned cells pad on the right")
  (test-assert (string= (termdown:fit-text "ab" 4 :alignment ':right) "  ab")
               "right-aligned cells pad on the left")
  (test-assert (= (text-cell-width (termdown:fit-text "λ界x" 3)) 3)
               "fitted Unicode text consumes its exact terminal-cell budget")
  nil)

(-> test-markdown-source-chunks () null)
(defun test-markdown-source-chunks ()
  "Exercise committed and speculative heading roles and arbitrary source splits."
  (flet ((renderer ()
           (markdown-renderer-create
            :width                 60
            :heading-role-function (lambda (role)
                                     (case role ((:plain :strong)
                                                 ':syntax-heading)
                                                (:emphasis
                                                 ':heading-emphasis)
                                                (t
                                                 role)))
            :fence-widget-function (lambda (source label)
                                     (termdown:make-widget ':code-copy label (list ':copy source))))))
    (let* ((line      "# **Title** *soft* `code` [link](https://example.com)")
           (renderer  (renderer))
           (committed (markdown-render-line renderer line))
           (live      (nth-value 1 (markdown-render-partial renderer line)))
           (items     (first live)))
      (test-assert (equalp live committed) "heading hooks agree in committed and speculative rows")
      (test-assert (find (make-span ':syntax-heading "# ") items :test #'equal)
                   "heading markup keeps the caller's heading role")
      (test-assert (find (make-span ':heading-emphasis "soft") items :test #'equal)
                   "heading emphasis has its independently mapped role")
      (test-assert (and (find (make-span ':code "code") items :test #'equal)
                       (find-if #'widget-p items))
                   "inline code and link widgets keep their semantic items"))
    (let* ((body   (format nil "  (+ 1 2)~%  (+ 3 4)"))
           (source (format nil "# Title~%~%```lisp~%~A~%```~%tail" body))
           (whole  (termdown:markdown-render-source (renderer) source)))
      (loop for split from 0 to (length source)
            do (let ((renderer (renderer)))
                 (multiple-value-bind (committed live pending)
                     (termdown:markdown-render-chunk renderer (subseq source 0 split))
                   (declare (ignore live))
                   (let ((rest (termdown:markdown-render-chunk
                                renderer (subseq source split) :pending pending :finished-p t)))
                     (test-assert (equalp whole (append committed rest))
                                  "arbitrary chunk boundaries match complete-source rendering")))))
      (test-assert (equal (list ':copy body)
                          (widget-action (find-if #'widget-p (apply #'append whole))))
                   "the fence factory receives exact original multiline source")))
  nil)

(-> test-markdown-inline-decoration () null)
(defun test-markdown-inline-decoration ()
  "Decorate whole inline items before wrapping without touching fenced source."
  (let* ((word     "abcdefghijklmnopqrstuvwxyz")
         (link     "[link](guide.md)")
         (action   '(:open-url "https://example.com/guide.md"))
         (renderer (markdown-renderer-create
                    :width                 24
                    :link-destination-function
                    (lambda (destination) (concatenate 'string "https://example.com/" destination))
                    :inline-decorator
                    (lambda (items)
                      (mapcan (lambda (item)
                                (let* ((text (termdown:item-text item))
                                       (at   (and (member (termdown:item-role item) '(:plain :strong :heading))
                                                  (search word text))))
                                  (cond
                                    (at
                                     (let ((end (+ at (length word))))
                                       (list (termdown:item-with-text item (subseq text 0 at))
                                             (make-span ':accent word)
                                             (termdown:item-with-text item (subseq text end)))))
                                    ((and (widget-p item) (equal (widget-action item) action))
                                     (list (termdown:item-with-text item text :role ':accent)))
                                    (t
                                     (list item)))))
                              items))
                    :heading-role-function (lambda (role) (if (eq role ':plain) ':heading role))
                    :fence-widget-function (lambda (source label)
                                             (termdown:make-widget ':code-copy label (list ':copy source))))))
    (dolist (line (list word (format nil "# ~A" word) (format nil "| ~A | x |" word)))
      (let* ((live  (nth-value 1 (markdown-render-partial renderer line)))
             (items (apply #'append (markdown-render-line renderer line)))
             (runs  (remove ':accent items :key #'termdown:item-role :test-not #'eq)))
        (test-assert (equalp items (apply #'append live))
                     "preview and committed rows use the same decorator")
        (test-assert (and (rest runs) (string= (spans-text runs) word))
                     "a decorated word retains its role in every wrapped fragment")))
    (markdown-render-line renderer "")
    (let* ((line    (format nil "| ~A | `literal` |" link))
           (preview (nth-value 1 (markdown-render-partial renderer line)))
           (rows    (markdown-render-line renderer line))
           (items   (apply #'append rows))
           (widget  (find-if #'widget-p items)))
      (test-assert (equalp preview rows)
                   "preview and committed table rows use the same link destination")
      (test-assert (and widget (equal (widget-action widget) action)
                        (eq (termdown:item-role widget) ':accent)
                        (string= (termdown:item-text widget) "link"))
                   "the inline decorator can style a label using the transformed action")
      (test-assert (find (make-span ':code "literal") items :test #'equal)
                   "a table header exposes its inline literal as code"))
    (markdown-render-line renderer "```")
    (test-assert (not (find ':accent (apply #'append (markdown-render-line renderer word))
                           :key #'termdown:item-role))
                 "fenced source bypasses the inline decorator")
    (test-assert (equal (list ':copy word)
                        (widget-action (find-if #'widget-p (first (markdown-render-line renderer "```")))))
                 "fenced copy receives the original source"))
  (test-assert (handler-case
                   (progn (markdown-render-line
                           (markdown-renderer-create :inline-decorator (constantly nil)) "text")
                          nil)
                 (error () t))
               "an inline decorator cannot remove rendered text")
  nil)
