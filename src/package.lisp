(defpackage #:termdown
  (:documentation "Render Markdown as semantic spans for terminals.")
  (:use #:cl)
  (:import-from #:clinedi
                #:ansi-hyperlink
                #:sanitize-text
                #:text-cell-width
                #:wrap-text)
  (:import-from #:clermaid
                #:mermaid-error
                #:render-mermaid-spans)
  (:import-from #:colordiff
                #:highlight-lines)
  (:import-from #:colorlisp
                #:language
                #:language-find)
  (:import-from #:serapeum
                #:->)
  (:export
   #:column-widths
   #:fit-text
   #:fit-spans
   #:pad-spans
   #:split-first-line
   #:item-role
   #:item-text
   #:item-with-text
   #:render-spans
   #:selector-arrangement-error
   #:selector-arrangement-error-selector
   #:selector-table-rows
   #:spans-text
   #:make-span
   #:make-widget
   #:markdown-render-inline
   #:markdown-inline-spans
   #:markdown-render-source
   #:markdown-render-chunk
   #:markdown-render-line
   #:markdown-render-partial
   #:markdown-render-finish
   #:markdown-renderer
   #:markdown-renderer-closed-code-source
   #:markdown-renderer-create
   #:markdown-renderer-width
   #:markdown-stream
   #:markdown-stream-create
   #:markdown-stream-feed
   #:markdown-stream-pending
   #:span
   #:span-p
   #:span-role
   #:span-text
   #:spans-width
   #:presentation-spans
   #:region-action
   #:shift-regions
   #:widget
   #:widget-action
   #:widget-label
   #:widget-p
   #:widget-regions
   #:widget-role))

(in-package #:termdown)
