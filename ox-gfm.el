;;; ox-gfm.el --- Github Flavored Markdown Back-End for Org Export Engine -*- lexical-binding: t; -*-

;; Copyright (C) 2014-2017 Lars Tveito
;;               2026      Tony Zorman

;; Author: Lars Tveito
;; Maintainer: Tony Zorman <mail@tony-zorman.com>
;; Version: 0.1
;; Homepage: https://codeberg.org/slotThe/ox-gfm
;; Keywords: org, vc
;; Package-Requires: ((emacs "26.1"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This library implements a Markdown back-end (github flavour) for Org
;; exporter, based on the `md' back-end.

;;; Code:

(require 'ox-md)
(require 'ox-publish)

;;; User-Configurable Variables

(defgroup org-export-gfm nil
  "Options specific to Markdown export back-end."
  :tag "Org Github Flavored Markdown"
  :group 'org-export
  :version "24.4"
  :package-version '(Org . "8.0"))

;;; Define Back-End

(org-export-define-derived-backend 'gfm 'md
  :filters-alist '((:filter-parse-tree . org-md-separate-elements))
  :menu-entry
  '(?g "Export to Github Flavored Markdown"
       ((?G "To temporary buffer"
            (lambda (a s v b) (org-gfm-export-as-markdown a s v)))
        (?g "To file" (lambda (a s v b) (org-gfm-export-to-markdown a s v)))
        (?o "To file and open"
            (lambda (a s v b)
              (if a (org-gfm-export-to-markdown t s v)
                (org-open-file (org-gfm-export-to-markdown nil s v)))))))
  :options-alist
  '((:tags "TAGS" nil nil split)
    (:last-modified "LAST-MODIFIED" nil nil)
    (:og-description "OG-DESCRIPTION" nil nil)
    (:atom-id "ATOM-ID" nil nil)
    (:pub "PUB" nil nil)
    (:tended "TENDED" nil nil))
  :translate-alist '((inner-template . org-gfm-inner-template)
                     (template . org-gfm-template)
                     (paragraph . org-gfm-paragraph)
                     (strike-through . org-gfm-strike-through)
                     (example-block . org-gfm-example-block)
                     (src-block . org-gfm-src-block)
                     (table-cell . org-gfm-table-cell)
                     (table-row . org-gfm-table-row)
                     (table . org-gfm-table)
                     (footnote-reference . org-gfm-footnote-reference)))

;;; Transcode Functions

;;;; Paragraph

(defun org-gfm-paragraph (paragraph contents info)
  "Transcode PARAGRAPH element into Github Flavoured Markdown format.
CONTENTS is the paragraph contents.  INFO is a plist used as a
communication channel."
  (unless (plist-get info :preserve-breaks)
    (setq contents (concat (mapconcat 'identity (split-string contents) " ") "\n")))
  (let ((first-object (car (org-element-contents paragraph))))
    ;; If paragraph starts with a #, protect it.
    (if (and (stringp first-object) (string-match "\\`#" first-object))
        (replace-regexp-in-string "\\`#" "\\#" contents nil t)
      contents)))

;;;; Src Block

(defun org-gfm-src-block (src-block _contents info)
  "Transcode SRC-BLOCK element into Github Flavored Markdown format.
_CONTENTS is nil.  INFO is a plist used as a communication channel.
This correctly preserves the indentation of the src-block itself (but
not indentation /within/ the block, see `org-src-preserve-indentation'
for that)."
  (let* ((lang (org-element-property :language src-block))
         (code (org-export-format-code-default src-block info))
         (ind (save-excursion
                (goto-char (org-element-property :begin src-block))
                (current-indentation))))
    (cl-flet ((indent (x) (concat (make-string ind ?\s) x)))
      (concat (indent "```") lang "\n"
              (mapconcat #'identity (mapcar #'indent (split-string code "\n" t)) "\n")
              "\n" (indent "```")))))

;;;; Example Block

(defalias 'org-gfm-example-block #'org-gfm-src-block)

;;;; Strike-Through

(defun org-gfm-strike-through (_strike-through contents _info)
  "Transcode _STRIKE-THROUGH from Org to Markdown (GFM).
CONTENTS is the text with strike-through markup.  _INFO is a plist
holding contextual information."
  (format "~~%s~~" contents))

;;;; Table-Common

(defvar org-gfm-width-cookies nil)
(defvar org-gfm-width-cookies-table nil)

(defconst org-gfm-table-left-border "|")
(defconst org-gfm-table-right-border " |")
(defconst org-gfm-table-separator " |")

(defun org-gfm-table-col-width (table column info)
  "Return width of TABLE at given COLUMN.
INFO is a plist used as communication channel.  Width of a column
is determined either by inquerying `org-gfm-width-cookies' in the column,
or by the maximum cell with in the column."
  (let ((cookie (when (hash-table-p org-gfm-width-cookies)
                  (gethash column org-gfm-width-cookies))))
    (if (and (eq table org-gfm-width-cookies-table)
             (not (eq nil cookie)))
        cookie
      (progn
        (unless (and (eq table org-gfm-width-cookies-table)
                     (hash-table-p org-gfm-width-cookies))
          (setq org-gfm-width-cookies (make-hash-table))
          (setq org-gfm-width-cookies-table table))
        (let ((max-width 0)
              (specialp (org-export-table-has-special-column-p table)))
          (org-element-map
              table
              'table-row
            (lambda (row)
              (setq max-width
                    (max (length
                          (org-export-data
                           (org-element-contents
                            (elt (if specialp (car (org-element-contents row))
                                   (org-element-contents row))
                                 column))
                           info))
                         max-width)))
            info)
          (puthash column max-width org-gfm-width-cookies))))))

(defun org-gfm-make-hline-builder (table info char)
  "Return a function to build horizontal line in TABLE with given CHAR.
INFO is a plist used as a communication channel."
  (lambda (col)
    (let ((max-width (max 3 (org-gfm-table-col-width table col info))))
      (when (< max-width 1)
        (setq max-width 1))
      (make-string max-width char))))

;;;; Table-Cell

(defun org-gfm-table-cell (table-cell contents info)
  "Transcode TABLE-CELL element from Org into GFM.
CONTENTS is content of the cell.  INFO is a plist used as a
communication channel."
  (let* ((table (org-export-get-parent-table table-cell))
         (column (cdr (org-export-table-cell-address table-cell info)))
         (width (org-gfm-table-col-width table column info))
         (left-border (if (org-export-table-cell-starts-colgroup-p table-cell info) "| " " "))
         (right-border " |")
         (data (or contents "")))
    (setq contents
          (concat data
                  (make-string (max 0 (- width (string-width data)))
                               ?\s)))
    (concat left-border contents right-border)))

;;;; Table-Row

(defun org-gfm-table-row (table-row contents info)
  "Transcode TABLE-ROW element from Org into GFM.
CONTENTS is cell contents of TABLE-ROW.  INFO is a plist used as a
communication channel."
  (let ((table (org-export-get-parent-table table-row)))
    (when (and (eq 'rule (org-element-property :type table-row))
               ;; In GFM, rule is valid only at second row.
               (eq 1 (cl-position
                      table-row
                      (org-element-map table 'table-row 'identity info))))
      (let* ((table (org-export-get-parent-table table-row))
             (build-rule (org-gfm-make-hline-builder table info ?-))
             (cols (cdr (org-export-table-dimensions table info))))
        (setq contents
              (concat org-gfm-table-left-border
                      (mapconcat (lambda (col) (funcall build-rule col))
                                 (number-sequence 0 (- cols 1))
                                 org-gfm-table-separator)
                      org-gfm-table-right-border))))
    contents))

;;;; Table

(defun org-gfm-table (table contents info)
  "Transcode TABLE element into Github Flavored Markdown table.
CONTENTS is the contents of the table.  INFO is a plist holding
contextual information."
  (let* ((rows (org-element-map table 'table-row 'identity info))
         (no-header (or (<= (length rows) 1)))
         (cols (cdr (org-export-table-dimensions table info)))
         (build-dummy-header
          (lambda ()
            (let ((build-empty-cell (org-gfm-make-hline-builder table info ?\s))
                  (build-rule (org-gfm-make-hline-builder table info ?-))
                  (columns (number-sequence 0 (- cols 1))))
              (concat org-gfm-table-left-border
                      (mapconcat (lambda (col) (funcall build-empty-cell col))
                                 columns
                                 org-gfm-table-separator)
                      org-gfm-table-right-border "\n" org-gfm-table-left-border
                      (mapconcat (lambda (col) (funcall build-rule col))
                                 columns
                                 org-gfm-table-separator)
                      org-gfm-table-right-border "\n")))))
    (concat (and no-header (funcall build-dummy-header))
            (replace-regexp-in-string "\n\n" "\n" contents))))

;;;; Table of contents

(defun org-gfm-format-toc (headline info)
  "Return an appropriate table of contents entry for HEADLINE."
  (let* ((title (org-export-data
                 (org-export-get-alt-title headline info) info))
         (level (1- (org-element-property :level headline)))
         (indent (concat (make-string (* level 2) ? )))
         (anchor (or (org-element-property :CUSTOM_ID headline)
                     (org-export-get-reference headline info))))
    (concat indent "- [" title "]" "(#" anchor ")")))

;;;; Footnotes

(defun org-gfm-footnote-reference (footnote-reference _contents info)
  "Transcode a FOOTNOTE-REFERENCE element into GFM format.
_CONTENTS is nil.  INFO is a plist holding contextual information."
  (format "[^%d]" (org-export-get-footnote-number footnote-reference info)))

(defun org-gfm-footnote-section (info)
  "Format the footnote section.
INFO is a plist used as a communication channel."
  (and-let* ((fn-alist (org-export-collect-footnote-definitions info)))
    (format "%s\n"
            (mapconcat (pcase-lambda (`(,n ,_type ,def))
                         (format "[^%d]: %s" n (org-trim (org-export-data def info))))
                       fn-alist
                       "\n\n"))))

;;;; YAML Front Matter

(defun org-gfm--build-yaml (info)
  "Build YAML front matter string from INFO plist.
Returns nil if no fields have values."
  (when-let* ((lines (seq-keep
                      (lambda (f)
                        (when-let* ((field (plist-get info f))
                                    (val (pcase f
                                           (:title          (lambda (x) (let ((x (car x)))
                                                                     (if (string-match-p ":" x)
                                                                         (concat "\"" (string-trim x "\"" "\"") "\"")
                                                                       x))))
                                           (:date           #'car)
                                           (:tags           (lambda (x) (mapconcat #'identity x " ")))
                                           (:last-modified  #'identity)
                                           (:og-description #'identity)
                                           (:tended         #'identity)
                                           (:atom-id        #'identity)
                                           (:pub            #'identity))))
                          (format "%s: %s"
                                  (string-trim (pp-to-string f) ":" "\n")
                                  (funcall val field))))
                      '(:title :date :last-modified :tags :og-description :tended :atom-id :pub))))
    (concat "---\n" (mapconcat #'identity lines "\n") "\n---\n\n")))

;;;; Template

(defun org-gfm-template (contents info)
  "Return complete document string after GFM conversion.
CONTENTS is the transcoded contents string.  INFO is a plist holding
export options."
  (concat (org-gfm--build-yaml info) contents))

(defun org-gfm-inner-template (contents info)
  "Return body of document after converting it to Markdown syntax.
CONTENTS is the transcoded contents string.  INFO is a plist
holding export options."
  (let* ((depth (plist-get info :with-toc))
         (headlines (and depth (org-export-collect-headlines info depth)))
         (toc-string (or (mapconcat (lambda (headline)
                                      (org-gfm-format-toc headline info))
                                    headlines "\n")
                         ""))
         (toc-tail (if headlines "\n\n" "")))
    (org-trim (concat toc-string toc-tail contents "\n" (org-gfm-footnote-section info)))))

;;; Interactive function

;;;###autoload
(defun org-gfm-export-as-markdown (&optional async subtreep visible-only)
  "Export current buffer to a Github Flavored Markdown buffer.

If narrowing is active in the current buffer, only export its
narrowed part.

If a region is active, export that region.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting buffer should be accessible
through the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

Export is done in a buffer named \"*Org GFM Export*\", which will
be displayed when `org-export-show-temporary-export-buffer' is
non-nil."
  (interactive)
  (org-export-to-buffer 'gfm "*Org GFM Export*"
    async subtreep visible-only nil nil (lambda () (text-mode))))

;;;###autoload
(defun org-gfm-convert-region-to-md ()
  "Convert the region to Github Flavored Markdown.
This can be used in any buffer, this function assume that the
current region has org-mode syntax.  For example, you can write
an itemized list in org-mode syntax in a Markdown buffer and use
this command to convert it."
  (interactive)
  (org-export-replace-region-by 'gfm))

;;;###autoload
(defun org-gfm-export-to-markdown (&optional async subtreep visible-only)
  "Export current buffer to a Github Flavored Markdown file.

If narrowing is active in the current buffer, only export its
narrowed part.

If a region is active, export that region.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting file should be accessible through
the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

Return output file's name."
  (interactive)
  (let ((outfile (org-export-output-file-name ".md" subtreep)))
    (org-export-to-file 'gfm outfile async subtreep visible-only)))

;;;###autoload
(defun org-gfm-publish-to-gfm (plist filename pub-dir)
  "Publish an org file to Markdown.
FILENAME is the filename of the Org file to be published.  PLIST
is the property list for the given project.  PUB-DIR is the
publishing directory.
Return output file name."
  (org-publish-org-to 'gfm filename ".md" plist pub-dir))

(provide 'ox-gfm)
;;; ox-gfm.el ends here
