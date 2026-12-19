;;; lispm-writingwell-render.el --- Live preview renderer for WritingWell -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writingwell
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Live right-pane rendering for Org, Markdown, and LaTeX buffers in
;; `lispm-writingwell'.  Uses built-in `ox-html' and `shr' for Org,
;; async `pandoc' (when available) with pure-Elisp HTML fallbacks for
;; Markdown and LaTeX.

;;; Code:

(require 'cl-lib)
(require 'ox-html)
(require 'shr)
(require 'subr-x)
(require 'lispm-writingwell-model)

(defcustom lispm-writingwell-pandoc-program "pandoc"
  "Executable name or path of pandoc for Markdown/LaTeX HTML rendering."
  :type 'string
  :group 'lispm-writingwell)

(defcustom lispm-writingwell-prefer-pandoc t
  "When non-nil, use `pandoc' asynchronously for Markdown and LaTeX preview."
  :type 'boolean
  :group 'lispm-writingwell)

(defvar-local lispm-writingwell-render--process nil
  "Active async rendering process for this preview buffer.")

(define-derived-mode lispm-writingwell-preview-mode special-mode "WW-Preview"
  "Major mode for the WritingWell live rendered preview buffer."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local buffer-read-only t))

;;; HTML escaping and pure-Elisp fallbacks

(defun lispm-writingwell-render--escape-html (text)
  "Escape HTML special characters in TEXT."
  (let ((s (or text "")))
    (setq s (replace-regexp-in-string "&" "&amp;" s t t))
    (setq s (replace-regexp-in-string "<" "&lt;" s t t))
    (setq s (replace-regexp-in-string ">" "&gt;" s t t))
    s))

(defun lispm-writingwell-render--inline-markdown (line)
  "Convert inline Markdown syntax in escaped LINE to HTML."
  (let ((s (lispm-writingwell-render--escape-html line)))
    (setq s (replace-regexp-in-string "`\\([^`\n]+\\)`" "<code>\\1</code>" s))
    (setq s (replace-regexp-in-string "\\*\\*\\([^*\n]+\\)\\*\\*" "<strong>\\1</strong>" s))
    (setq s (replace-regexp-in-string "\\*\\([^*\n]+\\)\\*" "<em>\\1</em>" s))
    (setq s (replace-regexp-in-string
             "\\[\\([^]\n]+\\)\\](\\([^)\n]+\\))" "<a href=\"\\2\">\\1</a>" s))
    s))

(defun lispm-writingwell-render-markdown-to-html (text)
  "Convert Markdown TEXT to simple HTML using pure Emacs Lisp."
  (let ((lines (split-string (or text "") "\n"))
        (out nil)
        (in-code nil)
        (in-list nil))
    (dolist (line lines)
      (cond
       ((string-prefix-p "```" (string-trim-left line))
        (if in-code
            (progn (push "</code></pre>" out) (setq in-code nil))
          (when in-list (push "</ul>" out) (setq in-list nil))
          (push "<pre><code>" out)
          (setq in-code t)))
       (in-code
        (push (concat (lispm-writingwell-render--escape-html line) "\n") out))
       ((string-match "^\\(#\\{1,6\\}\\)[ \t]+\\(.*\\)$" line)
        (when in-list (push "</ul>" out) (setq in-list nil))
        (let ((lvl (length (match-string 1 line)))
              (body (lispm-writingwell-render--inline-markdown (match-string 2 line))))
          (push (format "<h%d>%s</h%d>" lvl body lvl) out)))
       ((string-match "^[ \t]*[-*+][ \t]+\\(.*\\)$" line)
        (unless in-list (push "<ul>" out) (setq in-list t))
        (push (format "<li>%s</li>"
                      (lispm-writingwell-render--inline-markdown (match-string 1 line)))
              out))
       ((string-match "^>[ \t]?\\(.*\\)$" line)
        (when in-list (push "</ul>" out) (setq in-list nil))
        (push (format "<blockquote><p>%s</p></blockquote>"
                      (lispm-writingwell-render--inline-markdown (match-string 1 line)))
              out))
       ((string-empty-p (string-trim line))
        (when in-list (push "</ul>" out) (setq in-list nil)))
       (t
        (when in-list (push "</ul>" out) (setq in-list nil))
        (push (format "<p>%s</p>" (lispm-writingwell-render--inline-markdown line)) out))))
    (when in-code (push "</code></pre>" out))
    (when in-list (push "</ul>" out))
    (mapconcat #'identity (nreverse out) "\n")))

(defun lispm-writingwell-render-latex-to-html (text)
  "Convert LaTeX TEXT to readable HTML using pure Emacs Lisp."
  (let ((body (or text "")))
    (save-match-data
      (when (string-match "\\\\begin{document}" body)
        (setq body (substring body (match-end 0))))
      (when (string-match "\\\\end{document}" body)
        (setq body (substring body 0 (match-beginning 0))))
      (setq body (replace-regexp-in-string "^%.*$" "" body))
      (setq body (lispm-writingwell-render--escape-html body))
      (setq body (replace-regexp-in-string "\\\\title{\\([^}]+\\)}" "<h1>\\1</h1>" body))
      (setq body (replace-regexp-in-string "\\\\section\\*?{\\([^}]+\\)}" "<h2>\\1</h2>" body))
      (setq body (replace-regexp-in-string "\\\\subsection\\*?{\\([^}]+\\)}" "<h3>\\1</h3>" body))
      (setq body (replace-regexp-in-string "\\\\subsubsection\\*?{\\([^}]+\\)}" "<h4>\\1</h4>" body))
      (setq body (replace-regexp-in-string "\\\\textbf{\\([^}]+\\)}" "<strong>\\1</strong>" body))
      (setq body (replace-regexp-in-string "\\\\\\(emph\\|textit\\){\\([^}]+\\)}" "<em>\\2</em>" body))
      (setq body (replace-regexp-in-string "\\\\texttt{\\([^}]+\\)}" "<code>\\1</code>" body))
      (setq body (replace-regexp-in-string "\\\\begin{itemize}" "<ul>" body))
      (setq body (replace-regexp-in-string "\\\\end{itemize}" "</ul>" body))
      (setq body (replace-regexp-in-string "\\\\begin{enumerate}" "<ol>" body))
      (setq body (replace-regexp-in-string "\\\\end{enumerate}" "</ol>" body))
      (setq body (replace-regexp-in-string "\\\\item[ \t]+\\([^\n]+\\)" "<li>\\1</li>" body))
      (setq body (replace-regexp-in-string "\\$\\$\\([^$]+\\)\\$\\$" "<blockquote><code>\\1</code></blockquote>" body))
      (setq body (replace-regexp-in-string "\\$\\([^$\n]+\\)\\$" "<code>\\1</code>" body))
      (setq body (replace-regexp-in-string "\\\\maketitle" "" body))
      (let ((paragraphs (split-string (string-trim body) "\n[ \t]*\n+" t)))
        (mapconcat
         (lambda (p)
           (let ((trimmed (string-trim p)))
             (if (string-match-p "\\`<\\(h[1-6]\\|ul\\|ol\\|blockquote\\)" trimmed)
                 trimmed
               (format "<p>%s</p>" trimmed))))
         paragraphs
         "\n")))))

(defun lispm-writingwell-render-org-to-html (text)
  "Convert Org TEXT to HTML via `ox-html' with plain fallback."
  (condition-case _err
      (let ((org-export-show-temporary-export-buffer nil)
            (org-export-use-babel nil))
        (or (org-export-string-as
             (or text "") 'html t
             '(:with-toc nil :section-numbers nil :with-author nil :with-date nil))
            ""))
    (error
     (format "<pre>%s</pre>" (lispm-writingwell-render--escape-html text)))))

;;; Preview buffer insertion

(defun lispm-writingwell-render--format-label (format)
  "Return human-readable display label for FORMAT."
  (pcase format
    ('org "Org")
    ('markdown "Markdown")
    ('latex "LaTeX")
    (_ (format "%s" format))))

(defun lispm-writingwell-render--apply-html (preview-buf html format)
  "Render HTML into PREVIEW-BUF using `shr' and update its header for FORMAT."
  (when (buffer-live-p preview-buf)
    (let* ((win (get-buffer-window preview-buf t))
           (prev-start (and win (window-start win)))
           (width (if win (max 40 (- (window-body-width win) 2)) 76)))
      (with-current-buffer preview-buf
        (unless (derived-mode-p 'lispm-writingwell-preview-mode)
          (lispm-writingwell-preview-mode))
        (let ((inhibit-read-only t)
              (shr-width width)
              (shr-max-width width)
              (shr-use-fonts (and (not noninteractive) shr-use-fonts)))
          (erase-buffer)
          (if (and (fboundp 'libxml-parse-html-region)
                   (not (string-empty-p (string-trim (or html "")))))
              (let ((dom (with-temp-buffer
                           (insert html)
                           (libxml-parse-html-region (point-min) (point-max)))))
                (shr-insert-document dom))
            (insert (or html "")))
          (goto-char (point-min))
          (setq-local header-line-format
                      (format " WritingWell Preview [%s]"
                              (lispm-writingwell-render--format-label format)))))
      (when (and win (window-live-p win) prev-start)
        (set-window-start win (min prev-start (with-current-buffer preview-buf (point-max))) t)))))

;;; Async pandoc + dispatcher

(defun lispm-writingwell-render-cancel (preview-buf)
  "Cancel any active async render process owned by PREVIEW-BUF."
  (when (buffer-live-p preview-buf)
    (with-current-buffer preview-buf
      (when (and (processp lispm-writingwell-render--process)
                 (process-live-p lispm-writingwell-render--process))
        (delete-process lispm-writingwell-render--process))
      (setq lispm-writingwell-render--process nil))))

(defun lispm-writingwell-render--pandoc-async (preview-buf text format)
  "Run pandoc asynchronously on TEXT in FORMAT and update PREVIEW-BUF."
  (lispm-writingwell-render-cancel preview-buf)
  (let* ((from-arg (if (eq format 'latex) "latex" "markdown"))
         (out-buf (generate-new-buffer " *lispm-writingwell-pandoc*"))
         (proc (make-process
                :name "lispm-writingwell-pandoc"
                :buffer out-buf
                :command (list lispm-writingwell-pandoc-program
                               "-f" from-arg "-t" "html")
                :connection-type 'pipe
                :noquery t
                :sentinel
                (lambda (p _event)
                  (when (memq (process-status p) '(exit signal))
                    (let ((code (process-exit-status p))
                          (html ""))
                      (unwind-protect
                          (when (buffer-live-p out-buf)
                            (with-current-buffer out-buf
                              (setq html (buffer-string))))
                        (when (buffer-live-p out-buf)
                          (kill-buffer out-buf)))
                      (when (buffer-live-p preview-buf)
                        (with-current-buffer preview-buf
                          (when (eq lispm-writingwell-render--process p)
                            (setq lispm-writingwell-render--process nil)))
                        (if (= code 0)
                            (lispm-writingwell-render--apply-html preview-buf html format)
                          (let ((fallback (if (eq format 'latex)
                                              (lispm-writingwell-render-latex-to-html text)
                                            (lispm-writingwell-render-markdown-to-html text))))
                            (lispm-writingwell-render--apply-html
                             preview-buf fallback format))))))))))
    (with-current-buffer preview-buf
      (setq lispm-writingwell-render--process proc))
    (process-send-string proc (encode-coding-string (or text "") 'utf-8))
    (process-send-eof proc)
    proc))

(defun lispm-writingwell-render-update (preview-buf text format)
  "Render TEXT in FORMAT (`org', `markdown', or `latex') into PREVIEW-BUF."
  (when (buffer-live-p preview-buf)
    (pcase format
      ('org
       (lispm-writingwell-render-cancel preview-buf)
       (lispm-writingwell-render--apply-html
        preview-buf (lispm-writingwell-render-org-to-html text) 'org))
      ((or 'markdown 'latex)
       (if (and lispm-writingwell-prefer-pandoc
                (executable-find lispm-writingwell-pandoc-program))
           (lispm-writingwell-render--pandoc-async preview-buf text format)
         (lispm-writingwell-render-cancel preview-buf)
         (let ((html (if (eq format 'latex)
                         (lispm-writingwell-render-latex-to-html text)
                       (lispm-writingwell-render-markdown-to-html text))))
           (lispm-writingwell-render--apply-html preview-buf html format))))
      (_
       (lispm-writingwell-render--apply-html
        preview-buf (lispm-writingwell-render--escape-html text) format)))))

(provide 'lispm-writingwell-render)
;;; lispm-writingwell-render.el ends here
