;;; lispm-writtingwell.el --- Real-time AI writing studio for Org, Markdown, and LaTeX -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1") (lispm-sdk "0.29.0"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; WritingWell (`lispm-writtingwell') is a 3-pane Emacs writing environment:
;;
;;   +-------------------------+---------------------------+
;;   | AI Suggestions (top-L)  |                           |
;;   +-------------------------+   Live Preview (right)    |
;;   | Writing Editor (bot-L)  |   Org / Markdown / LaTeX  |
;;   +-------------------------+---------------------------+
;;
;; - Automatically detects and switches syntax mode between Org, Markdown,
;;   and LaTeX as you write.
;; - Asynchronously analyzes each completed sentence using deterministic
;;   S-expression AI responses to minimize token usage.
;; - Marks lexical/word errors in red (click to see correct words and
;;   definitions in the top-left pane), syntax/grammar errors in yellow
;;   (click to see grammar notes and rewrites), and allows clicking any
;;   unmarked word to inspect context-aware synonyms.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)
(require 'lispm-writtingwell-model)
(require 'lispm-writtingwell-ai)
(require 'lispm-writtingwell-render)
(require 'lispm-writtingwell-ui)

(defgroup lispm-writtingwell nil
  "Real-time AI writing studio for Org, Markdown, and LaTeX."
  :group 'wp
  :prefix "lispm-writtingwell-")

(defcustom lispm-writtingwell-render-delay 0.35
  "Debounce seconds before updating the right-hand live preview."
  :type 'number)

(defcustom lispm-writtingwell-analyze-idle-delay 0.6
  "Idle debounce seconds before analyzing modified or in-progress sentences."
  :type 'number)

(defcustom lispm-writtingwell-auto-switch-mode t
  "When non-nil, automatically switch syntax mode based on document content."
  :type 'boolean)

(defcustom lispm-writtingwell-ignored-words-file
  (locate-user-emacs-file "lispm-writtingwell-ignored.eld")
  "File path where ignored spelling words are persisted across sessions."
  :type 'file)

(cl-defstruct (lispm-writtingwell-session
               (:constructor lispm-writtingwell-session-create))
  "Runtime state for one WritingWell editing session."
  (editor-buffer nil)
  (suggestions-buffer nil)
  (preview-buffer nil)
  (review-buffer nil)
  (split nil)
  (right-tab 'preview :type symbol)
  (format 'markdown :type symbol)
  (format-locked-p nil :type boolean)
  (analysis-cache (make-hash-table :test #'equal))
  (synonym-cache (make-hash-table :test #'equal))
  (inflight-analyses (make-hash-table :test #'equal))
  (inflight-doc-analysis nil)
  (inflight-synonym nil)
  (doc-report nil)
  (doc-hash nil)
  (doc-analyzing-p nil :type boolean)
  (cefr-expanded-p nil :type boolean)
  (ignored-words nil :type list)
  (selection (lispm-writtingwell-selection-create :kind 'none))
  (status-error nil)
  (render-timer nil)
  (analyze-timer nil))

(defvar-local lispm-writtingwell--session nil
  "Active `lispm-writtingwell-session' for the current editor buffer.")

(defvar lispm-writtingwell--switching-mode nil
  "Non-nil while switching major modes inside a WritingWell session.")

(defconst lispm-writtingwell--markdown-font-lock
  '(("^#\\{1,6\\}[ \t]+.*$" . font-lock-function-name-face)
    ("\\*\\*[^*\n]+\\*\\*" . bold)
    ("`[^`\n]+`" . font-lock-constant-face)
    ("^```.*$" . font-lock-comment-face))
  "Lightweight Markdown font-lock rules when `markdown-mode' is not installed.")

;;; Ignored words persistence

(defun lispm-writtingwell--load-ignored-words ()
  "Load persisted lowercased ignored words from disk."
  (when (and (stringp lispm-writtingwell-ignored-words-file)
             (file-readable-p lispm-writtingwell-ignored-words-file))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents lispm-writtingwell-ignored-words-file)
          (let ((data (read (current-buffer))))
            (when (listp data)
              (seq-filter #'stringp data))))
      (error nil))))

(defun lispm-writtingwell--save-ignored-words (words)
  "Persist lowercased ignored WORDS list to disk."
  (when (stringp lispm-writtingwell-ignored-words-file)
    (condition-case nil
        (let ((dir (file-name-directory lispm-writtingwell-ignored-words-file)))
          (when dir (make-directory dir t))
          (with-temp-file lispm-writtingwell-ignored-words-file
            (prin1 (delete-dups (copy-sequence words)) (current-buffer))
            (insert "\n")))
      (error nil))))

;;; Session helpers

(defun lispm-writtingwell--session-live-p (session)
  "Return non-nil if SESSION and its editor buffer are still live."
  (and (lispm-writtingwell-session-p session)
       (buffer-live-p (lispm-writtingwell-session-editor-buffer session))))

(defun lispm-writtingwell--session-loading-p (session)
  "Return non-nil if SESSION is downloading the native engine or analyzing."
  (or (lispm-writtingwell-core-loading-p)
      (and (lispm-writtingwell-session-doc-analyzing-p session)
           (null (lispm-writtingwell-session-doc-report session)))))

(defun lispm-writtingwell--session-score (session)
  "Return the latest `lispm-writtingwell-score' for SESSION, or nil."
  (when-let* ((rep (lispm-writtingwell-session-doc-report session)))
    (lispm-writtingwell-doc-report-score rep)))

(defun lispm-writtingwell--jump-to-span (session beg kind item)
  "Jump to BEG in SESSION's editor buffer and select ITEM of KIND."
  (when (lispm-writtingwell--session-live-p session)
    (let* ((ed (lispm-writtingwell-session-editor-buffer session))
           (win (get-buffer-window ed t)))
      (with-current-buffer ed
        (when (integerp beg)
          (goto-char (max (point-min) (min beg (point-max))))))
      (when (window-live-p win)
        (set-window-point win (with-current-buffer ed (point)))
        (select-window win))
      (setf (lispm-writtingwell-session-selection session)
            (if (eq kind 'logic-gap)
                (lispm-writtingwell-selection-create :kind 'logic-gap :logic-gap item)
              (lispm-writtingwell-selection-create :kind 'issue :issue item)))
      (lispm-writtingwell--refresh-suggestions session))))

(defun lispm-writtingwell--switch-right-tab (session tab)
  "Switch the right-hand pane of SESSION to TAB (`preview' or `review')."
  (when (lispm-writtingwell--session-live-p session)
    (setf (lispm-writtingwell-session-right-tab session) tab)
    (let* ((split (lispm-writtingwell-session-split session))
           (target (if (eq tab 'review)
                       (lispm-writtingwell-session-review-buffer session)
                     (lispm-writtingwell-session-preview-buffer session))))
      (when (eq tab 'review)
        (lispm-writtingwell--refresh-review session))
      (when (and split (buffer-live-p target))
        (lispm-ui-split-open split 'right target)))))

(defun lispm-writtingwell--refresh-review (session)
  "Re-render the right-hand Review pane and Preview header for SESSION."
  (when (lispm-writtingwell--session-live-p session)
    (let* ((editor-buf (lispm-writtingwell-session-editor-buffer session))
           (review-buf (lispm-writtingwell-session-review-buffer session))
           (preview-buf (lispm-writtingwell-session-preview-buffer session))
           (report (lispm-writtingwell-session-doc-report session))
           (issues (lispm-writtingwell-ui-all-issues editor-buf))
           (gaps (and (lispm-writtingwell-doc-report-p report)
                      (lispm-writtingwell-doc-report-logic-gaps report)))
           (total (+ (length issues) (length gaps)))
           (loading-p (lispm-writtingwell--session-loading-p session)))
      (lispm-writtingwell-ui-update-preview-header
       preview-buf
       (lispm-writtingwell-session-format session)
       (lispm-writtingwell--session-score session)
       total
       loading-p
       (lambda () (lispm-writtingwell--switch-right-tab session 'review)))
      (when (buffer-live-p review-buf)
        (lispm-writtingwell-ui-render-review
         review-buf editor-buf
         (list :report report
               :issues issues
               :loading-p loading-p
               :cefr-expanded-p (lispm-writtingwell-session-cefr-expanded-p session)
               :on-toggle-cefr
               (lambda ()
                 (when (lispm-writtingwell--session-live-p session)
                   (setf (lispm-writtingwell-session-cefr-expanded-p session)
                         (not (lispm-writtingwell-session-cefr-expanded-p session)))
                   (lispm-writtingwell--refresh-review session)))
               :on-switch-tab
               (lambda (tab) (lispm-writtingwell--switch-right-tab session tab))
               :on-jump-issue
               (lambda (_ed issue)
                 (lispm-writtingwell--jump-to-span
                  session (lispm-writtingwell-issue-start issue) 'issue issue))
               :on-jump-gap
               (lambda (_ed gap)
                 (lispm-writtingwell--jump-to-span
                  session (lispm-writtingwell-logic-gap-start gap) 'logic-gap gap))))))))

(defun lispm-writtingwell--ignore-word-in-session (session word)
  "Ignore spelling WORD in SESSION, persist it, and refresh overlays."
  (when (and (lispm-writtingwell--session-live-p session)
             (stringp word) (not (string-empty-p word)))
    (let ((norm (downcase (string-trim word))))
      (unless (member norm (lispm-writtingwell-session-ignored-words session))
        (push norm (lispm-writtingwell-session-ignored-words session))
        (lispm-writtingwell--save-ignored-words
         (lispm-writtingwell-session-ignored-words session)))
      (setf (lispm-writtingwell-session-selection session)
            (lispm-writtingwell-selection-create :kind 'none))
      (lispm-writtingwell--analyze-sentences session t))))

(defun lispm-writtingwell--refresh-suggestions (session)
  "Re-render the bottom-left inspector buffer for SESSION."
  (when (lispm-writtingwell--session-live-p session)
    (let ((editor-buf (lispm-writtingwell-session-editor-buffer session))
          (sug-buf (lispm-writtingwell-session-suggestions-buffer session)))
      (lispm-writtingwell-ui-render-suggestions
       sug-buf editor-buf
       (list :format (lispm-writtingwell-session-format session)
             :provider (lispm-writtingwell-ai-provider-label)
             :pending-count (hash-table-count
                             (lispm-writtingwell-session-inflight-analyses session))
             :loading-p (lispm-writtingwell--session-loading-p session)
             :score (lispm-writtingwell--session-score session)
             :selection (lispm-writtingwell-session-selection session)
             :status-error (lispm-writtingwell-session-status-error session)
             :on-ignore (lambda (word)
                          (lispm-writtingwell--ignore-word-in-session session word))
             :on-apply (lambda ()
                         (when (lispm-writtingwell--session-live-p session)
                           (setf (lispm-writtingwell-session-selection session)
                                 (lispm-writtingwell-selection-create :kind 'none))
                           (lispm-writtingwell--refresh-suggestions session)
                           (lispm-writtingwell--refresh-review session)
                           (lispm-writtingwell--schedule-render session 0.05))))))))

(defun lispm-writtingwell--apply-major-mode (session format)
  "Switch the editor buffer of SESSION to the major mode for FORMAT."
  (let ((editor-buf (lispm-writtingwell-session-editor-buffer session)))
    (when (buffer-live-p editor-buf)
      (with-current-buffer editor-buf
        (let ((lispm-writtingwell--switching-mode t)
              (pos (point)))
          (pcase format
            ('org (unless (derived-mode-p 'org-mode) (org-mode)))
            ('latex (unless (derived-mode-p 'latex-mode) (latex-mode)))
            ('markdown
             (cond
              ((fboundp 'markdown-mode)
               (unless (derived-mode-p 'markdown-mode)
                 (funcall #'markdown-mode)))
              (t
               (unless (derived-mode-p 'text-mode) (text-mode))
               (font-lock-add-keywords nil lispm-writtingwell--markdown-font-lock)
               (font-lock-flush)))))
          (setq-local lispm-writtingwell--session session)
          (lispm-writtingwell-edit-mode 1)
          (goto-char (min pos (point-max))))))))

(defun lispm-writtingwell--sync-format (session &optional force-mode)
  "Detect document syntax for SESSION and switch mode if changed.
When FORCE-MODE is non-nil, ensure the major mode matches even if unchanged."
  (when (lispm-writtingwell--session-live-p session)
    (with-current-buffer (lispm-writtingwell-session-editor-buffer session)
      (let* ((current (lispm-writtingwell-session-format session))
             (detected (if (or (lispm-writtingwell-session-format-locked-p session)
                               (not lispm-writtingwell-auto-switch-mode))
                           current
                         (lispm-writtingwell-detect-format
                          (buffer-string) (buffer-file-name) current))))
        (when (or force-mode (not (eq detected current)))
          (setf (lispm-writtingwell-session-format session) detected)
          (lispm-writtingwell--apply-major-mode session detected)
          (lispm-writtingwell--refresh-suggestions session))))))

;;; Async sentence analysis pipeline

(defun lispm-writtingwell--prune-stale-overlays (editor-buf active-hashes)
  "Remove overlays in EDITOR-BUF whose sentence hash is not in ACTIVE-HASHES."
  (lispm-writtingwell-ui-prune-overlays editor-buf active-hashes))

(defun lispm-writtingwell--reapply-cached-issues (editor-buf sentence raw-issues &optional ignored-words)
  "Locate RAW-ISSUES inside SENTENCE (filtering IGNORED-WORDS) in EDITOR-BUF."
  (let* ((filtered (lispm-writtingwell-filter-ignored raw-issues ignored-words))
         (located (lispm-writtingwell-locate-issues sentence filtered)))
    (lispm-writtingwell-ui-apply-sentence-issues
     editor-buf (lispm-writtingwell-sentence-hash sentence) located)))

(defun lispm-writtingwell--analyze-document-async (session text)
  "Dispatch whole-document analysis on TEXT in SESSION for score and logic gaps."
  (let ((doc-hash (secure-hash 'sha1 (or text ""))))
    (when (and (not (string-empty-p (string-trim (or text ""))))
               (not (equal doc-hash (lispm-writtingwell-session-doc-hash session))))
      (when-let* ((old (lispm-writtingwell-session-inflight-doc-analysis session)))
        (lispm-writtingwell-ai-cancel old)
        (setf (lispm-writtingwell-session-inflight-doc-analysis session) nil))
      (setf (lispm-writtingwell-session-doc-analyzing-p session) t)
      (let* ((editor-buf (lispm-writtingwell-session-editor-buffer session))
             (format (lispm-writtingwell-session-format session))
             (handle
              (lispm-writtingwell-ai-analyze-document
               text format
               (lambda (status result)
                 (setf (lispm-writtingwell-session-inflight-doc-analysis session) nil
                       (lispm-writtingwell-session-doc-analyzing-p session) nil)
                 (when (lispm-writtingwell--session-live-p session)
                   (when (eq status :ok)
                     (setf (lispm-writtingwell-session-doc-hash session) doc-hash
                           (lispm-writtingwell-session-doc-report session) result)
                     (lispm-writtingwell-ui-apply-logic-gaps
                      editor-buf
                      (lispm-writtingwell-doc-report-logic-gaps result)))
                   (lispm-writtingwell--refresh-suggestions session)
                   (lispm-writtingwell--refresh-review session))))))
        (setf (lispm-writtingwell-session-inflight-doc-analysis session) handle)))))

(defun lispm-writtingwell--analyze-sentence-async (session sentence)
  "Dispatch async AI analysis for SENTENCE in SESSION."
  (let* ((hash (lispm-writtingwell-sentence-hash sentence))
         (inflight (lispm-writtingwell-session-inflight-analyses session))
         (cache (lispm-writtingwell-session-analysis-cache session))
         (editor-buf (lispm-writtingwell-session-editor-buffer session))
         (format (lispm-writtingwell-session-format session)))
    (unless (gethash hash inflight)
      (let ((handle
             (lispm-writtingwell-ai-analyze-sentence
              sentence format
              (lambda (status result)
                (remhash hash inflight)
                (when (lispm-writtingwell--session-live-p session)
                  (if (eq status :ok)
                      (progn
                        (puthash hash result cache)
                        (setf (lispm-writtingwell-session-status-error session) nil)
                        (with-current-buffer editor-buf
                          (let ((current-s
                                 (seq-find
                                  (lambda (s)
                                    (equal (lispm-writtingwell-sentence-hash s) hash))
                                  (lispm-writtingwell-split-sentences (buffer-string)))))
                            (when current-s
                              (lispm-writtingwell--reapply-cached-issues
                               editor-buf current-s result
                               (lispm-writtingwell-session-ignored-words session))))))
                    (setf (lispm-writtingwell-session-status-error session) result))
                  (lispm-writtingwell--refresh-suggestions session)
                  (lispm-writtingwell--refresh-review session))))))
        (when handle
          (puthash hash handle inflight))
        (lispm-writtingwell--refresh-suggestions session)))))

(defun lispm-writtingwell--analyze-sentences (session &optional include-incomplete)
  "Analyze sentences in SESSION's editor buffer.
By default analyzes only completed sentences; when INCLUDE-INCOMPLETE
is non-nil, analyzes every sentence."
  (when (lispm-writtingwell--session-live-p session)
    (let* ((editor-buf (lispm-writtingwell-session-editor-buffer session))
           (text (with-current-buffer editor-buf (buffer-string)))
           (sentences (lispm-writtingwell-split-sentences text))
           (active-hashes (mapcar #'lispm-writtingwell-sentence-hash sentences))
           (cache (lispm-writtingwell-session-analysis-cache session)))
      (lispm-writtingwell--prune-stale-overlays editor-buf (cons 'logic-gaps active-hashes))
      (dolist (sentence sentences)
        (when (or include-incomplete
                  (lispm-writtingwell-sentence-complete-p sentence))
          (let* ((hash (lispm-writtingwell-sentence-hash sentence))
                 (cached (gethash hash cache :miss)))
            (if (not (eq cached :miss))
                (lispm-writtingwell--reapply-cached-issues
                 editor-buf sentence cached
                 (lispm-writtingwell-session-ignored-words session))
              (lispm-writtingwell--analyze-sentence-async session sentence)))))
      (lispm-writtingwell--analyze-document-async session text)
      (lispm-writtingwell--refresh-suggestions session)
      (lispm-writtingwell--refresh-review session))))

;;; Debounced schedulers and edit hooks

(defun lispm-writtingwell--schedule-render (session delay)
  "Schedule preview render for SESSION after DELAY seconds."
  (when-let* ((old (lispm-writtingwell-session-render-timer session)))
    (cancel-timer old))
  (setf (lispm-writtingwell-session-render-timer session)
        (run-with-timer
         delay nil
         (lambda ()
           (when (lispm-writtingwell--session-live-p session)
             (setf (lispm-writtingwell-session-render-timer session) nil)
             (lispm-writtingwell--sync-format session)
             (let ((text (with-current-buffer
                             (lispm-writtingwell-session-editor-buffer session)
                           (buffer-string))))
               (lispm-writtingwell-render-update
                (lispm-writtingwell-session-preview-buffer session)
                text
                (lispm-writtingwell-session-format session))))))))

(defun lispm-writtingwell--schedule-analyze (session delay &optional include-incomplete)
  "Schedule sentence analysis for SESSION after DELAY seconds.
When INCLUDE-INCOMPLETE is non-nil, also analyze in-progress sentences."
  (when-let* ((old (lispm-writtingwell-session-analyze-timer session)))
    (cancel-timer old))
  (setf (lispm-writtingwell-session-analyze-timer session)
        (run-with-timer
         delay nil
         (lambda ()
           (when (lispm-writtingwell--session-live-p session)
             (setf (lispm-writtingwell-session-analyze-timer session) nil)
             (lispm-writtingwell--analyze-sentences session include-incomplete))))))

(defun lispm-writtingwell--sentence-terminator-p (str)
  "Return non-nil if STR contains sentence-ending punctuation or newline."
  (and (stringp str)
       (string-match-p "[.!?。！？\n]" str)))

(defun lispm-writtingwell--after-change (beg end _old-len)
  "Handle buffer edits between BEG and END in a WritingWell editor buffer."
  (when (and (not lispm-writtingwell--switching-mode)
             (lispm-writtingwell--session-live-p lispm-writtingwell--session))
    (let ((session lispm-writtingwell--session)
          (inserted (if (< beg end)
                        (buffer-substring-no-properties beg end)
                      "")))
      (lispm-writtingwell--schedule-render session lispm-writtingwell-render-delay)
      (if (lispm-writtingwell--sentence-terminator-p inserted)
          (lispm-writtingwell--schedule-analyze session 0.05 nil)
        (lispm-writtingwell--schedule-analyze
         session lispm-writtingwell-analyze-idle-delay t)))))

;;; Word & issue inspection (click or keyboard)

(defun lispm-writtingwell--inspect-word (session word beg end context)
  "Show synonyms for unmarked WORD at [BEG, END) in SESSION."
  (let* ((key (downcase word))
         (cache (lispm-writtingwell-session-synonym-cache session))
         (cached (gethash key cache :miss)))
    (when-let* ((old (lispm-writtingwell-session-inflight-synonym session)))
      (lispm-writtingwell-ai-cancel old)
      (setf (lispm-writtingwell-session-inflight-synonym session) nil))
    (if (not (eq cached :miss))
        (progn
          (setf (lispm-writtingwell-session-selection session)
                (lispm-writtingwell-selection-create
                 :kind 'word :word word :start beg :end end :synonyms cached))
          (lispm-writtingwell--refresh-suggestions session))
      (setf (lispm-writtingwell-session-selection session)
            (lispm-writtingwell-selection-create
             :kind 'word :word word :start beg :end end :loading-p t))
      (lispm-writtingwell--refresh-suggestions session)
      (let ((handle
             (lispm-writtingwell-ai-fetch-synonyms
              word context
              (lambda (status result)
                (setf (lispm-writtingwell-session-inflight-synonym session) nil)
                (when (lispm-writtingwell--session-live-p session)
                  (if (eq status :ok)
                      (progn
                        (puthash key result cache)
                        (setf (lispm-writtingwell-session-selection session)
                              (lispm-writtingwell-selection-create
                               :kind 'word :word word :start beg :end end
                               :synonyms result)))
                    (setf (lispm-writtingwell-session-selection session)
                          (lispm-writtingwell-selection-create
                           :kind 'word :word word :start beg :end end
                           :error-message result)))
                  (lispm-writtingwell--refresh-suggestions session))))))
        (setf (lispm-writtingwell-session-inflight-synonym session) handle)))))

(defun lispm-writtingwell-inspect-at-point ()
  "Inspect the issue or unmarked word at point in the suggestions pane.
On a red word error, shows correct words and definition.
On a yellow syntax error, shows grammar note and rewrite.
On an unmarked word, shows synonyms."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let* ((session lispm-writtingwell--session)
         (editor-buf (lispm-writtingwell-session-editor-buffer session))
         (item (lispm-writtingwell-ui-item-at editor-buf (point))))
    (cond
     ((lispm-writtingwell-issue-p item)
      (setf (lispm-writtingwell-session-selection session)
            (lispm-writtingwell-selection-create :kind 'issue :issue item))
      (lispm-writtingwell--refresh-suggestions session))
     ((lispm-writtingwell-logic-gap-p item)
      (setf (lispm-writtingwell-session-selection session)
            (lispm-writtingwell-selection-create :kind 'logic-gap :logic-gap item))
      (lispm-writtingwell--refresh-suggestions session))
     (t
      (when-let* ((bounds (bounds-of-thing-at-point 'word)))
        (let* ((beg (car bounds))
               (end (cdr bounds))
               (word (buffer-substring-no-properties beg end))
               (context (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))
          (lispm-writtingwell--inspect-word session word beg end context)))))))

(defun lispm-writtingwell-mouse-inspect (event)
  "Move point to clicked EVENT position and inspect the word or issue there."
  (interactive "e")
  (mouse-set-point event)
  (lispm-writtingwell-inspect-at-point))

;;; Interactive commands & minor mode

(defun lispm-writtingwell-analyze-all ()
  "Analyze all sentences in the current WritingWell buffer."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (lispm-writtingwell--analyze-sentences lispm-writtingwell--session t))

(defun lispm-writtingwell-toggle-review ()
  "Toggle the right-hand pane between Live Preview and Document Review."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let* ((session lispm-writtingwell--session)
         (next (if (eq (lispm-writtingwell-session-right-tab session) 'review)
                   'preview
                 'review)))
    (lispm-writtingwell--switch-right-tab session next)))

(defun lispm-writtingwell-refresh-preview ()
  "Force an immediate re-render of the right-hand preview pane."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let ((session lispm-writtingwell--session))
    (lispm-writtingwell--sync-format session)
    (lispm-writtingwell-render-update
     (lispm-writtingwell-session-preview-buffer session)
     (buffer-string)
     (lispm-writtingwell-session-format session))
    (lispm-writtingwell--refresh-review session)))

(defun lispm-writtingwell-set-format (format)
  "Set document FORMAT to `org', `markdown', `latex', or `auto'."
  (interactive
   (list (intern (completing-read "Format: " '("auto" "org" "markdown" "latex") nil t))))
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let ((session lispm-writtingwell--session))
    (if (eq format 'auto)
        (progn
          (setf (lispm-writtingwell-session-format-locked-p session) nil)
          (lispm-writtingwell--sync-format session t))
      (unless (lispm-writtingwell-valid-format-p format)
        (user-error "Unsupported format: %S" format))
      (setf (lispm-writtingwell-session-format-locked-p session) t)
      (setf (lispm-writtingwell-session-format session) format)
      (lispm-writtingwell--apply-major-mode session format)
      (lispm-writtingwell--refresh-suggestions session))
    (lispm-writtingwell-refresh-preview)))

(defun lispm-writtingwell--teardown-session (session &optional kill-aux-buffers)
  "Cancel all timers and processes owned by SESSION.
When KILL-AUX-BUFFERS is non-nil, kill the suggestions and preview buffers."
  (when (lispm-writtingwell-session-p session)
    (when-let* ((t1 (lispm-writtingwell-session-render-timer session)))
      (cancel-timer t1)
      (setf (lispm-writtingwell-session-render-timer session) nil))
    (when-let* ((t2 (lispm-writtingwell-session-analyze-timer session)))
      (cancel-timer t2)
      (setf (lispm-writtingwell-session-analyze-timer session) nil))
    (maphash (lambda (_k handle) (lispm-writtingwell-ai-cancel handle))
             (lispm-writtingwell-session-inflight-analyses session))
    (clrhash (lispm-writtingwell-session-inflight-analyses session))
    (when-let* ((doc-h (lispm-writtingwell-session-inflight-doc-analysis session)))
      (lispm-writtingwell-ai-cancel doc-h)
      (setf (lispm-writtingwell-session-inflight-doc-analysis session) nil))
    (when-let* ((syn (lispm-writtingwell-session-inflight-synonym session)))
      (lispm-writtingwell-ai-cancel syn)
      (setf (lispm-writtingwell-session-inflight-synonym session) nil))
    (lispm-writtingwell-render-cancel
     (lispm-writtingwell-session-preview-buffer session))
    (lispm-writtingwell-ui-clear-overlays
     (lispm-writtingwell-session-editor-buffer session))
    (when kill-aux-buffers
      (when-let* ((split (lispm-writtingwell-session-split session)))
        (lispm-ui-split-dispose split)
        (setf (lispm-writtingwell-session-split session) nil))
      (dolist (buf (list (lispm-writtingwell-session-suggestions-buffer session)
                         (lispm-writtingwell-session-preview-buffer session)
                         (lispm-writtingwell-session-review-buffer session)))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(defun lispm-writtingwell--on-editor-kill ()
  "Clean up session resources when the editor buffer is killed."
  (when (and (not lispm-writtingwell--switching-mode)
             (lispm-writtingwell-session-p lispm-writtingwell--session))
    (lispm-writtingwell--teardown-session lispm-writtingwell--session nil)))

(defun lispm-writtingwell-quit ()
  "Quit the active WritingWell session and clean up auxiliary buffers."
  (interactive)
  (when (lispm-writtingwell-session-p lispm-writtingwell--session)
    (let ((session lispm-writtingwell--session))
      (lispm-writtingwell-edit-mode -1)
      (lispm-writtingwell--teardown-session session t)
      (setq-local lispm-writtingwell--session nil))))

(defvar-keymap lispm-writtingwell-edit-mode-map
  :doc "Keymap for `lispm-writtingwell-edit-mode'."
  "<mouse-1>" #'lispm-writtingwell-mouse-inspect
  "C-c w i" #'lispm-writtingwell-inspect-at-point
  "C-c w a" #'lispm-writtingwell-analyze-all
  "C-c w v" #'lispm-writtingwell-toggle-review
  "C-c w m" #'lispm-writtingwell-set-format
  "C-c w r" #'lispm-writtingwell-refresh-preview
  "C-c w q" #'lispm-writtingwell-quit)

(define-minor-mode lispm-writtingwell-edit-mode
  "Minor mode enabling real-time AI suggestions and preview in WritingWell."
  :lighter " WritingWell"
  :keymap lispm-writtingwell-edit-mode-map
  (if lispm-writtingwell-edit-mode
      (progn
        (add-hook 'after-change-functions #'lispm-writtingwell--after-change nil t)
        (add-hook 'kill-buffer-hook #'lispm-writtingwell--on-editor-kill nil t))
    (remove-hook 'after-change-functions #'lispm-writtingwell--after-change t)
    (remove-hook 'kill-buffer-hook #'lispm-writtingwell--on-editor-kill t)))

;;;###autoload
(defun lispm-writtingwell (&optional file)
  "Open WritingWell 3-pane writing studio, optionally visiting FILE.
Arranges top-left AI suggestions, bottom-left editor, and right preview."
  (interactive)
  (let* ((editor-buf
          (cond
           ((and (stringp file) (not (string-empty-p file)))
            (find-file-noselect file))
           ((and (buffer-file-name)
                 (lispm-writtingwell-detect-format "" (buffer-file-name)))
            (current-buffer))
           (t
            (get-buffer-create "*WritingWell*"))))
         (sug-buf (get-buffer-create "*WritingWell Suggestions*"))
         (preview-buf (get-buffer-create "*WritingWell Preview*"))
         (review-buf (get-buffer-create "*WritingWell Review*"))
         (session (with-current-buffer editor-buf
                    (if (lispm-writtingwell--session-live-p lispm-writtingwell--session)
                        lispm-writtingwell--session
                      (lispm-writtingwell-session-create
                       :editor-buffer editor-buf
                       :suggestions-buffer sug-buf
                       :preview-buffer preview-buf
                       :review-buffer review-buf
                       :ignored-words (lispm-writtingwell--load-ignored-words))))))
    (setf (lispm-writtingwell-session-suggestions-buffer session) sug-buf)
    (setf (lispm-writtingwell-session-preview-buffer session) preview-buf)
    (setf (lispm-writtingwell-session-review-buffer session) review-buf)
    (with-current-buffer editor-buf
      (setq-local lispm-writtingwell--session session))
    (lispm-writtingwell--sync-format session t)
    (setf (lispm-writtingwell-session-split session)
          (lispm-writtingwell-ui-setup-layout editor-buf sug-buf preview-buf))
    (with-current-buffer editor-buf
      (lispm-writtingwell-refresh-preview)
      (lispm-writtingwell--analyze-sentences session nil))
    session))

;;;###autoload
(defun lispm-writtingwell-open-file (file)
  "Open FILE in the WritingWell 3-pane writing studio."
  (interactive "fOpen file in WritingWell: ")
  (lispm-writtingwell file))

(provide 'lispm-writtingwell)
;;; lispm-writtingwell.el ends here
