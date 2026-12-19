;;; lispm-writingwell.el --- Real-time AI writing studio for Org, Markdown, and LaTeX -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writingwell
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

;; WritingWell (`lispm-writingwell') is a 3-pane Emacs writing environment:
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
(require 'lispm-writingwell-model)
(require 'lispm-writingwell-ai)
(require 'lispm-writingwell-render)
(require 'lispm-writingwell-ui)

(defgroup lispm-writingwell nil
  "Real-time AI writing studio for Org, Markdown, and LaTeX."
  :group 'wp
  :prefix "lispm-writingwell-")

(defcustom lispm-writingwell-render-delay 0.35
  "Debounce seconds before updating the right-hand live preview."
  :type 'number)

(defcustom lispm-writingwell-analyze-idle-delay 0.6
  "Idle debounce seconds before analyzing modified or in-progress sentences."
  :type 'number)

(defcustom lispm-writingwell-auto-switch-mode t
  "When non-nil, automatically switch syntax mode based on document content."
  :type 'boolean)

(defcustom lispm-writingwell-ignored-words-file
  (locate-user-emacs-file "lispm-writingwell-ignored.eld")
  "File path where ignored spelling words are persisted across sessions."
  :type 'file)

(cl-defstruct (lispm-writingwell-session
               (:constructor lispm-writingwell-session-create))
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
  (selection (lispm-writingwell-selection-create :kind 'none))
  (status-error nil)
  (render-timer nil)
  (analyze-timer nil))

(defvar-local lispm-writingwell--session nil
  "Active `lispm-writingwell-session' for the current editor buffer.")

(defvar lispm-writingwell--switching-mode nil
  "Non-nil while switching major modes inside a WritingWell session.")

(defconst lispm-writingwell--markdown-font-lock
  '(("^#\\{1,6\\}[ \t]+.*$" . font-lock-function-name-face)
    ("\\*\\*[^*\n]+\\*\\*" . bold)
    ("`[^`\n]+`" . font-lock-constant-face)
    ("^```.*$" . font-lock-comment-face))
  "Lightweight Markdown font-lock rules when `markdown-mode' is not installed.")

;;; Ignored words persistence

(defun lispm-writingwell--load-ignored-words ()
  "Load persisted lowercased ignored words from disk."
  (when (and (stringp lispm-writingwell-ignored-words-file)
             (file-readable-p lispm-writingwell-ignored-words-file))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents lispm-writingwell-ignored-words-file)
          (let ((data (read (current-buffer))))
            (when (listp data)
              (seq-filter #'stringp data))))
      (error nil))))

(defun lispm-writingwell--save-ignored-words (words)
  "Persist lowercased ignored WORDS list to disk."
  (when (stringp lispm-writingwell-ignored-words-file)
    (condition-case nil
        (let ((dir (file-name-directory lispm-writingwell-ignored-words-file)))
          (when dir (make-directory dir t))
          (with-temp-file lispm-writingwell-ignored-words-file
            (prin1 (delete-dups (copy-sequence words)) (current-buffer))
            (insert "\n")))
      (error nil))))

;;; Session helpers

(defun lispm-writingwell--session-live-p (session)
  "Return non-nil if SESSION and its editor buffer are still live."
  (and (lispm-writingwell-session-p session)
       (buffer-live-p (lispm-writingwell-session-editor-buffer session))))

(defun lispm-writingwell--session-loading-p (session)
  "Return non-nil if SESSION is downloading the native engine or analyzing."
  (or (lispm-writingwell-core-loading-p)
      (and (lispm-writingwell-session-doc-analyzing-p session)
           (null (lispm-writingwell-session-doc-report session)))))

(defun lispm-writingwell--session-score (session)
  "Return the latest `lispm-writingwell-score' for SESSION, or nil."
  (when-let* ((rep (lispm-writingwell-session-doc-report session)))
    (lispm-writingwell-doc-report-score rep)))

(defun lispm-writingwell--jump-to-span (session beg kind item)
  "Jump to BEG in SESSION's editor buffer and select ITEM of KIND."
  (when (lispm-writingwell--session-live-p session)
    (let* ((ed (lispm-writingwell-session-editor-buffer session))
           (win (get-buffer-window ed t)))
      (with-current-buffer ed
        (when (integerp beg)
          (goto-char (max (point-min) (min beg (point-max))))))
      (when (window-live-p win)
        (set-window-point win (with-current-buffer ed (point)))
        (select-window win))
      (setf (lispm-writingwell-session-selection session)
            (if (eq kind 'logic-gap)
                (lispm-writingwell-selection-create :kind 'logic-gap :logic-gap item)
              (lispm-writingwell-selection-create :kind 'issue :issue item)))
      (lispm-writingwell--refresh-suggestions session))))

(defun lispm-writingwell--switch-right-tab (session tab)
  "Switch the right-hand pane of SESSION to TAB (`preview' or `review')."
  (when (lispm-writingwell--session-live-p session)
    (setf (lispm-writingwell-session-right-tab session) tab)
    (let* ((split (lispm-writingwell-session-split session))
           (target (if (eq tab 'review)
                       (lispm-writingwell-session-review-buffer session)
                     (lispm-writingwell-session-preview-buffer session))))
      (when (eq tab 'review)
        (lispm-writingwell--refresh-review session))
      (when (and split (buffer-live-p target))
        (lispm-ui-split-open split 'right target)))))

(defun lispm-writingwell--refresh-review (session)
  "Re-render the right-hand Review pane and Preview header for SESSION."
  (when (lispm-writingwell--session-live-p session)
    (let* ((editor-buf (lispm-writingwell-session-editor-buffer session))
           (review-buf (lispm-writingwell-session-review-buffer session))
           (preview-buf (lispm-writingwell-session-preview-buffer session))
           (report (lispm-writingwell-session-doc-report session))
           (issues (lispm-writingwell-ui-all-issues editor-buf))
           (gaps (and (lispm-writingwell-doc-report-p report)
                      (lispm-writingwell-doc-report-logic-gaps report)))
           (total (+ (length issues) (length gaps)))
           (loading-p (lispm-writingwell--session-loading-p session)))
      (lispm-writingwell-ui-update-preview-header
       preview-buf
       (lispm-writingwell-session-format session)
       (lispm-writingwell--session-score session)
       total
       loading-p
       (lambda () (lispm-writingwell--switch-right-tab session 'review)))
      (when (buffer-live-p review-buf)
        (lispm-writingwell-ui-render-review
         review-buf editor-buf
         (list :report report
               :issues issues
               :loading-p loading-p
               :cefr-expanded-p (lispm-writingwell-session-cefr-expanded-p session)
               :on-toggle-cefr
               (lambda ()
                 (when (lispm-writingwell--session-live-p session)
                   (setf (lispm-writingwell-session-cefr-expanded-p session)
                         (not (lispm-writingwell-session-cefr-expanded-p session)))
                   (lispm-writingwell--refresh-review session)))
               :on-switch-tab
               (lambda (tab) (lispm-writingwell--switch-right-tab session tab))
               :on-jump-issue
               (lambda (_ed issue)
                 (lispm-writingwell--jump-to-span
                  session (lispm-writingwell-issue-start issue) 'issue issue))
               :on-jump-gap
               (lambda (_ed gap)
                 (lispm-writingwell--jump-to-span
                  session (lispm-writingwell-logic-gap-start gap) 'logic-gap gap))))))))

(defun lispm-writingwell--ignore-word-in-session (session word)
  "Ignore spelling WORD in SESSION, persist it, and refresh overlays."
  (when (and (lispm-writingwell--session-live-p session)
             (stringp word) (not (string-empty-p word)))
    (let ((norm (downcase (string-trim word))))
      (unless (member norm (lispm-writingwell-session-ignored-words session))
        (push norm (lispm-writingwell-session-ignored-words session))
        (lispm-writingwell--save-ignored-words
         (lispm-writingwell-session-ignored-words session)))
      (setf (lispm-writingwell-session-selection session)
            (lispm-writingwell-selection-create :kind 'none))
      (lispm-writingwell--analyze-sentences session t))))

(defun lispm-writingwell--refresh-suggestions (session)
  "Re-render the bottom-left inspector buffer for SESSION."
  (when (lispm-writingwell--session-live-p session)
    (let ((editor-buf (lispm-writingwell-session-editor-buffer session))
          (sug-buf (lispm-writingwell-session-suggestions-buffer session)))
      (lispm-writingwell-ui-render-suggestions
       sug-buf editor-buf
       (list :format (lispm-writingwell-session-format session)
             :provider (lispm-writingwell-ai-provider-label)
             :pending-count (hash-table-count
                             (lispm-writingwell-session-inflight-analyses session))
             :loading-p (lispm-writingwell--session-loading-p session)
             :score (lispm-writingwell--session-score session)
             :selection (lispm-writingwell-session-selection session)
             :status-error (lispm-writingwell-session-status-error session)
             :on-ignore (lambda (word)
                          (lispm-writingwell--ignore-word-in-session session word))
             :on-apply (lambda ()
                         (when (lispm-writingwell--session-live-p session)
                           (setf (lispm-writingwell-session-selection session)
                                 (lispm-writingwell-selection-create :kind 'none))
                           (lispm-writingwell--refresh-suggestions session)
                           (lispm-writingwell--refresh-review session)
                           (lispm-writingwell--schedule-render session 0.05))))))))

(defun lispm-writingwell--apply-major-mode (session format)
  "Switch the editor buffer of SESSION to the major mode for FORMAT."
  (let ((editor-buf (lispm-writingwell-session-editor-buffer session)))
    (when (buffer-live-p editor-buf)
      (with-current-buffer editor-buf
        (let ((lispm-writingwell--switching-mode t)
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
               (font-lock-add-keywords nil lispm-writingwell--markdown-font-lock)
               (font-lock-flush)))))
          (setq-local lispm-writingwell--session session)
          (lispm-writingwell-edit-mode 1)
          (goto-char (min pos (point-max))))))))

(defun lispm-writingwell--sync-format (session &optional force-mode)
  "Detect document syntax for SESSION and switch mode if changed.
When FORCE-MODE is non-nil, ensure the major mode matches even if unchanged."
  (when (lispm-writingwell--session-live-p session)
    (with-current-buffer (lispm-writingwell-session-editor-buffer session)
      (let* ((current (lispm-writingwell-session-format session))
             (detected (if (or (lispm-writingwell-session-format-locked-p session)
                               (not lispm-writingwell-auto-switch-mode))
                           current
                         (lispm-writingwell-detect-format
                          (buffer-string) (buffer-file-name) current))))
        (when (or force-mode (not (eq detected current)))
          (setf (lispm-writingwell-session-format session) detected)
          (lispm-writingwell--apply-major-mode session detected)
          (lispm-writingwell--refresh-suggestions session))))))

;;; Async sentence analysis pipeline

(defun lispm-writingwell--prune-stale-overlays (editor-buf active-hashes)
  "Remove overlays in EDITOR-BUF whose sentence hash is not in ACTIVE-HASHES."
  (lispm-writingwell-ui-prune-overlays editor-buf active-hashes))

(defun lispm-writingwell--reapply-cached-issues (editor-buf sentence raw-issues &optional ignored-words)
  "Locate RAW-ISSUES inside SENTENCE (filtering IGNORED-WORDS) in EDITOR-BUF."
  (let* ((filtered (lispm-writingwell-filter-ignored raw-issues ignored-words))
         (located (lispm-writingwell-locate-issues sentence filtered)))
    (lispm-writingwell-ui-apply-sentence-issues
     editor-buf (lispm-writingwell-sentence-hash sentence) located)))

(defun lispm-writingwell--analyze-document-async (session text)
  "Dispatch whole-document analysis on TEXT in SESSION for score and logic gaps."
  (let ((doc-hash (secure-hash 'sha1 (or text ""))))
    (when (and (not (string-empty-p (string-trim (or text ""))))
               (not (equal doc-hash (lispm-writingwell-session-doc-hash session))))
      (when-let* ((old (lispm-writingwell-session-inflight-doc-analysis session)))
        (lispm-writingwell-ai-cancel old)
        (setf (lispm-writingwell-session-inflight-doc-analysis session) nil))
      (setf (lispm-writingwell-session-doc-analyzing-p session) t)
      (let* ((editor-buf (lispm-writingwell-session-editor-buffer session))
             (format (lispm-writingwell-session-format session))
             (handle
              (lispm-writingwell-ai-analyze-document
               text format
               (lambda (status result)
                 (setf (lispm-writingwell-session-inflight-doc-analysis session) nil
                       (lispm-writingwell-session-doc-analyzing-p session) nil)
                 (when (lispm-writingwell--session-live-p session)
                   (when (eq status :ok)
                     (setf (lispm-writingwell-session-doc-hash session) doc-hash
                           (lispm-writingwell-session-doc-report session) result)
                     (lispm-writingwell-ui-apply-logic-gaps
                      editor-buf
                      (lispm-writingwell-doc-report-logic-gaps result)))
                   (lispm-writingwell--refresh-suggestions session)
                   (lispm-writingwell--refresh-review session))))))
        (setf (lispm-writingwell-session-inflight-doc-analysis session) handle)))))

(defun lispm-writingwell--analyze-sentence-async (session sentence)
  "Dispatch async AI analysis for SENTENCE in SESSION."
  (let* ((hash (lispm-writingwell-sentence-hash sentence))
         (inflight (lispm-writingwell-session-inflight-analyses session))
         (cache (lispm-writingwell-session-analysis-cache session))
         (editor-buf (lispm-writingwell-session-editor-buffer session))
         (format (lispm-writingwell-session-format session)))
    (unless (gethash hash inflight)
      (let ((handle
             (lispm-writingwell-ai-analyze-sentence
              sentence format
              (lambda (status result)
                (remhash hash inflight)
                (when (lispm-writingwell--session-live-p session)
                  (if (eq status :ok)
                      (progn
                        (puthash hash result cache)
                        (setf (lispm-writingwell-session-status-error session) nil)
                        (with-current-buffer editor-buf
                          (let ((current-s
                                 (seq-find
                                  (lambda (s)
                                    (equal (lispm-writingwell-sentence-hash s) hash))
                                  (lispm-writingwell-split-sentences (buffer-string)))))
                            (when current-s
                              (lispm-writingwell--reapply-cached-issues
                               editor-buf current-s result
                               (lispm-writingwell-session-ignored-words session))))))
                    (setf (lispm-writingwell-session-status-error session) result))
                  (lispm-writingwell--refresh-suggestions session)
                  (lispm-writingwell--refresh-review session))))))
        (when handle
          (puthash hash handle inflight))
        (lispm-writingwell--refresh-suggestions session)))))

(defun lispm-writingwell--analyze-sentences (session &optional include-incomplete)
  "Analyze sentences in SESSION's editor buffer.
By default analyzes only completed sentences; when INCLUDE-INCOMPLETE
is non-nil, analyzes every sentence."
  (when (lispm-writingwell--session-live-p session)
    (let* ((editor-buf (lispm-writingwell-session-editor-buffer session))
           (text (with-current-buffer editor-buf (buffer-string)))
           (sentences (lispm-writingwell-split-sentences text))
           (active-hashes (mapcar #'lispm-writingwell-sentence-hash sentences))
           (cache (lispm-writingwell-session-analysis-cache session)))
      (lispm-writingwell--prune-stale-overlays editor-buf (cons 'logic-gaps active-hashes))
      (dolist (sentence sentences)
        (when (or include-incomplete
                  (lispm-writingwell-sentence-complete-p sentence))
          (let* ((hash (lispm-writingwell-sentence-hash sentence))
                 (cached (gethash hash cache :miss)))
            (if (not (eq cached :miss))
                (lispm-writingwell--reapply-cached-issues
                 editor-buf sentence cached
                 (lispm-writingwell-session-ignored-words session))
              (lispm-writingwell--analyze-sentence-async session sentence)))))
      (lispm-writingwell--analyze-document-async session text)
      (lispm-writingwell--refresh-suggestions session)
      (lispm-writingwell--refresh-review session))))

;;; Debounced schedulers and edit hooks

(defun lispm-writingwell--schedule-render (session delay)
  "Schedule preview render for SESSION after DELAY seconds."
  (when-let* ((old (lispm-writingwell-session-render-timer session)))
    (cancel-timer old))
  (setf (lispm-writingwell-session-render-timer session)
        (run-with-timer
         delay nil
         (lambda ()
           (when (lispm-writingwell--session-live-p session)
             (setf (lispm-writingwell-session-render-timer session) nil)
             (lispm-writingwell--sync-format session)
             (let ((text (with-current-buffer
                             (lispm-writingwell-session-editor-buffer session)
                           (buffer-string))))
               (lispm-writingwell-render-update
                (lispm-writingwell-session-preview-buffer session)
                text
                (lispm-writingwell-session-format session))))))))

(defun lispm-writingwell--schedule-analyze (session delay &optional include-incomplete)
  "Schedule sentence analysis for SESSION after DELAY seconds.
When INCLUDE-INCOMPLETE is non-nil, also analyze in-progress sentences."
  (when-let* ((old (lispm-writingwell-session-analyze-timer session)))
    (cancel-timer old))
  (setf (lispm-writingwell-session-analyze-timer session)
        (run-with-timer
         delay nil
         (lambda ()
           (when (lispm-writingwell--session-live-p session)
             (setf (lispm-writingwell-session-analyze-timer session) nil)
             (lispm-writingwell--analyze-sentences session include-incomplete))))))

(defun lispm-writingwell--sentence-terminator-p (str)
  "Return non-nil if STR contains sentence-ending punctuation or newline."
  (and (stringp str)
       (string-match-p "[.!?。！？\n]" str)))

(defun lispm-writingwell--after-change (beg end _old-len)
  "Handle buffer edits between BEG and END in a WritingWell editor buffer."
  (when (and (not lispm-writingwell--switching-mode)
             (lispm-writingwell--session-live-p lispm-writingwell--session))
    (let ((session lispm-writingwell--session)
          (inserted (if (< beg end)
                        (buffer-substring-no-properties beg end)
                      "")))
      (lispm-writingwell--schedule-render session lispm-writingwell-render-delay)
      (if (lispm-writingwell--sentence-terminator-p inserted)
          (lispm-writingwell--schedule-analyze session 0.05 nil)
        (lispm-writingwell--schedule-analyze
         session lispm-writingwell-analyze-idle-delay t)))))

;;; Word & issue inspection (click or keyboard)

(defun lispm-writingwell--inspect-word (session word beg end context)
  "Show synonyms for unmarked WORD at [BEG, END) in SESSION."
  (let* ((key (downcase word))
         (cache (lispm-writingwell-session-synonym-cache session))
         (cached (gethash key cache :miss)))
    (when-let* ((old (lispm-writingwell-session-inflight-synonym session)))
      (lispm-writingwell-ai-cancel old)
      (setf (lispm-writingwell-session-inflight-synonym session) nil))
    (if (not (eq cached :miss))
        (progn
          (setf (lispm-writingwell-session-selection session)
                (lispm-writingwell-selection-create
                 :kind 'word :word word :start beg :end end :synonyms cached))
          (lispm-writingwell--refresh-suggestions session))
      (setf (lispm-writingwell-session-selection session)
            (lispm-writingwell-selection-create
             :kind 'word :word word :start beg :end end :loading-p t))
      (lispm-writingwell--refresh-suggestions session)
      (let ((handle
             (lispm-writingwell-ai-fetch-synonyms
              word context
              (lambda (status result)
                (setf (lispm-writingwell-session-inflight-synonym session) nil)
                (when (lispm-writingwell--session-live-p session)
                  (if (eq status :ok)
                      (progn
                        (puthash key result cache)
                        (setf (lispm-writingwell-session-selection session)
                              (lispm-writingwell-selection-create
                               :kind 'word :word word :start beg :end end
                               :synonyms result)))
                    (setf (lispm-writingwell-session-selection session)
                          (lispm-writingwell-selection-create
                           :kind 'word :word word :start beg :end end
                           :error-message result)))
                  (lispm-writingwell--refresh-suggestions session))))))
        (setf (lispm-writingwell-session-inflight-synonym session) handle)))))

(defun lispm-writingwell-inspect-at-point ()
  "Inspect the issue or unmarked word at point in the suggestions pane.
On a red word error, shows correct words and definition.
On a yellow syntax error, shows grammar note and rewrite.
On an unmarked word, shows synonyms."
  (interactive)
  (unless (lispm-writingwell--session-live-p lispm-writingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let* ((session lispm-writingwell--session)
         (editor-buf (lispm-writingwell-session-editor-buffer session))
         (item (lispm-writingwell-ui-item-at editor-buf (point))))
    (cond
     ((lispm-writingwell-issue-p item)
      (setf (lispm-writingwell-session-selection session)
            (lispm-writingwell-selection-create :kind 'issue :issue item))
      (lispm-writingwell--refresh-suggestions session))
     ((lispm-writingwell-logic-gap-p item)
      (setf (lispm-writingwell-session-selection session)
            (lispm-writingwell-selection-create :kind 'logic-gap :logic-gap item))
      (lispm-writingwell--refresh-suggestions session))
     (t
      (when-let* ((bounds (bounds-of-thing-at-point 'word)))
        (let* ((beg (car bounds))
               (end (cdr bounds))
               (word (buffer-substring-no-properties beg end))
               (context (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))
          (lispm-writingwell--inspect-word session word beg end context)))))))

(defun lispm-writingwell-mouse-inspect (event)
  "Move point to clicked EVENT position and inspect the word or issue there."
  (interactive "e")
  (mouse-set-point event)
  (lispm-writingwell-inspect-at-point))

;;; Interactive commands & minor mode

(defun lispm-writingwell-analyze-all ()
  "Analyze all sentences in the current WritingWell buffer."
  (interactive)
  (unless (lispm-writingwell--session-live-p lispm-writingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (lispm-writingwell--analyze-sentences lispm-writingwell--session t))

(defun lispm-writingwell-toggle-review ()
  "Toggle the right-hand pane between Live Preview and Document Review."
  (interactive)
  (unless (lispm-writingwell--session-live-p lispm-writingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let* ((session lispm-writingwell--session)
         (next (if (eq (lispm-writingwell-session-right-tab session) 'review)
                   'preview
                 'review)))
    (lispm-writingwell--switch-right-tab session next)))

(defun lispm-writingwell-refresh-preview ()
  "Force an immediate re-render of the right-hand preview pane."
  (interactive)
  (unless (lispm-writingwell--session-live-p lispm-writingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let ((session lispm-writingwell--session))
    (lispm-writingwell--sync-format session)
    (lispm-writingwell-render-update
     (lispm-writingwell-session-preview-buffer session)
     (buffer-string)
     (lispm-writingwell-session-format session))
    (lispm-writingwell--refresh-review session)))

(defun lispm-writingwell-set-format (format)
  "Set document FORMAT to `org', `markdown', `latex', or `auto'."
  (interactive
   (list (intern (completing-read "Format: " '("auto" "org" "markdown" "latex") nil t))))
  (unless (lispm-writingwell--session-live-p lispm-writingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let ((session lispm-writingwell--session))
    (if (eq format 'auto)
        (progn
          (setf (lispm-writingwell-session-format-locked-p session) nil)
          (lispm-writingwell--sync-format session t))
      (unless (lispm-writingwell-valid-format-p format)
        (user-error "Unsupported format: %S" format))
      (setf (lispm-writingwell-session-format-locked-p session) t)
      (setf (lispm-writingwell-session-format session) format)
      (lispm-writingwell--apply-major-mode session format)
      (lispm-writingwell--refresh-suggestions session))
    (lispm-writingwell-refresh-preview)))

(defun lispm-writingwell--teardown-session (session &optional kill-aux-buffers)
  "Cancel all timers and processes owned by SESSION.
When KILL-AUX-BUFFERS is non-nil, kill the suggestions and preview buffers."
  (when (lispm-writingwell-session-p session)
    (when-let* ((t1 (lispm-writingwell-session-render-timer session)))
      (cancel-timer t1)
      (setf (lispm-writingwell-session-render-timer session) nil))
    (when-let* ((t2 (lispm-writingwell-session-analyze-timer session)))
      (cancel-timer t2)
      (setf (lispm-writingwell-session-analyze-timer session) nil))
    (maphash (lambda (_k handle) (lispm-writingwell-ai-cancel handle))
             (lispm-writingwell-session-inflight-analyses session))
    (clrhash (lispm-writingwell-session-inflight-analyses session))
    (when-let* ((doc-h (lispm-writingwell-session-inflight-doc-analysis session)))
      (lispm-writingwell-ai-cancel doc-h)
      (setf (lispm-writingwell-session-inflight-doc-analysis session) nil))
    (when-let* ((syn (lispm-writingwell-session-inflight-synonym session)))
      (lispm-writingwell-ai-cancel syn)
      (setf (lispm-writingwell-session-inflight-synonym session) nil))
    (lispm-writingwell-render-cancel
     (lispm-writingwell-session-preview-buffer session))
    (lispm-writingwell-ui-clear-overlays
     (lispm-writingwell-session-editor-buffer session))
    (when kill-aux-buffers
      (when-let* ((split (lispm-writingwell-session-split session)))
        (lispm-ui-split-dispose split)
        (setf (lispm-writingwell-session-split session) nil))
      (dolist (buf (list (lispm-writingwell-session-suggestions-buffer session)
                         (lispm-writingwell-session-preview-buffer session)
                         (lispm-writingwell-session-review-buffer session)))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(defun lispm-writingwell--on-editor-kill ()
  "Clean up session resources when the editor buffer is killed."
  (when (and (not lispm-writingwell--switching-mode)
             (lispm-writingwell-session-p lispm-writingwell--session))
    (lispm-writingwell--teardown-session lispm-writingwell--session nil)))

(defun lispm-writingwell-quit ()
  "Quit the active WritingWell session and clean up auxiliary buffers."
  (interactive)
  (when (lispm-writingwell-session-p lispm-writingwell--session)
    (let ((session lispm-writingwell--session))
      (lispm-writingwell-edit-mode -1)
      (lispm-writingwell--teardown-session session t)
      (setq-local lispm-writingwell--session nil))))

(defvar-keymap lispm-writingwell-edit-mode-map
  :doc "Keymap for `lispm-writingwell-edit-mode'."
  "<mouse-1>" #'lispm-writingwell-mouse-inspect
  "C-c w i" #'lispm-writingwell-inspect-at-point
  "C-c w a" #'lispm-writingwell-analyze-all
  "C-c w v" #'lispm-writingwell-toggle-review
  "C-c w m" #'lispm-writingwell-set-format
  "C-c w r" #'lispm-writingwell-refresh-preview
  "C-c w q" #'lispm-writingwell-quit)

(define-minor-mode lispm-writingwell-edit-mode
  "Minor mode enabling real-time AI suggestions and preview in WritingWell."
  :lighter " WritingWell"
  :keymap lispm-writingwell-edit-mode-map
  (if lispm-writingwell-edit-mode
      (progn
        (add-hook 'after-change-functions #'lispm-writingwell--after-change nil t)
        (add-hook 'kill-buffer-hook #'lispm-writingwell--on-editor-kill nil t))
    (remove-hook 'after-change-functions #'lispm-writingwell--after-change t)
    (remove-hook 'kill-buffer-hook #'lispm-writingwell--on-editor-kill t)))

;;;###autoload
(defun lispm-writingwell (&optional file)
  "Open WritingWell 3-pane writing studio, optionally visiting FILE.
Arranges top-left AI suggestions, bottom-left editor, and right preview."
  (interactive)
  (let* ((editor-buf
          (cond
           ((and (stringp file) (not (string-empty-p file)))
            (find-file-noselect file))
           ((and (buffer-file-name)
                 (lispm-writingwell-detect-format "" (buffer-file-name)))
            (current-buffer))
           (t
            (get-buffer-create "*WritingWell*"))))
         (sug-buf (get-buffer-create "*WritingWell Suggestions*"))
         (preview-buf (get-buffer-create "*WritingWell Preview*"))
         (review-buf (get-buffer-create "*WritingWell Review*"))
         (session (with-current-buffer editor-buf
                    (if (lispm-writingwell--session-live-p lispm-writingwell--session)
                        lispm-writingwell--session
                      (lispm-writingwell-session-create
                       :editor-buffer editor-buf
                       :suggestions-buffer sug-buf
                       :preview-buffer preview-buf
                       :review-buffer review-buf
                       :ignored-words (lispm-writingwell--load-ignored-words))))))
    (setf (lispm-writingwell-session-suggestions-buffer session) sug-buf)
    (setf (lispm-writingwell-session-preview-buffer session) preview-buf)
    (setf (lispm-writingwell-session-review-buffer session) review-buf)
    (with-current-buffer editor-buf
      (setq-local lispm-writingwell--session session))
    (lispm-writingwell--sync-format session t)
    (setf (lispm-writingwell-session-split session)
          (lispm-writingwell-ui-setup-layout editor-buf sug-buf preview-buf))
    (with-current-buffer editor-buf
      (lispm-writingwell-refresh-preview)
      (lispm-writingwell--analyze-sentences session nil))
    session))

;;;###autoload
(defun lispm-writingwell-open-file (file)
  "Open FILE in the WritingWell 3-pane writing studio."
  (interactive "fOpen file in WritingWell: ")
  (lispm-writingwell file))

(provide 'lispm-writingwell)
;;; lispm-writingwell.el ends here
