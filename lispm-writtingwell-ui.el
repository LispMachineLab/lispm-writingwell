;;; lispm-writtingwell-ui.el --- WritingWell UI built on lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1") (lispm-sdk "0.29.0"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; User interface layer for `lispm-writtingwell', composed from `lispm-ui':
;; - `lispm-ui-split' (with `top' and `right' panes) for the 3-pane layout.
;; - `lispm-ui-annotate' for red (`danger') lexical overlays and yellow
;;   (`warning') syntax overlays with priority-ordered hit-testing.
;; - `lispm-ui-view-mode', `lispm-ui-badge', `lispm-ui-banner',
;;   `lispm-ui-empty-state', `lispm-ui-spinner-frame', and
;;   `lispm-ui-insert-button' for the top-left AI suggestions pane.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-view)
(require 'lispm-ui-layout)
(require 'lispm-ui-feedback)
(require 'lispm-ui-controls-extra)
(require 'lispm-ui-annotate)
(require 'lispm-writtingwell-model)

(defcustom lispm-writtingwell-suggestions-height-ratio 0.10
  "Fraction of the left column height used by the bottom-left suggestions pane."
  :type 'float
  :group 'lispm-writtingwell)

(defcustom lispm-writtingwell-preview-width-ratio 0.48
  "Fraction of the frame width used by the right-hand preview pane."
  :type 'float
  :group 'lispm-writtingwell)

(define-derived-mode lispm-writtingwell-suggestions-mode lispm-ui-view-mode "WW-AI"
  "Major mode for the bottom-left WritingWell inspector pane."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(define-derived-mode lispm-writtingwell-review-mode lispm-ui-view-mode "WW-Review"
  "Major mode for the right-hand WritingWell document review pane."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

;;; Overlay management via `lispm-ui-annotate'

(defun lispm-writtingwell-ui--issue-tone (issue)
  "Return semantic `lispm-ui-annotate' tone for ISSUE."
  (if (lispm-writtingwell-word-issue-p issue) 'danger 'warning))

(defun lispm-writtingwell-ui--issue-tooltip (issue)
  "Return hover tooltip text for ISSUE."
  (let ((label (if (lispm-writtingwell-word-issue-p issue) "Word" "Syntax"))
        (fixes (string-join (lispm-writtingwell-issue-fixes issue) " / "))
        (gloss (lispm-writtingwell-issue-gloss issue)))
    (string-trim
     (format "[%s] %s%s"
             label
             (if (string-empty-p fixes) "" (format "-> %s  " fixes))
             gloss))))

(defun lispm-writtingwell-ui-clear-overlays (editor-buf &optional sentence-hash)
  "Remove WritingWell annotations in EDITOR-BUF (or only SENTENCE-HASH)."
  (lispm-ui-annotate-clear editor-buf sentence-hash))

(defun lispm-writtingwell-ui-prune-overlays (editor-buf active-hashes)
  "Remove stale annotations in EDITOR-BUF not present in ACTIVE-HASHES."
  (lispm-ui-annotate-prune-groups editor-buf active-hashes))

(defun lispm-writtingwell-ui-apply-sentence-issues (editor-buf sentence-hash issues)
  "Replace annotations for SENTENCE-HASH in EDITOR-BUF with ISSUES."
  (lispm-ui-annotate-set-group
   editor-buf sentence-hash
   (mapcar
    (lambda (issue)
      (list :start (lispm-writtingwell-issue-start issue)
            :end (lispm-writtingwell-issue-end issue)
            :tone (lispm-writtingwell-ui--issue-tone issue)
            :priority (if (lispm-writtingwell-word-issue-p issue) 20 10)
            :tooltip (lispm-writtingwell-ui--issue-tooltip issue)
            :data issue))
    issues)))

(defun lispm-writtingwell-ui-apply-logic-gaps (editor-buf gaps)
  "Replace flow logic-gap annotations in EDITOR-BUF with GAPS."
  (lispm-ui-annotate-set-group
   editor-buf 'logic-gaps
   (seq-keep
    (lambda (gap)
      (let ((beg (lispm-writtingwell-logic-gap-start gap))
            (end (lispm-writtingwell-logic-gap-end gap)))
        (when (and (integerp beg) (integerp end) (< beg end))
          (list :start beg
                :end end
                :tone 'info
                :priority 5
                :tooltip (format "[Flow · %s] %s"
                                 (lispm-writtingwell-logic-gap-label
                                  (lispm-writtingwell-logic-gap-kind gap))
                                 (lispm-writtingwell-logic-gap-reason gap))
                :data gap))))
    gaps)))

(defun lispm-writtingwell-ui--annotation-to-issue (editor-buf ann)
  "Extract a live-bounded `lispm-writtingwell-issue' from ANN in EDITOR-BUF."
  (when (and (lispm-ui-annotation-p ann)
             (lispm-writtingwell-issue-p (lispm-ui-annotation-data ann)))
    (let ((issue (lispm-ui-annotation-data ann))
          (beg (lispm-ui-annotation-start ann))
          (end (lispm-ui-annotation-end ann)))
      (lispm-writtingwell-issue-create
       :kind (lispm-writtingwell-issue-kind issue)
       :span (with-current-buffer editor-buf
               (buffer-substring-no-properties beg end))
       :fixes (lispm-writtingwell-issue-fixes issue)
       :gloss (lispm-writtingwell-issue-gloss issue)
       :start beg
       :end end))))

(defun lispm-writtingwell-ui-issue-at (editor-buf pos)
  "Return the highest-priority `lispm-writtingwell-issue' at POS in EDITOR-BUF."
  (when-let* ((ann (lispm-ui-annotate-at editor-buf pos)))
    (lispm-writtingwell-ui--annotation-to-issue editor-buf ann)))

(defun lispm-writtingwell-ui-item-at (editor-buf pos)
  "Return the highest-priority issue or logic-gap at POS in EDITOR-BUF."
  (when-let* ((ann (lispm-ui-annotate-at editor-buf pos)))
    (let ((data (lispm-ui-annotation-data ann)))
      (cond
       ((lispm-writtingwell-issue-p data)
        (lispm-writtingwell-ui--annotation-to-issue editor-buf ann))
       ((lispm-writtingwell-logic-gap-p data)
        (lispm-writtingwell-logic-gap-create
         :sentence-id (lispm-writtingwell-logic-gap-sentence-id data)
         :kind (lispm-writtingwell-logic-gap-kind data)
         :reason (lispm-writtingwell-logic-gap-reason data)
         :start (lispm-ui-annotation-start ann)
         :end (lispm-ui-annotation-end ann)))
       (t nil)))))

(defun lispm-writtingwell-ui-all-issues (editor-buf)
  "Return all live issues in EDITOR-BUF sorted by buffer start position."
  (seq-keep (lambda (ann) (lispm-writtingwell-ui--annotation-to-issue editor-buf ann))
            (lispm-ui-annotate-all editor-buf)))

(defun lispm-writtingwell-ui-replace-span (editor-buf start end replacement)
  "Replace region [START, END) in EDITOR-BUF with REPLACEMENT."
  (lispm-ui-annotate-replace editor-buf start end replacement))

;;; Suggestions pane rendering via `lispm-ui' primitives

(defun lispm-writtingwell-ui--insert-action-btn (label variant editor-buf start end replacement on-apply)
  "Insert a VARIANT `lispm-ui' button LABEL replacing [START, END) in EDITOR-BUF.
Replaces the span with REPLACEMENT and calls ON-APPLY when pressed."
  (lispm-ui-insert-button
   label
   (lambda ()
     (lispm-writtingwell-ui-replace-span editor-buf start end replacement)
     (when (functionp on-apply)
       (funcall on-apply)))
   :variant variant))

(defun lispm-writtingwell-ui--render-issue-selection (sel editor-buf on-apply on-ignore)
  "Render selected issue SEL for EDITOR-BUF, invoking ON-APPLY or ON-IGNORE."
  (let* ((issue (lispm-writtingwell-selection-issue sel))
         (word-p (lispm-writtingwell-word-issue-p issue))
         (span (lispm-writtingwell-issue-span issue))
         (badge (lispm-ui-badge (if word-p "WORD ERROR" "SYNTAX")
                                :tone (if word-p 'danger 'warning) :dot t))
         (fixes (lispm-writtingwell-issue-fixes issue))
         (gloss (lispm-writtingwell-issue-gloss issue))
         (beg (lispm-writtingwell-issue-start issue))
         (end (lispm-writtingwell-issue-end issue)))
    (insert badge "  "
            (propertize (format "\"%s\"" span) 'face 'lispm-ui-h3)
            "\n")
    (when (or fixes (and word-p (functionp on-ignore)))
      (insert (if word-p "  Correct: " "  Fix: "))
      (let ((first t))
        (dolist (fix fixes)
          (unless first (insert " "))
          (lispm-writtingwell-ui--insert-action-btn
           fix (if first 'primary 'secondary) editor-buf beg end fix on-apply)
          (setq first nil))
        (when (and word-p (functionp on-ignore))
          (unless first (insert " "))
          (lispm-ui-insert-button
           "Ignore All"
           (lambda () (funcall on-ignore span))
           :variant 'secondary)))
      (insert "\n"))
    (unless (string-empty-p gloss)
      (insert (if word-p "  Gloss:   " "  Note:  ")
              (propertize gloss 'face 'lispm-ui-muted)
              "\n"))))

(defun lispm-writtingwell-ui--render-logic-gap-selection (sel)
  "Render selected paragraph flow logic-gap SEL."
  (let* ((gap (lispm-writtingwell-selection-logic-gap sel))
         (label (lispm-writtingwell-logic-gap-label
                 (lispm-writtingwell-logic-gap-kind gap)))
         (reason (lispm-writtingwell-logic-gap-reason gap)))
    (insert (lispm-ui-badge "FLOW" :tone 'info :dot t) "  "
            (propertize label 'face 'lispm-ui-h3)
            "\n")
    (unless (string-empty-p reason)
      (insert "  Note:    "
              (propertize reason 'face 'lispm-ui-muted)
              "\n"))))

(defun lispm-writtingwell-ui--render-word-selection (sel editor-buf on-apply)
  "Render synonym selection SEL for EDITOR-BUF, invoking ON-APPLY on replace."
  (let ((word (lispm-writtingwell-selection-word sel))
        (beg (lispm-writtingwell-selection-start sel))
        (end (lispm-writtingwell-selection-end sel))
        (syns (lispm-writtingwell-selection-synonyms sel)))
    (insert (lispm-ui-badge "SYNONYMS" :tone 'info :dot t) "  "
            (propertize (format "\"%s\"" (or word "")) 'face 'lispm-ui-h3)
            "\n")
    (cond
     ((lispm-writtingwell-selection-loading-p sel)
      (insert "  " (lispm-ui-spinner-frame 0 "Looking up synonyms..." 'info) "\n"))
     ((lispm-writtingwell-selection-error-message sel)
      (insert (lispm-ui-banner (lispm-writtingwell-selection-error-message sel)
                               :tone 'danger) "\n"))
     ((null syns)
      (insert "  " (propertize "No synonyms found." 'face 'lispm-ui-muted) "\n"))
     (t
      (dolist (syn syns)
        (let ((w (lispm-writtingwell-synonym-word syn))
              (g (lispm-writtingwell-synonym-gloss syn)))
          (insert "  ")
          (lispm-writtingwell-ui--insert-action-btn
           w 'secondary editor-buf beg end w on-apply)
          (unless (string-empty-p g)
            (insert "  " (propertize g 'face 'lispm-ui-muted)))
          (insert "\n")))))))

(defun lispm-writtingwell-ui-render-suggestions (sug-buf editor-buf plist)
  "Render the bottom-left inspector pane SUG-BUF for EDITOR-BUF.
PLIST keys: `:format', `:provider', `:pending-count', `:loading-p',
`:score', `:selection', `:status-error', `:on-apply', `:on-ignore'."
  (when (buffer-live-p sug-buf)
    (let ((format (plist-get plist :format))
          (provider (plist-get plist :provider))
          (pending (or (plist-get plist :pending-count) 0))
          (loading-p (plist-get plist :loading-p))
          (score (plist-get plist :score))
          (sel (plist-get plist :selection))
          (status-err (plist-get plist :status-error))
          (on-apply (plist-get plist :on-apply))
          (on-ignore (plist-get plist :on-ignore)))
      (with-current-buffer sug-buf
        (unless (derived-mode-p 'lispm-writtingwell-suggestions-mode)
          (lispm-writtingwell-suggestions-mode))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (setq-local header-line-format
                      (format " Writewell [%s | %s]%s%s"
                              (or format 'markdown)
                              (or provider 'local)
                              (if (lispm-writtingwell-score-p score)
                                  (format "  %.0f (%s)"
                                          (lispm-writtingwell-score-overall score)
                                          (lispm-writtingwell-score-cefr score))
                                "")
                              (cond
                               (loading-p "  loading engine...")
                               ((> pending 0) (format "  analyzing (%d)..." pending))
                               (t ""))))
          (when status-err
            (insert (lispm-ui-banner
                     status-err
                     :tone 'warning
                     :action (when (fboundp 'lispm-writtingwell-core-install)
                               #'lispm-writtingwell-core-install)
                     :action-label "Install writingwell-core")
                    "\n\n"))
          (pcase (and sel (lispm-writtingwell-selection-kind sel))
            ('issue
             (lispm-writtingwell-ui--render-issue-selection
              sel editor-buf on-apply on-ignore))
            ('logic-gap
             (lispm-writtingwell-ui--render-logic-gap-selection sel))
            ('word
             (lispm-writtingwell-ui--render-word-selection sel editor-buf on-apply))
            (_
             (if loading-p
                 (insert "  " (lispm-ui-spinner-frame 0 "Loading writing engine..." 'info) "\n")
               (insert (propertize "Click a red word for fixes/Ignore All, "
                                   'face 'lispm-ui-muted)
                       (propertize "yellow for grammar, blue for flow, "
                                   'face 'lispm-ui-muted)
                       (propertize "or any word for synonyms.\n"
                                   'face 'lispm-ui-muted)))))
          (goto-char (point-min)))))))

;;; 5-axis SVG radar chart, CEFR explanation card, and Review pane

(defun lispm-writtingwell-ui--radar-point (cx cy max-r idx ratio)
  "Compute (X . Y) for axis IDX at RATIO around (CX, CY) with radius MAX-R."
  (let* ((angle (+ (- (/ float-pi 2.0))
                   (* idx (/ (* 2.0 float-pi) 5.0))))
         (r (* max-r ratio)))
    (cons (+ cx (* r (cos angle)))
          (+ cy (* r (sin angle))))))

(defun lispm-writtingwell-ui--radar-ring-points (cx cy max-r ratio)
  "Return SVG polygon points for ring (CX, CY, MAX-R) at RATIO."
  (mapconcat
   (lambda (i)
     (let ((pt (lispm-writtingwell-ui--radar-point cx cy max-r i ratio)))
       (format "%.1f,%.1f" (car pt) (cdr pt))))
   '(0 1 2 3 4)
   " "))

(defun lispm-writtingwell-ui-radar-svg (score)
  "Build a 5-axis SVG radar chart string for `lispm-writtingwell-score' SCORE."
  (let* ((cx 166.0)
         (cy 112.0)
         (max-r 64.0)
         (human (lispm-writtingwell-score-human score))
         (axes (list
                (list "Vocabulary" (lispm-writtingwell-score-lexical score)
                      (format "%.0f" (lispm-writtingwell-score-lexical score)))
                (list "Grammar" (lispm-writtingwell-score-grammar score)
                      (format "%.0f" (lispm-writtingwell-score-grammar score)))
                (list "Style" (lispm-writtingwell-score-syntax score)
                      (format "%.0f" (lispm-writtingwell-score-syntax score)))
                (list "Flow" (lispm-writtingwell-score-logic score)
                      (format "%.0f" (lispm-writtingwell-score-logic score)))
                (list "Human" (or human 0.0)
                      (if human (format "%.0f" human) "—"))))
         (rings (mapconcat
                 (lambda (r)
                   (format "<polygon points=\"%s\" fill=\"none\" stroke=\"#dcd8ce\" stroke-width=\"%s\"/>"
                           (lispm-writtingwell-ui--radar-ring-points cx cy max-r r)
                           (if (>= r 0.99) "1.2" "0.8")))
                 '(0.25 0.50 0.75 1.0)
                 "\n"))
         (spokes (mapconcat
                  (lambda (i)
                    (let ((pt (lispm-writtingwell-ui--radar-point cx cy max-r i 1.0)))
                      (format "<line x1=\"%.1f\" y1=\"%.1f\" x2=\"%.1f\" y2=\"%.1f\" stroke=\"#e2dfd7\" stroke-width=\"0.9\"/>"
                              cx cy (car pt) (cdr pt))))
                  '(0 1 2 3 4)
                  "\n"))
         (data-pts (mapconcat
                    (lambda (i)
                      (let* ((val (nth 1 (nth i axes)))
                             (ratio (max 0.05 (min 1.0 (/ val 100.0))))
                             (pt (lispm-writtingwell-ui--radar-point cx cy max-r i ratio)))
                        (format "%.1f,%.1f" (car pt) (cdr pt))))
                    '(0 1 2 3 4)
                    " "))
         (labels (mapconcat
                  (lambda (i)
                    (let* ((entry (nth i axes))
                           (label (nth 0 entry))
                           (val (nth 1 entry))
                           (vstr (nth 2 entry))
                           (ratio (max 0.05 (min 1.0 (/ val 100.0))))
                           (dpt (lispm-writtingwell-ui--radar-point cx cy max-r i ratio))
                           (vpt (lispm-writtingwell-ui--radar-point cx cy max-r i 1.0))
                           (anchor (pcase i (0 "middle") ((or 1 2) "start") (_ "end")))
                           (lx (pcase i
                                 (0 (car vpt))
                                 (1 (+ (car vpt) 10.0))
                                 (2 (+ (car vpt) 6.0))
                                 (3 (- (car vpt) 6.0))
                                 (_ (- (car vpt) 10.0))))
                           (ly (pcase i
                                 (0 (- (cdr vpt) 12.0))
                                 ((or 2 3) (+ (cdr vpt) 16.0))
                                 (_ (+ (cdr vpt) 4.0)))))
                      (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"3.8\" fill=\"#2563eb\" stroke=\"#ffffff\" stroke-width=\"1.4\"/>\n<text x=\"%.1f\" y=\"%.1f\" text-anchor=\"%s\" font-size=\"11\" font-weight=\"600\" font-family=\"sans-serif\" fill=\"#374151\">%s %s</text>"
                              (car dpt) (cdr dpt) lx ly anchor label vstr)))
                  '(0 1 2 3 4)
                  "\n")))
    (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"332\" height=\"214\" viewBox=\"0 0 332 214\">\n<rect width=\"332\" height=\"214\" rx=\"8\" fill=\"#faf9f6\"/>\n%s\n%s\n<polygon points=\"%s\" fill=\"rgba(37,99,235,0.16)\" stroke=\"#2563eb\" stroke-width=\"2\" stroke-linejoin=\"round\"/>\n%s\n</svg>"
            rings spokes data-pts labels)))

(defun lispm-writtingwell-ui--insert-radar (score)
  "Insert a 5-axis SVG radar chart (or TTY bar chart) for SCORE."
  (if (and (display-graphic-p) (image-type-available-p 'svg))
      (let ((img (create-image (lispm-writtingwell-ui-radar-svg score) 'svg t)))
        (insert-image img "[Radar]")
        (insert "\n"))
    (dolist (row (list (cons "Vocabulary" (lispm-writtingwell-score-lexical score))
                       (cons "Grammar" (lispm-writtingwell-score-grammar score))
                       (cons "Style" (lispm-writtingwell-score-syntax score))
                       (cons "Flow" (lispm-writtingwell-score-logic score))
                       (cons "Human" (lispm-writtingwell-score-human score))))
      (let* ((val (cdr row))
             (filled (if val (round (* 12 (/ (max 0.0 (min 100.0 val)) 100.0))) 0))
             (bar (if val
                      (concat (make-string filled ?█)
                              (make-string (- 12 filled) ?░))
                    "────────────")))
        (insert (format "  %-11s %s %s\n"
                        (car row)
                        bar
                        (if val (format "%3.0f" val) "  —")))))))

(defun lispm-writtingwell-ui--insert-cefr (cefr expanded-p on-toggle)
  "Insert interactive CEFR badge with hover tooltip and click-to-expand card.
When EXPANDED-P is non-nil, renders the concise explanation below.
Clicking invokes ON-TOGGLE."
  (let* ((info (lispm-writtingwell-cefr-info cefr))
         (code (plist-get info :code))
         (title (plist-get info :title))
         (desc (plist-get info :desc))
         (tooltip (format "CEFR %s · %s — %s" code title desc)))
    (insert "  ")
    (let ((start (point)))
      (lispm-ui-insert-button
       code
       (lambda () (when (functionp on-toggle) (funcall on-toggle)))
       :variant (if expanded-p 'primary 'secondary))
      (add-text-properties start (point) (list 'help-echo tooltip)))
    (insert "\n")
    (when expanded-p
      (insert "  " (propertize (format "CEFR %s · %s" code title) 'face 'lispm-ui-h3) "\n"
              "  " (propertize desc 'face 'lispm-ui-muted) "\n  ")
      (dolist (lv lispm-writtingwell-cefr-levels)
        (insert (lispm-ui-badge lv :tone (if (equal lv code) 'info 'neutral)) " "))
      (insert "\n"))))

(defun lispm-writtingwell-ui--insert-tab-bar (active-tab issue-count on-switch)
  "Insert clickable [Preview] [Review] tab strip showing ISSUE-COUNT.
ACTIVE-TAB is `preview' or `review'.  Clicking invokes ON-SWITCH."
  (lispm-ui-insert-button
   "Preview"
   (lambda () (when (functionp on-switch) (funcall on-switch 'preview)))
   :variant (if (eq active-tab 'preview) 'primary 'secondary))
  (insert " ")
  (lispm-ui-insert-button
   (if (> issue-count 0) (format "Review (%d)" issue-count) "Review")
   (lambda () (when (functionp on-switch) (funcall on-switch 'review)))
   :variant (if (eq active-tab 'review) 'primary 'secondary))
  (insert "\n\n"))

(defun lispm-writtingwell-ui--insert-suggestions-list (editor-buf issues gaps on-jump-issue on-jump-gap)
  "Insert clickable issue and logic-gap cards for EDITOR-BUF.
ISSUES and GAPS are lists of structs; ON-JUMP-ISSUE and ON-JUMP-GAP
are jump callbacks."
  (let ((total (+ (length issues) (length gaps))))
    (insert "\n"
            (propertize (format "Suggestions (%d)" total) 'face 'lispm-ui-h3)
            "\n")
    (if (= total 0)
        (insert "  " (propertize "Everything looks clean and coherent."
                                 'face 'lispm-ui-muted)
                "\n")
      (dolist (issue issues)
        (let* ((word-p (lispm-writtingwell-word-issue-p issue))
               (badge (lispm-ui-badge (if word-p "Spelling" "Grammar")
                                      :tone (if word-p 'danger 'warning)))
               (item issue))
          (insert "  " badge " ")
          (lispm-ui-insert-button
           (format "\"%s\"" (lispm-writtingwell-issue-span item))
           (lambda ()
             (when (functionp on-jump-issue)
               (funcall on-jump-issue editor-buf item)))
           :variant 'secondary)
          (unless (string-empty-p (lispm-writtingwell-issue-gloss item))
            (insert "  " (propertize (lispm-writtingwell-issue-gloss item)
                                     'face 'lispm-ui-muted)))
          (insert "\n")))
      (dolist (gap gaps)
        (let ((item gap)
              (lbl (lispm-writtingwell-logic-gap-label
                    (lispm-writtingwell-logic-gap-kind gap))))
          (insert "  " (lispm-ui-badge "Flow" :tone 'info) " ")
          (lispm-ui-insert-button
           lbl
           (lambda ()
             (when (functionp on-jump-gap)
               (funcall on-jump-gap editor-buf item)))
           :variant 'secondary)
          (insert "  " (propertize (lispm-writtingwell-logic-gap-reason item)
                                   'face 'lispm-ui-muted)
                  "\n"))))))

(defun lispm-writtingwell-ui-render-review (review-buf editor-buf plist)
  "Render the right-hand Review pane REVIEW-BUF for EDITOR-BUF.
PLIST keys: `:report', `:issues', `:loading-p', `:cefr-expanded-p',
`:on-toggle-cefr', `:on-switch-tab', `:on-jump-issue', `:on-jump-gap'."
  (when (buffer-live-p review-buf)
    (let* ((report (plist-get plist :report))
           (issues (plist-get plist :issues))
           (gaps (and (lispm-writtingwell-doc-report-p report)
                      (lispm-writtingwell-doc-report-logic-gaps report)))
           (score (and (lispm-writtingwell-doc-report-p report)
                       (lispm-writtingwell-doc-report-score report)))
           (loading-p (plist-get plist :loading-p))
           (cefr-expanded-p (plist-get plist :cefr-expanded-p))
           (on-toggle-cefr (plist-get plist :on-toggle-cefr))
           (on-switch-tab (plist-get plist :on-switch-tab))
           (on-jump-issue (plist-get plist :on-jump-issue))
           (on-jump-gap (plist-get plist :on-jump-gap))
           (total (+ (length issues) (length gaps))))
      (with-current-buffer review-buf
        (unless (derived-mode-p 'lispm-writtingwell-review-mode)
          (lispm-writtingwell-review-mode))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (setq-local header-line-format
                      (if score
                          (format " Writewell Review · %.0f (%s) · %d suggestions"
                                  (lispm-writtingwell-score-overall score)
                                  (lispm-writtingwell-score-cefr score)
                                  total)
                        " Writewell Review"))
          (lispm-writtingwell-ui--insert-tab-bar 'review total on-switch-tab)
          (if (or loading-p (null score))
              (insert "  "
                      (lispm-ui-spinner-frame 0 "Loading writing engine..." 'info)
                      "\n")
            (insert (propertize (format "Document Review · %.0f"
                                        (lispm-writtingwell-score-overall score))
                                'face 'lispm-ui-h2))
            (lispm-writtingwell-ui--insert-cefr
             (lispm-writtingwell-score-cefr score) cefr-expanded-p on-toggle-cefr)
            (insert "\n")
            (lispm-writtingwell-ui--insert-radar score)
            (lispm-writtingwell-ui--insert-suggestions-list
             editor-buf issues gaps on-jump-issue on-jump-gap)
            (when-let* ((lex (lispm-writtingwell-doc-report-lexical report))
                        (syn (lispm-writtingwell-doc-report-syntax-stats report)))
              (insert "\n"
                      (propertize
                       (format "Words: %s · Sentences: %s · Readability grade: %s"
                               (or (plist-get lex :words) 0)
                               (or (plist-get syn :sentences) 0)
                               (or (plist-get syn :fk-grade) "—"))
                       'face 'lispm-ui-muted)
                      "\n")))
          (goto-char (point-min)))))))

(defun lispm-writtingwell-ui-update-preview-header (preview-buf format score issue-count loading-p on-review)
  "Update PREVIEW-BUF header with FORMAT, SCORE, ISSUE-COUNT, and Review button.
When LOADING-P is non-nil, shows a loading hint.
Clicking Review invokes ON-REVIEW."
  (when (buffer-live-p preview-buf)
    (with-current-buffer preview-buf
      (let* ((map (make-sparse-keymap))
             (label (if (> issue-count 0)
                        (format "[Review (%d)]" issue-count)
                      "[Review]"))
             (score-str
              (cond
               (loading-p "  Loading…")
               ((lispm-writtingwell-score-p score)
                (let* ((cefr (lispm-writtingwell-score-cefr score))
                       (info (lispm-writtingwell-cefr-info cefr))
                       (tip (format "CEFR %s · %s — %s"
                                    (plist-get info :code)
                                    (plist-get info :title)
                                    (plist-get info :desc))))
                  (concat (format "  %.0f " (lispm-writtingwell-score-overall score))
                          (propertize (format "[%s]" cefr)
                                      'help-echo tip
                                      'mouse-face 'highlight))))
               (t ""))))
        (define-key map [header-line mouse-1]
                    (lambda ()
                      (interactive)
                      (when (functionp on-review) (funcall on-review))))
        (setq-local header-line-format
                    (list (format " Writewell Preview [%s]%s  "
                                  (or format 'markdown) score-str)
                          (propertize label
                                      'face 'lispm-ui-accent
                                      'mouse-face 'highlight
                                      'help-echo "Switch right pane to Document Review (C-c w v)"
                                      'local-map map)))))))

;;; 3-pane window layout via `lispm-ui-split'

(defun lispm-writtingwell-ui-setup-layout (editor-buf sug-buf preview-buf)
  "Arrange the 3-pane WritingWell layout via `lispm-ui-split'.
Left column: EDITOR-BUF (`main') on top, SUG-BUF (`bottom') below.
Right column: PREVIEW-BUF (`right').  Returns the `lispm-ui-split' controller."
  (delete-other-windows)
  (let* ((main-win (selected-window))
         (total-w (window-total-width main-win))
         (total-h (window-total-height main-win))
         (right-w (max 20 (round (* total-w lispm-writtingwell-preview-width-ratio))))
         (bot-h (max 3 (round (* total-h lispm-writtingwell-suggestions-height-ratio))))
         (split (lispm-ui-split-create
                 :main-window main-win
                 :right-width right-w
                 :bottom-height bot-h
                 :min-main-width 20)))
    (set-window-buffer main-win editor-buf)
    (lispm-ui-split-open split 'right preview-buf right-w)
    (lispm-ui-split-open split 'bottom sug-buf bot-h)
    (select-window main-win)
    split))

(provide 'lispm-writtingwell-ui)
;;; lispm-writtingwell-ui.el ends here
