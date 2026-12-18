;;; lispm-writtingwell-model.el --- Pure domain model for WritingWell -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Pure domain types, format detection, sentence segmentation, and
;; deterministic S-expression parsing for `lispm-writtingwell'.
;; All functions in this module are pure value transformations with no
;; buffer, window, or process side effects.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(define-error 'lispm-writtingwell-error "WritingWell error")
(define-error 'lispm-writtingwell-parse-error
  "Invalid WritingWell S-expression" 'lispm-writtingwell-error)
(define-error 'lispm-writtingwell-schema-error
  "Unexpected WritingWell S-expression schema" 'lispm-writtingwell-error)

(defconst lispm-writtingwell-formats '(org markdown latex)
  "Supported markup formats for WritingWell.")

(cl-defstruct (lispm-writtingwell-issue
               (:constructor lispm-writtingwell-issue-create))
  "A lexical or syntactic issue found in a sentence.
KIND is `word' (lexical error, marked red) or `syntax' (grammar error,
marked yellow).  SPAN is the matched substring.  FIXES is a list of
suggested replacement strings.  GLOSS is a definition or explanation.
START and END are 1-based buffer offsets when located."
  (kind 'word :type symbol)
  (span "" :type string)
  (fixes nil :type list)
  (gloss "" :type string)
  (start nil)
  (end nil))

(cl-defstruct (lispm-writtingwell-synonym
               (:constructor lispm-writtingwell-synonym-create))
  "A synonym entry for an inspected word."
  (word "" :type string)
  (gloss "" :type string))

(cl-defstruct (lispm-writtingwell-sentence
               (:constructor lispm-writtingwell-sentence-create))
  "A segmented sentence with 1-based buffer offsets START and END."
  (start 1 :type integer)
  (end 1 :type integer)
  (text "" :type string)
  (hash "" :type string)
  (complete-p nil :type boolean))

(cl-defstruct (lispm-writtingwell-logic-gap
               (:constructor lispm-writtingwell-logic-gap-create))
  "A paragraph-level discourse flow or coherence gap.
SENTENCE-ID is the backend sentence identifier (for example \"p1_s2\").
KIND is a gap symbol (`contradiction', `topic-jump', `repetition',
`missing-cause', `dangling-anaphora', or `weak-evidence').
REASON is a human-readable explanation.  START and END are 1-based
buffer offsets when located."
  (sentence-id "" :type string)
  (kind 'topic-jump :type symbol)
  (reason "" :type string)
  (start nil)
  (end nil))

(cl-defstruct (lispm-writtingwell-score
               (:constructor lispm-writtingwell-score-create))
  "Multi-dimensional writing score and CEFR proficiency estimate."
  (overall 0.0 :type number)
  (lexical 0.0 :type number)
  (grammar 0.0 :type number)
  (syntax 0.0 :type number)
  (logic 0.0 :type number)
  (human nil)
  (cefr "A1" :type string))

(cl-defstruct (lispm-writtingwell-doc-report
               (:constructor lispm-writtingwell-doc-report-create))
  "Full document analysis report parsed from `writingwell-core'."
  (issues nil :type list)
  (logic-gaps nil :type list)
  (score nil)
  (lexical nil :type list)
  (syntax-stats nil :type list)
  (discourse nil :type list))

(cl-defstruct (lispm-writtingwell-selection
               (:constructor lispm-writtingwell-selection-create))
  "The currently inspected item shown in the bottom-left inspector pane.
KIND is `none', `issue', `logic-gap', or `word'."
  (kind 'none :type symbol)
  (issue nil)
  (logic-gap nil)
  (word nil)
  (start nil)
  (end nil)
  (synonyms nil :type list)
  (loading-p nil :type boolean)
  (error-message nil))

;;; Semantic predicates

(defun lispm-writtingwell-valid-format-p (format)
  "Return non-nil if FORMAT is a supported markup format symbol."
  (and (symbolp format)
       (memq format lispm-writtingwell-formats)
       t))

(defun lispm-writtingwell-word-issue-p (issue)
  "Return non-nil if ISSUE is a lexical word error."
  (and (lispm-writtingwell-issue-p issue)
       (eq (lispm-writtingwell-issue-kind issue) 'word)))

(defun lispm-writtingwell-syntax-issue-p (issue)
  "Return non-nil if ISSUE is a syntax or grammar error."
  (and (lispm-writtingwell-issue-p issue)
       (eq (lispm-writtingwell-issue-kind issue) 'syntax)))

(defconst lispm-writtingwell-cefr-levels '("A1" "A2" "B1" "B2" "C1" "C2")
  "Ordered CEFR proficiency levels from beginner to proficient.")

(defun lispm-writtingwell-cefr-info (cefr)
  "Return a plist (:code :title :desc) explaining CEFR level string."
  (pcase (upcase (or cefr "A1"))
    ("A1" '(:code "A1" :title "Beginner" :desc "Basic everyday phrases"))
    ("A2" '(:code "A2" :title "Elementary" :desc "Simple routine topics"))
    ("B1" '(:code "B1" :title "Intermediate"
                  :desc "Everyday & workplace English (~IELTS 4.5-5.0)"))
    ("B2" '(:code "B2" :title "Upper-Intermediate"
                  :desc "Fluent professional writing (~IELTS 5.5-6.5)"))
    ("C1" '(:code "C1" :title "Advanced"
                  :desc "Nuanced, well-structured prose (~IELTS 7.0-8.0)"))
    ("C2" '(:code "C2" :title "Proficient"
                  :desc "Publication-grade precision (~IELTS 8.5+)"))
    (code (list :code code :title "CEFR" :desc "Estimated English proficiency"))))

(defun lispm-writtingwell-logic-gap-label (kind)
  "Return a writer-friendly label string for logic-gap KIND symbol."
  (pcase kind
    ('contradiction "Contradiction")
    ('topic-jump "Topic Jump")
    ('repetition "Repetition")
    ('missing-cause "Missing Cause")
    ('dangling-anaphora "Unclear Reference")
    ('weak-evidence "Weak Evidence")
    (_ "Flow Issue")))

(defun lispm-writtingwell-filter-ignored (issues ignored-words)
  "Return a fresh list of ISSUES excluding word errors in IGNORED-WORDS.
IGNORED-WORDS is a list of lowercased word strings."
  (if (null ignored-words)
      (copy-sequence issues)
    (seq-filter
     (lambda (issue)
       (not (and (lispm-writtingwell-word-issue-p issue)
                 (member (downcase (lispm-writtingwell-issue-span issue))
                         ignored-words))))
     issues)))

;;; Format auto-detection

(defun lispm-writtingwell--format-from-filename (filename)
  "Return a format symbol inferred from FILENAME extension, or nil."
  (when (and (stringp filename) (not (string-empty-p filename)))
    (let ((ext (downcase (or (file-name-extension filename) ""))))
      (pcase ext
        ("org" 'org)
        ((or "md" "markdown" "mkd" "mdown") 'markdown)
        ((or "tex" "latex" "ltx") 'latex)
        (_ nil)))))

(defun lispm-writtingwell--count-matches (regexp text)
  "Count non-overlapping matches of REGEXP in TEXT."
  (let ((pos 0)
        (count 0))
    (save-match-data
      (while (string-match regexp text pos)
        (setq count (1+ count))
        (setq pos (max (1+ pos) (match-end 0)))))
    count))

(defun lispm-writtingwell--score-patterns (patterns text)
  "Return weighted score of PATTERNS matched against TEXT.
Each element of PATTERNS is a cons cell (REGEXP . WEIGHT)."
  (cl-reduce (lambda (acc entry)
               (+ acc (* (cdr entry)
                         (lispm-writtingwell--count-matches (car entry) text))))
             patterns
             :initial-value 0))

(defconst lispm-writtingwell--latex-patterns
  '(("\\\\documentclass\\b" . 6)
    ("\\\\usepackage\\b" . 4)
    ("\\\\begin{[a-zA-Z*]+}" . 4)
    ("\\\\end{[a-zA-Z*]+}" . 3)
    ("\\\\\\(sub\\)*section\\*?{" . 4)
    ("\\\\\\(textbf\\|emph\\|textit\\|cite\\|ref\\|frac\\){" . 2))
  "Weighted patterns identifying LaTeX syntax.")

(defconst lispm-writtingwell--org-patterns
  '(("^#\\+[A-Za-z_]+:" . 5)
    ("^\\*+\\s-+[^*\n]" . 3)
    ("\\[\\[[^]\n]+\\]\\(\\[[^]\n]+\\]\\)?\\]" . 3)
    ("^:PROPERTIES:$" . 4)
    ("^#\\+\\(begin\\|end\\)_" . 5))
  "Weighted patterns identifying Org syntax.")

(defconst lispm-writtingwell--markdown-patterns
  '(("^#\\{1,6\\}\\s-+[^#\n]" . 3)
    ("^```" . 4)
    ("\\[[^]\n]+\\]([^)\n]+)" . 3)
    ("\\*\\*[^*\n]+\\*\\*" . 2)
    ("^>\\s-+" . 2))
  "Weighted patterns identifying Markdown syntax.")

(defun lispm-writtingwell-detect-format (text &optional filename default-format)
  "Detect markup format (`org', `markdown', or `latex') from TEXT and FILENAME.
When FILENAME has an explicit extension, it takes precedence.
Otherwise score content heuristics and fall back to DEFAULT-FORMAT
\(or `markdown')."
  (or (lispm-writtingwell--format-from-filename filename)
      (let* ((source (or text ""))
             (latex-score (lispm-writtingwell--score-patterns
                           lispm-writtingwell--latex-patterns source))
             (org-score (lispm-writtingwell--score-patterns
                         lispm-writtingwell--org-patterns source))
             (md-score (lispm-writtingwell--score-patterns
                        lispm-writtingwell--markdown-patterns source)))
        (cond
         ((and (> latex-score 0) (>= latex-score org-score) (>= latex-score md-score))
          'latex)
         ((and (> org-score 0) (> org-score md-score))
          'org)
         ((> md-score 0)
          'markdown)
         ((lispm-writtingwell-valid-format-p default-format)
          default-format)
         (t 'markdown)))))

;;; Sentence segmentation

(defun lispm-writtingwell--skip-line-p (line)
  "Return non-nil if LINE is markup-only and should not be analyzed."
  (let ((trimmed (string-trim line)))
    (or (string-empty-p trimmed)
        (string-prefix-p "#+" trimmed)
        (string-prefix-p "```" trimmed)
        (string-prefix-p "\\documentclass" trimmed)
        (string-prefix-p "\\usepackage" trimmed)
        (string-prefix-p "\\begin{" trimmed)
        (string-prefix-p "\\end{" trimmed)
        (string-prefix-p "%" trimmed))))

(defun lispm-writtingwell--make-sentence (text start-idx end-idx complete-p)
  "Build a sentence struct from 0-based START-IDX and END-IDX in TEXT.
COMPLETE-P is non-nil when the sentence ends with terminal punctuation."
  (let* ((raw (substring text start-idx end-idx))
         (leading (if (string-match "\\`[ \t\n\r]+" raw) (match-end 0) 0))
         (trailing (if (string-match "[ \t\n\r]+\\'" raw)
                       (- (length raw) (match-beginning 0))
                     0))
         (trim-start (+ start-idx leading))
         (trim-end (- end-idx trailing)))
    (when (< trim-start trim-end)
      (let ((slice (substring text trim-start trim-end)))
        (unless (lispm-writtingwell--skip-line-p slice)
          (lispm-writtingwell-sentence-create
           :start (1+ trim-start)
           :end (1+ trim-end)
           :text slice
           :hash (secure-hash 'sha1 slice)
           :complete-p (and complete-p t)))))))

(defun lispm-writtingwell-split-sentences (text)
  "Split TEXT into a list of `lispm-writtingwell-sentence' structs.
Each sentence carries exact 1-based buffer offsets START and END.
Sentences ending with terminal punctuation (., !, ?, Chinese stops)
or followed by a blank line have COMPLETE-P set to t."
  (let ((len (length text))
        (pos 0)
        (seg-start 0)
        (in-code nil)
        (results nil))
    (save-match-data
      (while (< pos len)
        (cond
         ;; Toggle fenced code blocks (Markdown ``` or Org #+begin_src).
         ((and (or (= pos 0) (eq (aref text (1- pos)) ?\n))
               (string-match "\\`\\(```\\|#\\+begin_src\\|#\\+end_src\\)[^\n]*\n?"
                             (substring text pos)))
          (let ((matched-len (match-end 0)))
            (when (and (not in-code) (> pos seg-start))
              (when-let* ((s (lispm-writtingwell--make-sentence text seg-start pos t)))
                (push s results)))
            (setq in-code (not in-code))
            (setq pos (+ pos matched-len))
            (setq seg-start pos)))
         (in-code
          (setq pos (1+ pos)))
         ;; Blank line ends current sentence/paragraph.
         ((and (eq (aref text pos) ?\n)
               (< (1+ pos) len)
               (eq (aref text (1+ pos)) ?\n))
          (when-let* ((s (lispm-writtingwell--make-sentence text seg-start pos t)))
            (push s results))
          (setq pos (+ pos 2))
          (while (and (< pos len) (eq (aref text pos) ?\n))
            (setq pos (1+ pos)))
          (setq seg-start pos))
         ;; Sentence-ending punctuation (English or CJK).
         ((let ((ch (aref text pos)))
            (or (memq ch '(?。 ?！ ?？))
                (and (memq ch '(?. ?! ??))
                     (or (= (1+ pos) len)
                         (memq (aref text (1+ pos)) '(?\s ?\t ?\n ?\r ?\" ?\' ?\) ?\]))))))
          (let ((end-pos (1+ pos)))
            (when (and (< end-pos len)
                       (memq (aref text end-pos) '(?\" ?\' ?\) ?\] ?” ?’ ?）)))
              (setq end-pos (1+ end-pos)))
            (when-let* ((s (lispm-writtingwell--make-sentence text seg-start end-pos t)))
              (push s results))
            (setq pos end-pos)
            (setq seg-start pos)))
         (t
          (setq pos (1+ pos))))))
    (when (and (not in-code) (< seg-start len))
      (when-let* ((s (lispm-writtingwell--make-sentence text seg-start len nil)))
        (push s results)))
    (nreverse results)))

;;; Deterministic S-expression parser

(defun lispm-writtingwell--strip-fences (raw)
  "Strip optional Markdown code fences around RAW S-expression output."
  (let ((trimmed (string-trim (or raw ""))))
    (save-match-data
      (if (string-match "\\````[a-zA-Z0-9_-]*[ \t]*\n\\(\\(?:.\\|\n\\)*?\\)\n?```\\'" trimmed)
          (string-trim (match-string 1 trimmed))
        trimmed))))

(defun lispm-writtingwell--read-sexp (raw)
  "Safely read a single S-expression from RAW without evaluating it.
Signals `lispm-writtingwell-parse-error' on syntax errors."
  (let ((clean (lispm-writtingwell--strip-fences raw)))
    (when (string-empty-p clean)
      (signal 'lispm-writtingwell-parse-error (list "Empty S-expression response")))
    (condition-case err
        (car (read-from-string clean))
      (error
       (signal 'lispm-writtingwell-parse-error
               (list (format "Malformed S-expression: %s" (error-message-string err))
                     clean))))))

(defun lispm-writtingwell--normalize-fixes (value)
  "Normalize VALUE from :fix into a non-empty list of strings."
  (cond
   ((stringp value) (if (string-empty-p value) nil (list value)))
   ((listp value) (seq-filter (lambda (x) (and (stringp x) (not (string-empty-p x)))) value))
   (t nil)))

(defun lispm-writtingwell--parse-issue-form (form)
  "Parse a single issue S-expression FORM into a `lispm-writtingwell-issue'."
  (unless (and (consp form) (memq (car form) '(word syntax)))
    (signal 'lispm-writtingwell-schema-error
            (list "Issue form must start with `word' or `syntax'" form)))
  (let* ((kind (car form))
         (plist (cdr form))
         (span (plist-get plist :span))
         (fixes (lispm-writtingwell--normalize-fixes (plist-get plist :fix)))
         (gloss (or (plist-get plist :gloss) (plist-get plist :note) ""))
         (start (plist-get plist :start))
         (end (plist-get plist :end)))
    (unless (and (stringp span) (not (string-empty-p span)))
      (signal 'lispm-writtingwell-schema-error
              (list "Issue :span must be a non-empty string" form)))
    (unless (stringp gloss)
      (setq gloss (format "%s" gloss)))
    (lispm-writtingwell-issue-create
     :kind kind
     :span span
     :fixes fixes
     :gloss gloss
     :start (and (integerp start) start)
     :end (and (integerp end) end))))

(defconst lispm-writtingwell--analysis-metadata-tags
  '(logic-gap lexical syntax-stats discourse score)
  "Non-issue metadata form heads permitted inside `(ok ...)' and `(analysis ...)'.")

(defun lispm-writtingwell-parse-analysis (raw)
  "Parse deterministic analysis S-expression RAW into a list of issues.
Accepted forms:
  (ok ...)
  (analysis (word :span S :fix (F...) :gloss G)
            (syntax :span S :fix F :note N) ...)"
  (let ((sexp (lispm-writtingwell--read-sexp raw)))
    (pcase sexp
      (`(ok . ,_rest) nil)
      (`(analysis . ,items)
       (seq-keep
        (lambda (item)
          (cond
           ((and (consp item) (memq (car item) '(word syntax)))
            (lispm-writtingwell--parse-issue-form item))
           ((and (consp item)
                 (memq (car item) lispm-writtingwell--analysis-metadata-tags))
            nil)
           (t
            (signal 'lispm-writtingwell-schema-error
                    (list "Unexpected item inside (analysis ...)" item)))))
        items))
      (_
       (signal 'lispm-writtingwell-schema-error
               (list "Expected (ok) or (analysis ...)" sexp))))))

(defun lispm-writtingwell--parse-logic-gap-form (form)
  "Parse a `(logic-gap ...)' S-expression FORM into a logic-gap struct."
  (let* ((plist (cdr form))
         (sid (or (plist-get plist :sentence) ""))
         (kind (or (plist-get plist :kind) 'topic-jump))
         (reason (or (plist-get plist :reason) "")))
    (lispm-writtingwell-logic-gap-create
     :sentence-id (if (stringp sid) sid (format "%s" sid))
     :kind (if (symbolp kind) kind (intern (format "%s" kind)))
     :reason (if (stringp reason) reason (format "%s" reason)))))

(defun lispm-writtingwell--parse-score-plist (plist)
  "Convert a `:overall ... :cefr ...' PLIST into a `lispm-writtingwell-score'."
  (when (listp plist)
    (lispm-writtingwell-score-create
     :overall (float (or (plist-get plist :overall) 0.0))
     :lexical (float (or (plist-get plist :lexical) 0.0))
     :grammar (float (or (plist-get plist :grammar) 0.0))
     :syntax (float (or (plist-get plist :syntax) 0.0))
     :logic (float (or (plist-get plist :logic) 0.0))
     :human (when-let* ((h (plist-get plist :human))) (float h))
     :cefr (let ((c (plist-get plist :cefr)))
             (if (stringp c) c (format "%s" (or c "A1")))))))

(defun lispm-writtingwell-parse-document-report (raw)
  "Parse full analysis S-expression RAW into a `lispm-writtingwell-doc-report'."
  (let ((sexp (lispm-writtingwell--read-sexp raw))
        (issues nil)
        (gaps nil)
        (score nil)
        (lexical nil)
        (syntax-stats nil)
        (discourse nil))
    (unless (and (consp sexp) (memq (car sexp) '(ok analysis)))
      (signal 'lispm-writtingwell-schema-error
              (list "Expected (ok ...) or (analysis ...)" sexp)))
    (dolist (item (cdr sexp))
      (when (consp item)
        (pcase (car item)
          ((or 'word 'syntax)
           (push (lispm-writtingwell--parse-issue-form item) issues))
          ('logic-gap
           (push (lispm-writtingwell--parse-logic-gap-form item) gaps))
          ('score
           (setq score (lispm-writtingwell--parse-score-plist (cdr item))))
          ('lexical
           (setq lexical (cdr item)))
          ('syntax-stats
           (setq syntax-stats (cdr item)))
          ('discourse
           (setq discourse (cdr item))))))
    (lispm-writtingwell-doc-report-create
     :issues (nreverse issues)
     :logic-gaps (nreverse gaps)
     :score score
     :lexical lexical
     :syntax-stats syntax-stats
     :discourse discourse)))

(defun lispm-writtingwell-parse-score (raw)
  "Extract the `(score ...)' plist from analysis or score S-expression RAW."
  (let ((sexp (lispm-writtingwell--read-sexp raw)))
    (pcase sexp
      (`(score . ,plist) plist)
      (`(,(or 'ok 'analysis) . ,items)
       (when-let* ((form (seq-find (lambda (x) (and (consp x) (eq (car x) 'score)))
                                   items)))
         (cdr form)))
      (_ nil))))

(defun lispm-writtingwell--parse-synonym-item (item)
  "Parse a synonym ITEM into a `lispm-writtingwell-synonym' struct."
  (cond
   ((stringp item)
    (lispm-writtingwell-synonym-create :word item :gloss ""))
   ((and (consp item) (stringp (car item)))
    (lispm-writtingwell-synonym-create
     :word (car item)
     :gloss (if (stringp (cadr item)) (cadr item) "")))
   (t
    (signal 'lispm-writtingwell-schema-error
            (list "Synonym item must be a string or (WORD GLOSS)" item)))))

(defun lispm-writtingwell-parse-synonyms (raw)
  "Parse deterministic synonym S-expression RAW.
Returns a cons cell (WORD . LIST-OF-SYNONYMS).
Accepted form:
  (synonyms :word \"fast\" :items ((\"rapid\" \"quick\") ...))"
  (let ((sexp (lispm-writtingwell--read-sexp raw)))
    (unless (and (consp sexp) (eq (car sexp) 'synonyms))
      (signal 'lispm-writtingwell-schema-error
              (list "Expected (synonyms :word ... :items ...)" sexp)))
    (let* ((plist (cdr sexp))
           (word (plist-get plist :word))
           (items (plist-get plist :items)))
      (unless (stringp word)
        (signal 'lispm-writtingwell-schema-error
                (list "Synonyms :word must be a string" sexp)))
      (unless (listp items)
        (signal 'lispm-writtingwell-schema-error
                (list "Synonyms :items must be a list" sexp)))
      (cons word (mapcar #'lispm-writtingwell--parse-synonym-item items)))))

;;; Issue span location

(defun lispm-writtingwell-locate-issues (sentence issues)
  "Return fresh copies of ISSUES with 1-based buffer offsets inside SENTENCE."
  (let ((text (lispm-writtingwell-sentence-text sentence))
        (base (lispm-writtingwell-sentence-start sentence))
        (len (length (lispm-writtingwell-sentence-text sentence))))
    (seq-keep
     (lambda (issue)
       (let* ((span (lispm-writtingwell-issue-span issue))
              (rel-start (lispm-writtingwell-issue-start issue))
              (rel-end (lispm-writtingwell-issue-end issue))
              (exact-ok (and (integerp rel-start) (integerp rel-end)
                             (>= rel-start 0) (<= rel-end len) (< rel-start rel-end)
                             (equal (substring text rel-start rel-end) span)))
              (idx (if exact-ok
                       rel-start
                     (let ((case-fold-search nil))
                       (or (string-search span text)
                           (let ((case-fold-search t))
                             (save-match-data
                               (when (string-match (regexp-quote span) text)
                                 (match-beginning 0)))))))))
         (when idx
           (lispm-writtingwell-issue-create
            :kind (lispm-writtingwell-issue-kind issue)
            :span span
            :fixes (copy-sequence (lispm-writtingwell-issue-fixes issue))
            :gloss (lispm-writtingwell-issue-gloss issue)
            :start (+ base idx)
            :end (+ base idx (length span))))))
     issues)))

(defun lispm-writtingwell--sentence-id-indices (sentence-id)
  "Parse SENTENCE-ID like \"p1_s2\" into (PARA-INDEX . SENT-INDEX), or nil."
  (save-match-data
    (when (and (stringp sentence-id)
               (string-match "\\`p\\([0-9]+\\)_s\\([0-9]+\\)\\'" sentence-id))
      (cons (string-to-number (match-string 1 sentence-id))
            (string-to-number (match-string 2 sentence-id))))))

(defun lispm-writtingwell--paragraph-sentences (text)
  "Return an alist mapping (PARA-IDX . SENT-IDX) to 1-based (START . END) in TEXT."
  (let ((len (length text))
        (pos 0)
        (para-idx 0)
        (result nil))
    (save-match-data
      (while (< pos len)
        (let* ((sep (string-match "\n[ \t]*\n+" text pos))
               (para-end (or sep len))
               (chunk (substring text pos para-end)))
          (unless (string-empty-p (string-trim chunk))
            (setq para-idx (1+ para-idx))
            (let ((sents (lispm-writtingwell-split-sentences chunk))
                  (sent-idx 0))
              (dolist (s sents)
                (setq sent-idx (1+ sent-idx))
                (push (cons (cons para-idx sent-idx)
                            (cons (+ pos (lispm-writtingwell-sentence-start s))
                                  (+ pos (lispm-writtingwell-sentence-end s))))
                      result))))
          (setq pos (if sep (match-end 0) len)))))
    (nreverse result)))

(defun lispm-writtingwell-locate-logic-gaps (text gaps)
  "Return fresh copies of GAPS with 1-based buffer offsets inside TEXT."
  (if (null gaps)
      nil
    (let ((index-map (lispm-writtingwell--paragraph-sentences (or text ""))))
      (mapcar
       (lambda (gap)
         (let* ((key (lispm-writtingwell--sentence-id-indices
                      (lispm-writtingwell-logic-gap-sentence-id gap)))
                (bounds (and key (cdr (assoc key index-map)))))
           (lispm-writtingwell-logic-gap-create
            :sentence-id (lispm-writtingwell-logic-gap-sentence-id gap)
            :kind (lispm-writtingwell-logic-gap-kind gap)
            :reason (lispm-writtingwell-logic-gap-reason gap)
            :start (car bounds)
            :end (cdr bounds))))
       gaps))))

(provide 'lispm-writtingwell-model)
;;; lispm-writtingwell-model.el ends here
