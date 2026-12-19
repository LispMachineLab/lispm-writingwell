;;; lispm-writingwell-test.el --- Tests for lispm-writingwell -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT test suite for `lispm-writingwell'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-writingwell)

;;; Format auto-detection

(ert-deftest lispm-writingwell-detect-format-from-extensions ()
  (should (eq 'org (lispm-writingwell-detect-format "" "notes.org")))
  (should (eq 'markdown (lispm-writingwell-detect-format "" "draft.md")))
  (should (eq 'markdown (lispm-writingwell-detect-format "" "draft.mkd")))
  (should (eq 'latex (lispm-writingwell-detect-format "" "paper.tex"))))

(ert-deftest lispm-writingwell-detect-format-from-content ()
  (should (eq 'org (lispm-writingwell-detect-format "#+TITLE: Demo\n* Intro\nHello.")))
  (should (eq 'markdown (lispm-writingwell-detect-format "# Heading\n\n```lisp\n(+ 1 2)\n```")))
  (should (eq 'latex (lispm-writingwell-detect-format
                      "\\documentclass{article}\n\\begin{document}\n\\section{Intro}\n\\end{document}"))))

;;; Sentence segmentation

(ert-deftest lispm-writingwell-split-sentences-english-and-cjk ()
  (let* ((text "Hello world. Second sentence! 你好世界。Trailing draft")
         (sentences (lispm-writingwell-split-sentences text)))
    (should (= 4 (length sentences)))
    (should (equal "Hello world." (lispm-writingwell-sentence-text (nth 0 sentences))))
    (should (lispm-writingwell-sentence-complete-p (nth 0 sentences)))
    (should (= 1 (lispm-writingwell-sentence-start (nth 0 sentences))))
    (should (equal "Second sentence!" (lispm-writingwell-sentence-text (nth 1 sentences))))
    (should (lispm-writingwell-sentence-complete-p (nth 1 sentences)))
    (should (equal "你好世界。" (lispm-writingwell-sentence-text (nth 2 sentences))))
    (should (lispm-writingwell-sentence-complete-p (nth 2 sentences)))
    (should (equal "Trailing draft" (lispm-writingwell-sentence-text (nth 3 sentences))))
    (should-not (lispm-writingwell-sentence-complete-p (nth 3 sentences)))))

(ert-deftest lispm-writingwell-split-sentences-skips-code-blocks ()
  (let* ((text "Intro sentence.\n```elisp\n(message \"not prose.\")\n```\nClosing sentence.")
         (sentences (lispm-writingwell-split-sentences text)))
    (should (= 2 (length sentences)))
    (should (equal "Intro sentence." (lispm-writingwell-sentence-text (nth 0 sentences))))
    (should (equal "Closing sentence." (lispm-writingwell-sentence-text (nth 1 sentences))))))

;;; Deterministic S-exp parser

(ert-deftest lispm-writingwell-parse-analysis-ok-and-issues ()
  (should (null (lispm-writingwell-parse-analysis "(ok)")))
  (let ((issues (lispm-writingwell-parse-analysis
                 "```lisp\n(analysis (word :span \"recieve\" :fix (\"receive\") :gloss \"to be given\") (syntax :span \"He go\" :fix \"He goes\" :note \"3rd-person singular\"))\n```")))
    (should (= 2 (length issues)))
    (should (lispm-writingwell-word-issue-p (nth 0 issues)))
    (should (equal "recieve" (lispm-writingwell-issue-span (nth 0 issues))))
    (should (equal '("receive") (lispm-writingwell-issue-fixes (nth 0 issues))))
    (should (equal "to be given" (lispm-writingwell-issue-gloss (nth 0 issues))))
    (should (lispm-writingwell-syntax-issue-p (nth 1 issues)))
    (should (equal "He go" (lispm-writingwell-issue-span (nth 1 issues))))
    (should (equal '("He goes") (lispm-writingwell-issue-fixes (nth 1 issues))))))

(ert-deftest lispm-writingwell-parse-synonyms-valid ()
  (let ((res (lispm-writingwell-parse-synonyms
              "(synonyms :word \"fast\" :items ((\"rapid\" \"quick\") (\"swift\" \"speedy\")))")))
    (should (equal "fast" (car res)))
    (should (= 2 (length (cdr res))))
    (should (equal "rapid" (lispm-writingwell-synonym-word (car (cdr res)))))
    (should (equal "quick" (lispm-writingwell-synonym-gloss (car (cdr res)))))))

(ert-deftest lispm-writingwell-parse-errors-are-structured ()
  (should-error (lispm-writingwell-parse-analysis "(unterminated")
                :type 'lispm-writingwell-parse-error)
  (should-error (lispm-writingwell-parse-analysis "(unexpected 123)")
                :type 'lispm-writingwell-schema-error)
  (should-error (lispm-writingwell-parse-synonyms "(ok)")
                :type 'lispm-writingwell-schema-error))

;;; Renderers (Org, Markdown, LaTeX)

(ert-deftest lispm-writingwell-render-formats-into-preview ()
  (let ((lispm-writingwell-prefer-pandoc nil)
        (buf (generate-new-buffer " *ww-test-preview*")))
    (unwind-protect
        (progn
          (lispm-writingwell-render-update buf "# Title\n\nHello **world**." 'markdown)
          (with-current-buffer buf
            (should (string-match-p "Title" (buffer-string)))
            (should (string-match-p "world" (buffer-string))))
          (lispm-writingwell-render-update buf "* Org Head\nBody text." 'org)
          (with-current-buffer buf
            (should (string-match-p "Org Head" (buffer-string))))
          (lispm-writingwell-render-update
           buf "\\documentclass{article}\n\\begin{document}\n\\section{Alpha}\nMath $x+1$.\n\\end{document}"
           'latex)
          (with-current-buffer buf
            (should (string-match-p "Alpha" (buffer-string)))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

;;; End-to-end interactive session: overlays, click inspection, synonyms, caching, auto-mode

(defun lispm-writingwell-test--button-labels ()
  "Collect all `lispm-ui-label' text properties in the current buffer."
  (let ((labels nil)
        (pos (point-min)))
    (while (< pos (point-max))
      (when-let* ((lbl (get-text-property pos 'lispm-ui-label)))
        (push lbl labels))
      (setq pos (or (next-single-property-change pos 'lispm-ui-label)
                    (point-max))))
    (nreverse labels)))

(ert-deftest lispm-writingwell-end-to-end-session ()
  (let* ((analysis-calls 0)
         (synonym-calls 0)
         (lispm-writingwell-prefer-pandoc nil)
         (lispm-writingwell-request-function
          (lambda (kind payload callback)
            (pcase kind
              ('analysis
               (setq analysis-calls (1+ analysis-calls))
               (let ((txt (plist-get payload :text)))
                 (if (string-match-p "recieve" txt)
                     (funcall callback :ok
                              "(analysis (word :span \"recieve\" :fix (\"receive\") :gloss \"to be given something\") (syntax :span \"He go\" :fix \"He goes\" :note \"3rd-person singular\"))")
                   (funcall callback :ok "(ok)"))))
              ('synonyms
               (setq synonym-calls (1+ synonym-calls))
               (funcall callback :ok
                        "(synonyms :word \"fast\" :items ((\"rapid\" \"very quick\") (\"swift\" \"effortlessly fast\")))")))
            nil))
         (session (lispm-writingwell)))
    (unwind-protect
        (let ((ed (lispm-writingwell-session-editor-buffer session))
              (sug (lispm-writingwell-session-suggestions-buffer session))
              (prev (lispm-writingwell-session-preview-buffer session)))
          (with-current-buffer ed
            (erase-buffer)
            (insert "He go fast to recieve it.")
            (lispm-writingwell-analyze-all)
            ;; Analysis ran once and created both red and yellow overlays.
            (should (= 1 analysis-calls))
            (let ((issues (lispm-writingwell-ui-all-issues ed)))
              (should (= 2 (length issues)))
              (should (seq-some #'lispm-writingwell-word-issue-p issues))
              (should (seq-some #'lispm-writingwell-syntax-issue-p issues)))
            ;; Re-analyzing unchanged sentence hits cache (0 extra AI calls).
            (lispm-writingwell-analyze-all)
            (should (= 1 analysis-calls))
            ;; Inspect red word -> shows correct word & gloss, no global issues list.
            (goto-char (point-min))
            (search-forward "rec")
            (lispm-writingwell-inspect-at-point)
            (with-current-buffer sug
              (should (string-match-p "WORD ERROR" (buffer-string)))
              (should-not (string-match-p "Document Issues" (buffer-string)))
              (should (member "receive" (lispm-writingwell-test--button-labels)))
              (should (string-match-p "to be given something" (buffer-string))))
            ;; Inspect yellow syntax issue -> shows grammar note & fix.
            (goto-char (point-min))
            (search-forward "He ")
            (lispm-writingwell-inspect-at-point)
            (with-current-buffer sug
              (should (string-match-p "SYNTAX" (buffer-string)))
              (should (member "He goes" (lispm-writingwell-test--button-labels))))
            ;; Inspect unmarked word "fast" -> fetches & displays synonyms.
            (goto-char (point-min))
            (search-forward "fa")
            (lispm-writingwell-inspect-at-point)
            (should (= 1 synonym-calls))
            (with-current-buffer sug
              (should (string-match-p "SYNONYMS" (buffer-string)))
              (should (string-match-p "very quick" (buffer-string)))
              (let ((labels (lispm-writingwell-test--button-labels)))
                (should (member "rapid" labels))
                (should (member "swift" labels))))
            ;; Auto-switch mode to Org when Org syntax is written.
            (erase-buffer)
            (insert "#+TITLE: Org Mode Test\n* Heading\nBody.")
            (lispm-writingwell--sync-format session)
            (should (eq 'org (lispm-writingwell-session-format session)))
            (should (derived-mode-p 'org-mode))
            (lispm-writingwell-refresh-preview)
            (with-current-buffer prev
              (should (string-match-p "Heading" (buffer-string))))))
      (with-current-buffer (lispm-writingwell-session-editor-buffer session)
        (lispm-writingwell-quit))
      (when (buffer-live-p (lispm-writingwell-session-editor-buffer session))
        (kill-buffer (lispm-writingwell-session-editor-buffer session))))))

(ert-deftest lispm-writingwell-parse-writingwell-core-format ()
  (let* ((ok-raw "(ok (lexical :words 5 :unique 5) (score :overall 95.4 :cefr \"C2\"))")
         (an-raw "(analysis (word :span \"recieve\" :start 14 :end 21 :fix (\"receive\") :gloss \"typo\") (syntax :span \"go\" :start 3 :end 5 :fix \"goes\" :note \"agreement\") (logic-gap :sentence \"s2\" :kind unsupported-conclusion :reason \"no link\") (lexical :words 6) (score :overall 58.4 :cefr \"A2\"))")
         (issues (lispm-writingwell-parse-analysis an-raw))
         (score (lispm-writingwell-parse-score ok-raw)))
    (should (null (lispm-writingwell-parse-analysis ok-raw)))
    (should (= 2 (length issues)))
    (should (equal "C2" (plist-get score :cefr)))
    (should (= 14 (lispm-writingwell-issue-start (nth 0 issues))))
    (should (= 21 (lispm-writingwell-issue-end (nth 0 issues))))))

(ert-deftest lispm-writingwell-native-writingwell-core-e2e ()
  (skip-unless (lispm-writingwell-core--try-load-existing))
  (let ((lispm-writingwell-request-function nil)
        (issues nil)
        (syns nil)
        (sentence (car (lispm-writingwell-split-sentences "He go fast to recieve a apple."))))
    (lispm-writingwell-ai-analyze-sentence
     sentence 'markdown
     (lambda (status data)
       (should (eq status :ok))
       (setq issues data)))
    (lispm-writingwell-ai-fetch-synonyms
     "fast" "He runs fast."
     (lambda (status data)
       (should (eq status :ok))
       (setq syns data)))
    (let ((deadline (+ (float-time) 5.0)))
      (while (and (or (null issues) (null syns)) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (should (seq-some (lambda (i)
                        (and (lispm-writingwell-word-issue-p i)
                             (equal "recieve" (lispm-writingwell-issue-span i))
                             (member "receive" (lispm-writingwell-issue-fixes i))))
                      issues))
    (should (seq-some #'lispm-writingwell-syntax-issue-p issues))
    (should (> (length syns) 0))))

(ert-deftest lispm-writingwell-parse-document-report-and-logic-gaps ()
  (let* ((raw "(analysis (word :span \"systm\" :start 4 :end 9 :fix (\"system\") :gloss \"typo\") (logic-gap :sentence \"p1_s2\" :kind contradiction :reason \"Contradicts previous claim.\") (lexical :words 14 :unique 12) (syntax-stats :sentences 2 :fk-grade 8.4) (discourse :paragraphs 1 :cohesion 0.5) (score :overall 76.0 :lexical 79.0 :grammar 100.0 :syntax 85.0 :logic 70.0 :cefr \"B1\"))")
         (text "The systm is fast. However, the system is slow.")
         (report (lispm-writingwell-parse-document-report raw))
         (located (lispm-writingwell-locate-logic-gaps
                   text (lispm-writingwell-doc-report-logic-gaps report)))
         (score (lispm-writingwell-doc-report-score report)))
    (should (= 1 (length (lispm-writingwell-doc-report-issues report))))
    (should (= 1 (length located)))
    (should (eq 'contradiction (lispm-writingwell-logic-gap-kind (car located))))
    (should (equal "Contradiction"
                   (lispm-writingwell-logic-gap-label
                    (lispm-writingwell-logic-gap-kind (car located)))))
    (should (integerp (lispm-writingwell-logic-gap-start (car located))))
    (should (equal "However, the system is slow."
                   (substring text
                              (1- (lispm-writingwell-logic-gap-start (car located)))
                              (1- (lispm-writingwell-logic-gap-end (car located))))))
    (should (lispm-writingwell-score-p score))
    (should (equal "B1" (lispm-writingwell-score-cefr score)))))

(ert-deftest lispm-writingwell-cefr-info-and-radar-svg ()
  (let* ((info (lispm-writingwell-cefr-info "B1"))
         (score (lispm-writingwell-score-create
                 :overall 82.0 :lexical 79.0 :grammar 100.0
                 :syntax 85.0 :logic 76.0 :human 68.0 :cefr "B2"))
         (svg (lispm-writingwell-ui-radar-svg score)))
    (should (equal "Intermediate" (plist-get info :title)))
    (should (string-match-p "IELTS" (plist-get info :desc)))
    (should (string-prefix-p "<svg " svg))
    (dolist (axis '("Vocabulary 79" "Grammar 100" "Style 85" "Flow 76" "Human 68"))
      (should (string-match-p (regexp-quote axis) svg)))))

(ert-deftest lispm-writingwell-review-tab-cefr-and-ignore-all ()
  (let* ((tmp-ignore (make-temp-file "ww-ignore-test-" nil ".eld"))
         (lispm-writingwell-ignored-words-file tmp-ignore)
         (lispm-writingwell-prefer-pandoc nil)
         (lispm-writingwell-request-function
          (lambda (kind payload callback)
            (pcase kind
              ('analysis
               (if (string-match-p "LispM" (or (plist-get payload :text) ""))
                   (funcall callback :ok
                            "(analysis (word :span \"LispM\" :fix (\"Lisp\") :gloss \"Unknown word\"))")
                 (funcall callback :ok "(ok)")))
              ('document-analysis
               (funcall callback :ok
                        "(analysis (word :span \"LispM\" :fix (\"Lisp\") :gloss \"Unknown word\") (logic-gap :sentence \"p1_s2\" :kind topic-jump :reason \"Sudden topic shift.\") (lexical :words 12) (syntax-stats :sentences 2 :fk-grade 7.2) (score :overall 74.0 :lexical 80.0 :grammar 90.0 :syntax 75.0 :logic 60.0 :cefr \"B1\"))")))
            nil))
         (session (lispm-writingwell)))
    (unwind-protect
        (let ((ed (lispm-writingwell-session-editor-buffer session))
              (rev (lispm-writingwell-session-review-buffer session)))
          (with-current-buffer ed
            (erase-buffer)
            (insert "LispM runs fast. Bicycles are blue.")
            (lispm-writingwell-analyze-all)
            ;; Toggle Review tab and expand CEFR explanation card.
            (lispm-writingwell-toggle-review)
            (should (eq 'review (lispm-writingwell-session-right-tab session)))
            (setf (lispm-writingwell-session-cefr-expanded-p session) t)
            (lispm-writingwell--refresh-review session)
            (with-current-buffer rev
              (should (string-match-p "Document Review · 74" (buffer-string)))
              (should (string-match-p "CEFR B1 · Intermediate" (buffer-string)))
              (should (member "Topic Jump" (lispm-writingwell-test--button-labels)))
              (should (string-match-p "Sudden topic shift." (buffer-string))))
            ;; Ignore All removes the spelling overlay and persists to disk.
            (should (= 1 (length (lispm-writingwell-ui-all-issues ed))))
            (lispm-writingwell--ignore-word-in-session session "LispM")
            (should (= 0 (length (lispm-writingwell-ui-all-issues ed))))
            (should (member "lispm" (lispm-writingwell--load-ignored-words)))))
      (with-current-buffer (lispm-writingwell-session-editor-buffer session)
        (lispm-writingwell-quit))
      (when (buffer-live-p (lispm-writingwell-session-editor-buffer session))
        (kill-buffer (lispm-writingwell-session-editor-buffer session)))
      (ignore-errors (delete-file tmp-ignore)))))

(provide 'lispm-writingwell-test)
;;; lispm-writingwell-test.el ends here
