;;; run-bench.el --- Benchmark writingwell-core vs LLM proofreading -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Reproducible benchmark comparing `writingwell-core' (native Rust module)
;; against an LLM backend (`OPENAI_API_KEY' / `BENCH_API_URL' / `BENCH_MODEL')
;; on `bench/dataset.eld'.
;;
;; Usage:
;;   emacs -Q --batch -L . -L ../lispm/sdk -l bench/run-bench.el -f lispm-writingwell-bench-main
;;
;; Set BENCH_LLM=1 with OPENAI_API_KEY (and optional BENCH_API_URL, BENCH_MODEL)
;; to include live LLM measurements alongside `writingwell-core'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'lispm-writingwell-model)
(require 'lispm-writingwell-ai)

(defconst lispm-writingwell-bench--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory holding the benchmark dataset and runner.")

(defun lispm-writingwell-bench--read-dataset ()
  "Read labeled cases from `bench/dataset.eld'."
  (let ((file (expand-file-name "dataset.eld" lispm-writingwell-bench--dir)))
    (with-temp-buffer
      (insert-file-contents file)
      (read (current-buffer)))))

(defun lispm-writingwell-bench--percentile (sorted-values p)
  "Return the P-th percentile (0..100) from non-empty SORTED-VALUES."
  (if (null sorted-values)
      0.0
    (let* ((n (length sorted-values))
           (idx (min (1- n) (max 0 (floor (* (/ p 100.0) (1- n)))))))
      (nth idx sorted-values))))

(defun lispm-writingwell-bench--issue-matches-p (issue expected)
  "Return non-nil if ISSUE matches EXPECTED pair (KIND SPAN)."
  (let ((exp-span (downcase (cadr expected)))
        (got-span (downcase (lispm-writingwell-issue-span issue))))
    (or (equal got-span exp-span)
        (string-search exp-span got-span)
        (string-search got-span exp-span))))

(defun lispm-writingwell-bench--score-case (issues expected)
  "Return plist (:tp :fp :fn) comparing ISSUES against EXPECTED pairs."
  (let ((matched-exp nil)
        (tp 0)
        (fp 0))
    (dolist (iss issues)
      (let ((hit (seq-find (lambda (e)
                             (and (not (memq e matched-exp))
                                  (lispm-writingwell-bench--issue-matches-p iss e)))
                           expected)))
        (if hit
            (progn (push hit matched-exp) (setq tp (1+ tp)))
          (setq fp (1+ fp)))))
    (list :tp tp :fp fp :fn (- (length expected) (length matched-exp)))))

(defun lispm-writingwell-bench--eval-engine (name fn dataset)
  "Evaluate engine NAME calling FN on each case text in DATASET.
FN returns plist (:raw SEXP-STRING :tokens-in N :tokens-out N :error MSG)."
  (let ((latencies nil)
        (tp 0) (fp 0) (fn-count 0)
        (clean-total 0) (clean-fp 0)
        (parse-errors 0)
        (tokens-in 0) (tokens-out 0)
        (first-outputs (make-hash-table :test #'equal))
        (det-matches 0))
    ;; Warmup 1 call for native engine fairness.
    (funcall fn "Warmup sentence.")
    (dolist (item dataset)
      (let* ((id (plist-get item :id))
             (text (plist-get item :text))
             (expected (plist-get item :expect))
             (t0 (float-time))
             (res (funcall fn text))
             (ms (* 1000.0 (- (float-time) t0)))
             (raw (plist-get res :raw)))
        (push ms latencies)
        (setq tokens-in (+ tokens-in (or (plist-get res :tokens-in) 0)))
        (setq tokens-out (+ tokens-out (or (plist-get res :tokens-out) 0)))
        (puthash id raw first-outputs)
        (if (plist-get res :error)
            (setq parse-errors (1+ parse-errors))
          (condition-case _err
              (let* ((issues (lispm-writingwell-parse-analysis raw))
                     (sc (lispm-writingwell-bench--score-case issues expected)))
                (setq tp (+ tp (plist-get sc :tp)))
                (setq fp (+ fp (plist-get sc :fp)))
                (setq fn-count (+ fn-count (plist-get sc :fn)))
                (when (null expected)
                  (setq clean-total (1+ clean-total))
                  (when (> (length issues) 0)
                    (setq clean-fp (1+ clean-fp)))))
            (error
             (setq parse-errors (1+ parse-errors)))))))
    ;; Determinism check on first 5 cases.
    (let ((sample (seq-take dataset 5)))
      (dolist (item sample)
        (let ((res2 (funcall fn (plist-get item :text))))
          (when (equal (plist-get res2 :raw) (gethash (plist-get item :id) first-outputs))
            (setq det-matches (1+ det-matches))))))
    (let* ((sorted (sort (copy-sequence latencies) #'<))
           (ok-cases (- (length dataset) parse-errors))
           (prec (cond ((<= ok-cases 0) 0.0)
                       ((> (+ tp fp) 0) (/ (float tp) (+ tp fp)))
                       (t 1.0)))
           (rec (cond ((<= ok-cases 0) 0.0)
                      ((> (+ tp fn-count) 0) (/ (float tp) (+ tp fn-count)))
                      (t 1.0)))
           (f1 (if (> (+ prec rec) 0) (/ (* 2.0 prec rec) (+ prec rec)) 0.0))
           (fpr (if (> clean-total 0) (/ (float clean-fp) clean-total) 0.0)))
      (list :name name
            :cases (length dataset)
            :p50-ms (lispm-writingwell-bench--percentile sorted 50)
            :p95-ms (lispm-writingwell-bench--percentile sorted 95)
            :mean-ms (/ (apply #'+ 0.0 latencies) (max 1 (length latencies)))
            :tp tp :fp fp :fn fn-count
            :precision prec :recall rec :f1 f1 :fpr fpr
            :parse-errors parse-errors
            :determinism (/ (float det-matches) 5.0)
            :tokens-in tokens-in :tokens-out tokens-out))))

(defun lispm-writingwell-bench--llm-call (url model key text)
  "Synchronously call OpenAI-compatible URL for MODEL with optional KEY on TEXT."
  (let* ((sys "You are a strict proofreading engine. Reply ONLY with one valid Lisp S-expression, no markdown fences, no prose. Schema: if no errors: (ok). If errors: (analysis (word :span \"exact wrong word\" :fix (\"correct\") :gloss \"brief reason\") (syntax :span \"exact wrong phrase\" :fix \"fixed\" :note \"brief reason\")).")
         (body (json-serialize
                `((model . ,model)
                  (temperature . 0)
                  (max_tokens . 256)
                  (messages . [((role . "system") (content . ,sys))
                               ((role . "user") (content . ,text))]))))
         (tmp (make-temp-file "ww-bench-" nil ".json"))
         (args (append (list "-sS" "--noproxy" "*" "--max-time" "45"
                             "-X" "POST"
                             (concat (string-remove-suffix "/" url) "/chat/completions")
                             "-H" "Content-Type: application/json")
                       (when (and (stringp key) (not (string-empty-p key)))
                         (list "-H" (format "Authorization: Bearer %s" key)))
                       (list "--data-binary" (concat "@" tmp))))
         (out ""))
    (unwind-protect
        (progn
          (with-temp-file tmp (insert body))
          (with-temp-buffer
            (let ((rc (apply #'call-process "curl" nil t nil args)))
              (setq out (buffer-string))
              (if (/= rc 0)
                  (list :error (format "curl exit %d" rc))
                (condition-case err
                    (let* ((json (json-parse-string out :object-type 'alist :array-type 'list))
                           (api-err (alist-get 'error json)))
                      (if api-err
                          (list :error (format "%s" (or (alist-get 'message api-err) api-err)))
                        (let* ((usage (alist-get 'usage json))
                               (content (alist-get 'content
                                                   (alist-get 'message
                                                              (car (alist-get 'choices json))))))
                          (list :raw (or content "")
                                :tokens-in (or (alist-get 'prompt_tokens usage) 0)
                                :tokens-out (or (alist-get 'completion_tokens usage) 0)))))
                  (error
                   (list :error (error-message-string err))))))))
      (ignore-errors (delete-file tmp)))))

(defun lispm-writingwell-bench--print-row (r)
  "Print a summary row for benchmark result plist R."
  (princ (format "| %-26s | %8.2f | %8.2f | %5.1f%% | %5.1f%% | %5.1f%% | %4.1f%% | %3d | %5.0f%% | %d / %d |\n"
                 (plist-get r :name)
                 (plist-get r :p50-ms)
                 (plist-get r :p95-ms)
                 (* 100.0 (plist-get r :precision))
                 (* 100.0 (plist-get r :recall))
                 (* 100.0 (plist-get r :f1))
                 (* 100.0 (plist-get r :fpr))
                 (plist-get r :parse-errors)
                 (* 100.0 (plist-get r :determinism))
                 (plist-get r :tokens-in)
                 (plist-get r :tokens-out))))

(defun lispm-writingwell-bench-main ()
  "Run the benchmark suite and print Markdown results."
  (unless (lispm-writingwell-core--try-load-existing)
    (error "writingwell-core native module not installed; run `lispm-writingwell-core-install'"))
  (let* ((dataset (lispm-writingwell-bench--read-dataset))
         (results nil)
         (models-env (getenv "BENCH_MODELS")))
    (push (lispm-writingwell-bench--eval-engine
           "writingwell-core v0.1.0"
           (lambda (text)
             (list :raw (writingwell-native-analyze text)
                   :tokens-in 0 :tokens-out 0))
           dataset)
          results)
    (when (or (equal (getenv "BENCH_LLM") "1")
              (and models-env (not (string-empty-p models-env))))
      (let* ((url (or (getenv "BENCH_API_URL") "http://127.0.0.1:14550/v1"))
             (key (getenv "OPENAI_API_KEY"))
             (models (if (and models-env (not (string-empty-p models-env)))
                         (split-string models-env "," t "[ \t]+")
                       (list (or (getenv "BENCH_MODEL") "gpt-6.1-sol")))))
        (dolist (model models)
          (message "Benchmarking %s..." model)
          (push (lispm-writingwell-bench--eval-engine
                 model
                 (lambda (text)
                   (lispm-writingwell-bench--llm-call url model key text))
                 dataset)
                results))))
    (princ "\n| Engine                     |  p50(ms) |  p95(ms) |  Prec  |  Rec   |   F1   |  FPR  | Err | Determ | Tokens(in/out) |\n")
    (princ "|----------------------------|---------:|---------:|-------:|-------:|-------:|------:|----:|-------:|---------------:|\n")
    (dolist (r (nreverse results))
      (lispm-writingwell-bench--print-row r))))

(provide 'run-bench)
;;; run-bench.el ends here
