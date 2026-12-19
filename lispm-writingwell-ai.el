;;; lispm-writingwell-ai.el --- Zero-LLM native writingwell-core engine -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writingwell
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1") (lispm-sdk "0.29.0"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Zero-LLM English writing analyzer for `lispm-writingwell', backed by
;; the native Rust Emacs Dynamic Module from `RyanKung/writingwell-core'
;; (`libwritingwell_native.dylib' / `.so').  Downloads and SHA-256 verifies
;; the pinned prebuilt archive asynchronously on first use when not already
;; cached on disk.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-writingwell-model)

(declare-function writingwell-native-analyze "writingwell-native" (text &optional format))
(declare-function writingwell-native-synonyms "writingwell-native"
                  (word &optional sentence limit format))
(declare-function writingwell-native-score "writingwell-native" (text &optional format))
(declare-function writingwell-native-export-prolog "writingwell-native" (text))

(defgroup lispm-writingwell-core nil
  "Native writingwell-core engine configuration."
  :group 'lispm-writingwell
  :prefix "lispm-writingwell-")

(defconst lispm-writingwell-core-version "v0.1.0"
  "Pinned `writingwell-core' release tag.")

(defconst lispm-writingwell-core-release-url
  "https://github.com/RyanKung/writingwell-core/releases/download"
  "Base GitHub releases download URL for `writingwell-core'.")

(defconst lispm-writingwell-core-pinned-sha256
  '(("aarch64-apple-darwin"
     . "bea99a3820828616531c813e69b4e214b5394717b163043721e85b94fa17f6ca")
    ("x86_64-unknown-linux-gnu"
     . "082f3ccfea13b2f64020c8b2d2dfed04f7ef48ae00d620e522c6cd22befbdbaa"))
  "Pinned SHA-256 digests for `writingwell-core' v0.1.0 release tarballs.")

(defcustom lispm-writingwell-core-module-path nil
  "Explicit path to `libwritingwell_native.dylib' or `.so'.
When nil, loads from `lispm-writingwell-core-cache-directory' or
downloads the pinned prebuilt release archive automatically."
  :type '(choice (const :tag "Auto (cached or download)" nil)
                 (file :tag "Module path"))
  :group 'lispm-writingwell-core)

(defcustom lispm-writingwell-core-cache-directory
  (locate-user-emacs-file "lispm-writingwell")
  "Directory where unpacked `writingwell-core' prebuilt releases are cached."
  :type 'directory
  :group 'lispm-writingwell-core)

(defcustom lispm-writingwell-core-synonym-limit 6
  "Maximum number of synonyms returned for an inspected word."
  :type 'integer
  :group 'lispm-writingwell-core)

(defvar lispm-writingwell-request-function nil
  "Optional override for testing or custom analyzer backends.
When non-nil, called as (FUNCALL FN KIND PAYLOAD CALLBACK) where KIND
is `analysis' or `synonyms', PAYLOAD is a plist, and CALLBACK is
\(lambda (STATUS DATA)) with STATUS `:ok' or `:error'.")

(defvar lispm-writingwell-core--download-process nil
  "Active background download process for `writingwell-core', if any.")

(defvar lispm-writingwell-core--waiters nil
  "Callbacks waiting for `writingwell-core' download and load to finish.")

;;; Platform target and cached path helpers

(defun lispm-writingwell-core--target ()
  "Return the supported `writingwell-core' target triple for this Emacs."
  (cond
   ((string-match-p "\\`\\(?:aarch64\\|arm64\\)-apple-darwin" system-configuration)
    "aarch64-apple-darwin")
   ((string-match-p "\\`x86_64-[^-]+-linux-gnu\\'" system-configuration)
    "x86_64-unknown-linux-gnu")
   (t nil)))

(defun lispm-writingwell-core--lib-ext (target)
  "Return shared library extension for TARGET."
  (if (string-suffix-p "-apple-darwin" target) "dylib" "so"))

(defun lispm-writingwell-core--cached-module-path ()
  "Return expected path to the cached native dynamic module, or nil."
  (when-let* ((target (lispm-writingwell-core--target)))
    (expand-file-name
     (format "%s/writingwell-%s/emacs/libwritingwell_native.%s"
             lispm-writingwell-core-version
             target
             (lispm-writingwell-core--lib-ext target))
     lispm-writingwell-core-cache-directory)))

(defun lispm-writingwell-core-loaded-p ()
  "Return non-nil if the `writingwell-native' dynamic module is loaded."
  (and (fboundp 'writingwell-native-analyze)
       (fboundp 'writingwell-native-synonyms)
       t))

(defun lispm-writingwell-core-loading-p ()
  "Return non-nil while `writingwell-core' is actively downloading."
  (and (processp lispm-writingwell-core--download-process)
       (process-live-p lispm-writingwell-core--download-process)
       t))

(defun lispm-writingwell-core--try-load-existing ()
  "Attempt to load `writingwell-native' from disk if already present.
Returns non-nil when loaded."
  (or (lispm-writingwell-core-loaded-p)
      (when-let* ((path (or (and (stringp lispm-writingwell-core-module-path)
                                 (file-readable-p lispm-writingwell-core-module-path)
                                 lispm-writingwell-core-module-path)
                            (let ((cached (lispm-writingwell-core--cached-module-path)))
                              (and cached (file-readable-p cached) cached)))))
        (module-load path)
        (lispm-writingwell-core-loaded-p))))

(defun lispm-writingwell-core--sha256-file (file)
  "Return lowercase hex SHA-256 digest of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun lispm-writingwell-core--finish-waiters (status message)
  "Notify all pending waiters with STATUS (`:ok' or `:error') and MESSAGE."
  (let ((waiters (nreverse lispm-writingwell-core--waiters)))
    (setq lispm-writingwell-core--waiters nil)
    (dolist (fn waiters)
      (funcall fn status message))))

(defun lispm-writingwell-core--download-async (callback)
  "Download, verify, unpack, and load `writingwell-core' asynchronously.
Invokes CALLBACK with (:ok nil) or (:error MESSAGE)."
  (push callback lispm-writingwell-core--waiters)
  (unless (and (processp lispm-writingwell-core--download-process)
               (process-live-p lispm-writingwell-core--download-process))
    (let* ((target (lispm-writingwell-core--target))
           (expected (and target (cdr (assoc target lispm-writingwell-core-pinned-sha256 #'equal)))))
      (if (not (and target expected))
          (lispm-writingwell-core--finish-waiters
           :error (format "No prebuilt writingwell-core archive for %s; set `lispm-writingwell-core-module-path'"
                          system-configuration))
        (let* ((dest-dir (expand-file-name lispm-writingwell-core-version
                                           lispm-writingwell-core-cache-directory))
               (archive (expand-file-name (format "writingwell-%s.tar.gz" target) dest-dir))
               (url (format "%s/%s/writingwell-%s.tar.gz"
                            lispm-writingwell-core-release-url
                            lispm-writingwell-core-version
                            target)))
          (make-directory dest-dir t)
          (setq lispm-writingwell-core--download-process
                (make-process
                 :name "writingwell-core-download"
                 :buffer nil
                 :noquery t
                 :command (list "curl" "-fsSL" "--max-time" "180" "-o" archive url)
                 :sentinel
                 (lambda (proc _event)
                   (when (memq (process-status proc) '(exit signal))
                     (setq lispm-writingwell-core--download-process nil)
                     (if (/= (process-exit-status proc) 0)
                         (progn
                           (ignore-errors (delete-file archive))
                           (lispm-writingwell-core--finish-waiters
                            :error (format "Failed to download writingwell-core from %s" url)))
                       (let ((actual (lispm-writingwell-core--sha256-file archive)))
                         (if (not (equal actual expected))
                             (progn
                               (ignore-errors (delete-file archive))
                               (lispm-writingwell-core--finish-waiters
                                :error (format "SHA-256 mismatch for writingwell-core (expected %s, got %s)"
                                               expected actual)))
                           (let ((rc (call-process "tar" nil nil nil "-xzf" archive "-C" dest-dir)))
                             (ignore-errors (delete-file archive))
                             (if (/= rc 0)
                                 (lispm-writingwell-core--finish-waiters
                                  :error "Failed to unpack writingwell-core archive")
                               (condition-case err
                                   (if (lispm-writingwell-core--try-load-existing)
                                       (lispm-writingwell-core--finish-waiters :ok nil)
                                     (lispm-writingwell-core--finish-waiters
                                      :error "Unpacked archive missing libwritingwell_native"))
                                 (error
                                  (lispm-writingwell-core--finish-waiters
                                   :error (error-message-string err))))))))))))))))))

(defun lispm-writingwell-core-ensure (callback)
  "Ensure `writingwell-native' is loaded, then invoke CALLBACK with STATUS MESSAGE."
  (if (lispm-writingwell-core--try-load-existing)
      (funcall callback :ok nil)
    (lispm-writingwell-core--download-async callback)))

;;;###autoload
(defun lispm-writingwell-core-install ()
  "Download and load the pinned `writingwell-core' native Emacs module."
  (interactive)
  (message "Installing writingwell-core %s..." lispm-writingwell-core-version)
  (lispm-writingwell-core-ensure
   (lambda (status msg)
     (if (eq status :ok)
         (message "writingwell-core %s ready." lispm-writingwell-core-version)
       (message "writingwell-core install failed: %s" msg)))))

;;; Public async analysis API

(defun lispm-writingwell-ai-provider-label ()
  "Return a concise display label for the active writing analyzer."
  (cond
   ((functionp lispm-writingwell-request-function) "custom")
   ((lispm-writingwell-core-loaded-p)
    (format "writingwell-core %s" lispm-writingwell-core-version))
   ((and (processp lispm-writingwell-core--download-process)
         (process-live-p lispm-writingwell-core--download-process))
    "writingwell-core (downloading...)")
   (t
    (format "writingwell-core %s" lispm-writingwell-core-version))))

(defun lispm-writingwell-ai-cancel (handle)
  "Cancel an in-flight request HANDLE."
  (cond
   ((processp handle)
    (when (process-live-p handle)
      (delete-process handle)))
   ((timerp handle)
    (cancel-timer handle))
   ((functionp handle)
    (funcall handle))))

(defun lispm-writingwell-ai--run-native (kind payload callback)
  "Execute KIND and PAYLOAD on `writingwell-native', invoking CALLBACK."
  (run-at-time
   0 nil
   (lambda ()
     (condition-case err
         (let ((raw (pcase kind
                      ((or 'analysis 'document-analysis)
                       (writingwell-native-analyze (or (plist-get payload :text) "")))
                      ('synonyms
                       (writingwell-native-synonyms
                        (or (plist-get payload :word) "")
                        (or (plist-get payload :context) "")
                        lispm-writingwell-core-synonym-limit))
                      (_ "(ok)"))))
           (funcall callback :ok raw))
       (error
        (funcall callback :error (error-message-string err)))))))

(defun lispm-writingwell-ai--dispatch (kind payload callback)
  "Route KIND and PAYLOAD through `writingwell-core' to CALLBACK."
  (if (functionp lispm-writingwell-request-function)
      (funcall lispm-writingwell-request-function kind payload callback)
    (if (lispm-writingwell-core--try-load-existing)
        (lispm-writingwell-ai--run-native kind payload callback)
      (lispm-writingwell-core-ensure
       (lambda (status msg)
         (if (eq status :ok)
             (lispm-writingwell-ai--run-native kind payload callback)
           (funcall callback :error msg))))
      nil)))

(defun lispm-writingwell-ai-analyze-sentence (sentence format callback)
  "Asynchronously analyze SENTENCE in FORMAT and invoke CALLBACK.
CALLBACK is called as (CALLBACK STATUS RESULT) where STATUS is `:ok'
with a list of located `lispm-writingwell-issue' structs, or `:error'
with an error message string.  Returns a cancellable handle."
  (let* ((payload (list :text (lispm-writingwell-sentence-text sentence)
                        :format format))
         (wrapped
          (lambda (status data)
            (if (eq status :ok)
                (condition-case err
                    (let* ((raw-issues (lispm-writingwell-parse-analysis data))
                           (located (lispm-writingwell-locate-issues sentence raw-issues)))
                      (funcall callback :ok located))
                  (lispm-writingwell-error
                   (funcall callback :error (error-message-string err))))
              (funcall callback :error (format "%s" data))))))
    (lispm-writingwell-ai--dispatch 'analysis payload wrapped)))

(defun lispm-writingwell-ai-analyze-document (text format callback)
  "Asynchronously analyze full document TEXT in FORMAT and invoke CALLBACK.
CALLBACK is called as (CALLBACK STATUS RESULT) where STATUS is `:ok'
with a `lispm-writingwell-doc-report' (with located logic gaps), or
`:error' with an error message string.  Returns a cancellable handle."
  (let* ((source (or text ""))
         (payload (list :text source :format format))
         (wrapped
          (lambda (status data)
            (if (eq status :ok)
                (condition-case err
                    (let* ((report (lispm-writingwell-parse-document-report data))
                           (located-gaps
                            (lispm-writingwell-locate-logic-gaps
                             source
                             (lispm-writingwell-doc-report-logic-gaps report))))
                      (setf (lispm-writingwell-doc-report-logic-gaps report)
                            located-gaps)
                      (funcall callback :ok report))
                  (lispm-writingwell-error
                   (funcall callback :error (error-message-string err))))
              (funcall callback :error (format "%s" data))))))
    (lispm-writingwell-ai--dispatch 'document-analysis payload wrapped)))

(defun lispm-writingwell-ai-fetch-synonyms (word context callback)
  "Asynchronously fetch synonyms for WORD given CONTEXT and invoke CALLBACK.
CALLBACK is called as (CALLBACK STATUS RESULT) where STATUS is `:ok'
with a list of `lispm-writingwell-synonym' structs, or `:error' with
an error message string.  Returns a cancellable handle."
  (let* ((payload (list :word word :context (or context "")))
         (wrapped
          (lambda (status data)
            (if (eq status :ok)
                (condition-case err
                    (let ((parsed (lispm-writingwell-parse-synonyms data)))
                      (funcall callback :ok (cdr parsed)))
                  (lispm-writingwell-error
                   (funcall callback :error (error-message-string err))))
              (funcall callback :error (format "%s" data))))))
    (lispm-writingwell-ai--dispatch 'synonyms payload wrapped)))

(provide 'lispm-writingwell-ai)
;;; lispm-writingwell-ai.el ends here
