;;; lispm-writingwell-ai.el --- Zero-LLM native writingwell-core engine -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writingwell
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1") (lispm-ui "0.14.5"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Zero-LLM English writing analyzer for `lispm-writingwell', backed by
;; the native Rust Emacs Dynamic Module from `RyanKung/writingwell-core'
;; (`libwritingwell_native.dylib' / `.so').  Delegates GitHub Release
;; archive resolution, asynchronous downloading, caching, and SHA-256
;; verification to `lispm-prebuilt', using checksums pinned in
;; `lispm-writingwell-core-sums.eld'.

;;; Code:

(require 'cl-lib)
(require 'lispm-prebuilt)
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

(defcustom lispm-writingwell-core-release-url
  "https://github.com/RyanKung/writingwell-core/releases/download"
  "Base GitHub releases download URL for `writingwell-core'."
  :type 'string
  :group 'lispm-writingwell-core)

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

(defconst lispm-writingwell-core--lisp-directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing `lispm-writingwell-ai.el' and its pin files.")

(defvar lispm-writingwell-core-source 'download
  "Where `writingwell-core' comes from; `download' fetches pinned releases.")

(defvar lispm-writingwell-core-targets
  '("aarch64-apple-darwin" "x86_64-unknown-linux-gnu")
  "Target triples for which `writingwell-core' prebuilt archives are published.")

(defvar lispm-writingwell-core-sums-file
  (expand-file-name "lispm-writingwell-core-sums.eld"
                    lispm-writingwell-core--lisp-directory)
  "File pinning the SHA-256 digests of `writingwell-core' release archives.")

(defun lispm-writingwell-core--archive-files ()
  "Return the unpacked archive entries expected for the current target."
  (when-let* ((target (lispm-prebuilt-target 'lispm-writingwell-core)))
    (list (format "writingwell-%s" target)
          (format "writingwell-%s/emacs/libwritingwell_native%s"
                  target (lispm-prebuilt-suffix target)))))

(lispm-prebuilt-define 'lispm-writingwell-core
  :title "writingwell-core's native module"
  :root lispm-writingwell-core--lisp-directory
  :sources '("lispm-writingwell-core-release.eld")
  :targets (lambda () lispm-writingwell-core-targets)
  :url 'lispm-writingwell-core-release-url
  :source 'lispm-writingwell-core-source
  :release (lambda () lispm-writingwell-core-version)
  :asset "writingwell-%t.tar.gz"
  :files (lambda () (lispm-writingwell-core--archive-files))
  :prebuilt (lambda () lispm-writingwell-core-cache-directory)
  :sums (lambda () lispm-writingwell-core-sums-file))

;;; Platform target and cached path helpers

(defun lispm-writingwell-core--target ()
  "Return the supported `writingwell-core' target triple for this Emacs."
  (lispm-prebuilt-target 'lispm-writingwell-core))

(defun lispm-writingwell-core--module-in-dir (dir)
  "Return the native module file path inside unpacked release DIR, or nil."
  (when-let* ((target (lispm-writingwell-core--target)))
    (expand-file-name
     (format "emacs/libwritingwell_native%s" (lispm-prebuilt-suffix target))
     dir)))

(defun lispm-writingwell-core--cached-module-path ()
  "Return expected path to the cached native dynamic module, or nil."
  (when-let* ((dir (lispm-prebuilt-prebuilt-file 'lispm-writingwell-core)))
    (lispm-writingwell-core--module-in-dir dir)))

(defun lispm-writingwell-core--legacy-cached-module-path ()
  "Return legacy pre-`lispm-prebuilt' cached module path, or nil."
  (when-let* ((target (lispm-writingwell-core--target)))
    (expand-file-name
     (format "%s/writingwell-%s/emacs/libwritingwell_native%s"
             lispm-writingwell-core-version
             target
             (lispm-prebuilt-suffix target))
     lispm-writingwell-core-cache-directory)))

(defun lispm-writingwell-core-loaded-p ()
  "Return non-nil if the `writingwell-native' dynamic module is loaded."
  (and (fboundp 'writingwell-native-analyze)
       (fboundp 'writingwell-native-synonyms)
       t))

(defun lispm-writingwell-core-loading-p ()
  "Return non-nil while `writingwell-core' is actively downloading."
  (lispm-prebuilt-getting-p 'lispm-writingwell-core))

(defun lispm-writingwell-core--load-module-file (path)
  "Load native dynamic module at PATH and return non-nil when ready."
  (when (and (stringp path) (file-readable-p path))
    (module-load path)
    (lispm-writingwell-core-loaded-p)))

(defun lispm-writingwell-core--try-load-existing ()
  "Attempt to load `writingwell-native' from disk if already present.
Returns non-nil when loaded."
  (or (lispm-writingwell-core-loaded-p)
      (when-let* ((path (or (and (stringp lispm-writingwell-core-module-path)
                                 (file-readable-p lispm-writingwell-core-module-path)
                                 lispm-writingwell-core-module-path)
                            (when-let* ((dir (lispm-prebuilt-file 'lispm-writingwell-core)))
                              (lispm-writingwell-core--module-in-dir dir))
                            (let ((legacy (lispm-writingwell-core--legacy-cached-module-path)))
                              (and legacy (file-readable-p legacy) legacy)))))
        (lispm-writingwell-core--load-module-file path))))

(defun lispm-writingwell-core-ensure (callback)
  "Ensure `writingwell-native' is loaded, then invoke CALLBACK with STATUS MESSAGE."
  (if (lispm-writingwell-core--try-load-existing)
      (funcall callback :ok nil)
    (lispm-prebuilt-get
     'lispm-writingwell-core
     (lambda (dir why)
       (if (or why (not dir))
           (funcall callback :error
                    (or why
                        (format "No prebuilt writingwell-core archive for %s; set `lispm-writingwell-core-module-path'"
                                system-configuration)))
         (condition-case err
             (let ((module-path (lispm-writingwell-core--module-in-dir dir)))
               (if (or (lispm-writingwell-core-loaded-p)
                       (lispm-writingwell-core--load-module-file module-path))
                   (funcall callback :ok nil)
                 (funcall callback :error "Unpacked archive missing libwritingwell_native")))
           (error
            (funcall callback :error (error-message-string err)))))))))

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
   ((lispm-writingwell-core-loading-p)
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
