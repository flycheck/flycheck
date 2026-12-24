;;; test-emacs-lisp.el --- Flycheck Specs: Emacs Lisp      -*- lexical-binding: t; -*-

;; Copyright (C) 2017 Flycheck contributors
;; Copyright (C) 2013-2016 Sebastian Wiesner and Flycheck contributors

;; Author: Clément Pit-Claudel <clement.pitclaudel@live.com>

;; This file is not part of GNU Emacs.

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

;; Specs for Emacs Lisp support.

;;; Code:

(require 'flycheck-buttercup)
(require 'test-helpers)
(require 'checkdoc)

(defconst flycheck/excluded-checkdoc-vars
  '(checkdoc-autofix-flag checkdoc-bouncy-flag checkdoc-minor-mode-string)
  "Checkdoc variables that should not be passed to the checker.")

(defun flycheck/custom-var-p (var)
  "Check if VAR is a customization pair describing a variable."
  (eq (cadr var) 'custom-variable))

(defun flycheck/verify-row (checker label)
  "Return the message and face of CHECKER's verification row LABEL, or nil."
  (let ((row (seq-find (lambda (r)
                         (equal (flycheck-verification-result-label r) label))
                       (flycheck-verify-generic-checker checker))))
    (and row (list (flycheck-verification-result-message row)
                   (flycheck-verification-result-face row)))))

(describe "Language Emacs Lisp"

  (describe "Checkdoc"

    (it "exports all customizable variables"
      (let* ((checkdoc-custom-group (get 'checkdoc 'custom-group))
             (checkdoc-custom-pairs
              (seq-filter #'flycheck/custom-var-p checkdoc-custom-group))
             (checkdoc-custom-vars (seq-map #'car checkdoc-custom-pairs))
             (checkdoc-relevant-vars
              (cons 'sentence-end-double-space
                    (seq-difference checkdoc-custom-vars
                                    flycheck/excluded-checkdoc-vars))))
        (expect (seq-sort #'string-lessp flycheck-emacs-lisp-checkdoc-variables)
                :to-equal
                (seq-sort #'string-lessp checkdoc-relevant-vars))))

    (describe "a value saved through Customize before checkdoc loads"
      ;; Customize keeps it as the saved value until the variable is
      ;; defined, and evaluates it only then
      (cl-flet ((checkdoc-sees (saved)
                  (put 'flycheck-test--checkdoc-option 'saved-value
                       (list saved))
                  (unwind-protect
                      (let* ((flycheck-emacs-lisp-checkdoc-variables
                              '(flycheck-test--checkdoc-option))
                             (form
                              `(progn
                                 ,(flycheck-emacs-lisp-checkdoc-variables-form)
                                 (defvar flycheck-test--checkdoc-base "saved")
                                 (defcustom flycheck-test--checkdoc-option
                                   "default"
                                   "An option." :type 'string :group 'emacs)
                                 (princ flycheck-test--checkdoc-option))))
                        (with-temp-buffer
                          (call-process flycheck-this-emacs-executable
                                        nil '(t nil) nil
                                        "-Q" "--batch" "--eval"
                                        (flycheck-sexp-to-string form))
                          (buffer-string)))
                    (put 'flycheck-test--checkdoc-option 'saved-value nil))))
        (it "is passed on for checkdoc to evaluate as it loads"
          ;; By then what it refers to is defined too
          (expect (checkdoc-sees '(upcase flycheck-test--checkdoc-base))
                  :to-equal "SAVED"))

        (it "gives way to the default when it can't be evaluated there"
          ;; A value referring to what only this session defines
          (expect (checkdoc-sees 'flycheck-test--defined-in-session-only)
                  :to-equal "default")))))

  (describe "Trusted content (CVE-2024-53920)"

    (it "disables byte compilation for untrusted files"
      (assume (fboundp 'trusted-content-p) "Requires Emacs 30+")
      (flycheck-buttercup-with-resource-buffer "language/emacs-lisp/warnings.el"
        (emacs-lisp-mode)
        (let ((trusted-content nil))
          (expect (flycheck-may-use-checker 'emacs-lisp)
                  :not :to-be-truthy)
          (expect (flycheck/verify-row 'emacs-lisp "trusted content")
                  :to-equal '("no, see `trusted-content'" (bold warning)))
          ;; Checkdoc doesn't expand macros, so it stays enabled
          (expect (flycheck-may-use-checker 'emacs-lisp-checkdoc)
                  :to-be-truthy)
          (expect (flycheck/verify-row 'emacs-lisp-checkdoc "trusted content")
                  :to-be nil))))

    (it "enables byte compilation for trusted files"
      (assume (fboundp 'trusted-content-p) "Requires Emacs 30+")
      (flycheck-buttercup-with-resource-buffer "language/emacs-lisp/warnings.el"
        (emacs-lisp-mode)
        (expect (flycheck-may-use-checker 'emacs-lisp) :to-be-truthy)
        (expect (flycheck/verify-row 'emacs-lisp "trusted content")
                :to-equal '("yes" success))))

    (it "says a buffer without a file can't be trusted"
      (assume (fboundp 'trusted-content-p) "Requires Emacs 30+")
      ;; Like the *scratch* buffer Emacs starts with
      (flycheck-buttercup-with-temp-buffer
        (lisp-interaction-mode)
        (let ((trusted-content nil))
          (expect (flycheck-may-use-checker 'emacs-lisp) :not :to-be-truthy)
          (expect (flycheck/verify-row 'emacs-lisp "trusted content")
                  :to-equal '("no, buffer visits no file" (bold warning))))))

    (it "does not verify trust without trusted-content-p"
      (assume (not (fboundp 'trusted-content-p)) "Trust is a factor here")
      (flycheck-buttercup-with-resource-buffer "language/emacs-lisp/warnings.el"
        (emacs-lisp-mode)
        (expect (flycheck/verify-row 'emacs-lisp "checkable content")
                :to-equal '("yes" success))
        (expect (flycheck/verify-row 'emacs-lisp "trusted content")
                :to-be nil))))

  (describe "Checker tests"
    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp nil
      (flycheck-buttercup-should-syntax-check
       "language/emacs-lisp/warnings.el" 'emacs-lisp-mode
       '(12 nil info "First sentence should end with punctuation"
            :checker emacs-lisp-checkdoc)
       `(16 6 warning ,(if (version< emacs-version "29")
                            "foobar called with 1 argument, but accepts only 0"
                          "`foobar' called with 1 argument, but accepts only 0")
            :checker emacs-lisp)
       '(13 4 warning "the function `dummy-package-foo' is not known to be defined."
            :checker emacs-lisp)))

    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp
                                         uses-right-major-mode
      (flycheck-buttercup-should-syntax-check
       "language/emacs-lisp/checkdoc-elisp-mode-regression.el" 'emacs-lisp-mode
       '(11 nil info "All variables and subroutines might as well have a documentation string"
            :checker emacs-lisp-checkdoc)))

    (flycheck-buttercup-def-checker-test (emacs-lisp-checkdoc) emacs-lisp
                                         inherits-checkdoc-variables
      (flycheck-buttercup-should-syntax-check
       "language/emacs-lisp/local-checkdoc-variables.el" 'emacs-lisp-mode))

    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp
                                         checks-compressed-file
      (let ((inhibit-message t))
        (flycheck-buttercup-should-syntax-check
         "language/emacs-lisp/warnings.el.gz" 'emacs-lisp-mode
         ;; Checkdoc reads the footer against the name without the .gz
         '(20 nil info "The footer should be: (provide 'warnings.el)\\n;;; warnings.el.gz ends here"
              :checker emacs-lisp-checkdoc)
         '(12 nil info "First sentence should end with punctuation"
              :checker emacs-lisp-checkdoc)
         `(16 6 warning ,(if (version< emacs-version "29")
                              "foobar called with 1 argument, but accepts only 0"
                            "`foobar' called with 1 argument, but accepts only 0")
              :checker emacs-lisp)
         '(13 4 warning "the function `dummy-package-foo' is not known to be defined."
              :checker emacs-lisp))))

    (flycheck-buttercup-def-checker-test emacs-lisp emacs-lisp syntax-error
      (let ((flycheck-disabled-checkers '(emacs-lisp-checkdoc)))
        (flycheck-buttercup-should-syntax-check
         "language/emacs-lisp/syntax-error.el" 'emacs-lisp-mode
         ;; Emacs 29 stopped pointing at the last line it managed to read
         (if (version< emacs-version "29")
             '(3 1 error "End of file during parsing" :checker emacs-lisp)
           '(0 nil error "End of file during parsing" :checker emacs-lisp)))))

    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp
                                         without-file-name
      ;; Regression test for checkdoc in buffers without file names.
      (flycheck-buttercup-with-resource-buffer "language/emacs-lisp/warnings.el"
        (set-visited-file-name nil 'no-query)
        (emacs-lisp-mode)
        (expect (buffer-file-name) :not :to-be-truthy)
        (flycheck-buttercup-buffer-sync)
        (expect flycheck-current-errors :to-be-truthy)))

    (flycheck-buttercup-def-checker-test emacs-lisp-checkdoc emacs-lisp
                                         skips-file-comments-without-file-name
      ;; In a buffer that has no backing file, like an org indirect edit
      ;; buffer, checkdoc should keep the docstring diagnostics but skip the
      ;; file-comment checks, which make no sense there (#2338).  With a file
      ;; the same content also draws complaints about the missing headers.
      (flycheck-buttercup-with-resource-buffer "language/emacs-lisp/checkdoc-headerless.el"
        (set-visited-file-name nil 'no-query)
        (emacs-lisp-mode)
        (let ((flycheck-disabled-checkers '(emacs-lisp)))
          (flycheck-buttercup-buffer-sync)
          (expect flycheck-current-errors :to-be-equal-flycheck-errors
                  (list (flycheck-error-new-at
                         2 nil 'info "First sentence should end with punctuation"
                         :checker 'emacs-lisp-checkdoc
                         :buffer (current-buffer)))))))

    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp
                                         does-not-check-autoloads-buffers
      ;; Regression test ensuring that Emacs Lisp won't check autoload buffers.
      (flycheck-buttercup-with-file-buffer (locate-library "shut-up-autoloads")
        (expect (flycheck-may-use-checker 'emacs-lisp) :not :to-be-truthy)
        (expect (flycheck/verify-row 'emacs-lisp "checkable content")
                :to-equal '("no, autoloads file" (bold warning)))
        (expect (flycheck-may-use-checker 'emacs-lisp-checkdoc) :not :to-be-truthy)
        (expect (flycheck/verify-row 'emacs-lisp-checkdoc "checkable content")
                :to-equal '("no, autoloads file" (bold warning)))))

    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp
                                         checkdoc-does-not-check-manifests
      ;; Flycheck's own manifest, which is real Lisp but is data
      (flycheck-buttercup-with-file-buffer
          (expand-file-name "Eask" flycheck-test-source-directory)
        ;; It would otherwise open in `eask-mode', or `fundamental-mode'
        ;; without that, which no Emacs Lisp checker supports anyway
        (emacs-lisp-mode)
        (expect (flycheck-may-use-checker 'emacs-lisp-checkdoc) :not :to-be-truthy)
        (expect (flycheck/verify-row 'emacs-lisp-checkdoc "checkable content")
                :to-equal '("no, package manifest" (bold warning)))))

    (it "does not checkdoc an Eldev file"
      ;; The name was matched against the whole path, so it never matched
      (flycheck-buttercup-with-temp-buffer
        (setq buffer-file-name (expand-file-name "Eldev" default-directory))
        (emacs-lisp-mode)
        (expect (flycheck--emacs-lisp-checkdoc-enabled-p) :not :to-be-truthy)
        (expect (flycheck/verify-row 'emacs-lisp-checkdoc "checkable content")
                :to-equal '("no, Eldev file" (bold warning)))))

    (it "does not check a dir-locals file"
      (flycheck-buttercup-with-temp-buffer
        (setq buffer-file-name (expand-file-name ".dir-locals.el" default-directory))
        (emacs-lisp-mode)
        (expect (flycheck--emacs-lisp-enabled-p) :not :to-be-truthy)
        (expect (flycheck/verify-row 'emacs-lisp "checkable content")
                :to-equal '("no, dir-locals file" (bold warning)))
        (expect (flycheck/verify-row 'emacs-lisp-checkdoc "checkable content")
                :to-equal '("no, dir-locals file" (bold warning)))))

    (it "verifies an ordinary file as checkable"
      (flycheck-buttercup-with-resource-buffer "language/emacs-lisp/warnings.el"
        (emacs-lisp-mode)
        (expect (flycheck/verify-row 'emacs-lisp "checkable content")
                :to-equal '("yes" success))
        (expect (flycheck/verify-row 'emacs-lisp-checkdoc "checkable content")
                :to-equal '("yes" success))))

    (flycheck-buttercup-def-checker-test (emacs-lisp emacs-lisp-checkdoc) emacs-lisp
                                         does-not-check-with-no-byte-compile
      ;; We need to use a hook here, because `no-byte-compile' seems to be
      ;; explicitly changed when loading Emacs Lisp files
      (let ((disable-byte-comp (lambda () (setq-local no-byte-compile t))))
        (add-hook 'emacs-lisp-mode-hook disable-byte-comp)
        (unwind-protect
            (flycheck-buttercup-should-syntax-check
             "language/emacs-lisp/warnings.el" 'emacs-lisp-mode
             '(12 nil info "First sentence should end with punctuation"
                  :checker emacs-lisp-checkdoc))
          (remove-hook 'emacs-lisp-mode-hook disable-byte-comp))))

    (flycheck-buttercup-def-checker-test emacs-lisp emacs-lisp check-declare-warnings
      (let ((flycheck-emacs-lisp-check-declare t))
        (flycheck-buttercup-should-syntax-check
         "language/emacs-lisp/check-declare-warnings.el" 'emacs-lisp-mode
         '(9 nil warning "`this-function-is-not-declared' was defined in this-file-does-not-exist.el: file not found"
             :checker emacs-lisp))))

    (flycheck-buttercup-def-checker-test emacs-lisp emacs-lisp duplicate-warnings
      (flycheck-buttercup-should-syntax-check
       "language/emacs-lisp/duplicate-warnings.el" 'emacs-lisp-mode
       '(22 5 warning "`duplicate-warnings-old' is an obsolete function (as of 1.0); use `ignore' instead."
            :checker emacs-lisp)
       '(23 5 warning "`duplicate-warnings-old' is an obsolete function (as of 1.0); use `ignore' instead."
            :checker emacs-lisp)))

    (flycheck-buttercup-def-checker-test emacs-lisp emacs-lisp disable-check-declare
      (let ((flycheck-emacs-lisp-check-declare nil))
        (flycheck-buttercup-should-syntax-check
         "language/emacs-lisp/check-declare-warnings.el" 'emacs-lisp-mode))))

  (describe "reading the tool's output"
    ;; Read from output recorded earlier, so this runs whether or
    ;; not the tool is installed here

    (flycheck-buttercup-def-parse-test emacs-lisp "language/emacs-lisp/warnings.el"
      '(16 6 warning "‘foobar’ called with 1 argument, but accepts only 0")
      '(13 4 warning "the function ‘dummy-package-foo’ is not known to be defined."))
    (flycheck-buttercup-def-parse-test emacs-lisp-checkdoc "language/emacs-lisp/warnings.el"
      '(12 nil info "First sentence should end with punctuation"))))

;;; test-emacs-lisp.el ends here
