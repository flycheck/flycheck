;;; duplicate-warnings.el --- One warning several times -*- lexical-binding: t; -*-

;;; Commentary:

;; The byte compiler warns about each copy of a form that a macro makes.

;;; Code:

(defmacro duplicate-warnings-repeat (&rest body)
  "Evaluate BODY three times."
  `(progn ,@body ,@body ,@body))

(defun duplicate-warnings-old ()
  "Do nothing."
  (declare (obsolete ignore "1.0"))
  nil)

(defun duplicate-warnings-foo ()
  "Call an obsolete function in two places."
  (duplicate-warnings-repeat
   ;; One warning for each of the two calls
   (duplicate-warnings-old)
   (duplicate-warnings-old)))

(provide 'duplicate-warnings)

;;; duplicate-warnings.el ends here
