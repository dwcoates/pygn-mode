;;; pygn-mode-test-helpers.el --- shared helpers for pygn-mode ERT files  -*- lexical-binding: t -*-

;;; Code:

(require 'pygn-mode)

(defmacro pygn-mode-test-with-captured-log (var &rest body)
  "Run BODY with `pygn-mode--log' records collected, oldest first, in VAR.
VAR is a symbol bound (lexically) to the list of formatted messages once
BODY finishes; it is also readable from within BODY."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'pygn-mode--log)
                (lambda (fmt &rest args)
                  (setq ,var (append ,var (list (apply #'format fmt args))))))
               ((symbol-function 'pygn-mode--log-verbose) #'ignore))
       ,@body)))

(defmacro pygn-mode-test-with-string (str &rest body)
  "Evaluate BODY in a `pygn-mode' temp buffer containing STR."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,str)
     (goto-char (point-min))
     (pygn-mode)
     ,@body))

(defun pygn-mode-test-log-matches-p (records regexp)
  "Return non-nil when any message in RECORDS matches REGEXP."
  (cl-some (lambda (record) (string-match-p regexp record)) records))

(provide 'pygn-mode-test-helpers)

;;; pygn-mode-test-helpers.el ends here
