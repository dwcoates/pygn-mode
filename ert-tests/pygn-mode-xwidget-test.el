;; -*- lexical-binding: t -*-

(require 'pygn-mode)
(require 'pygn-mode-test-helpers)

;; Every xwidget API call is mocked through the `pygn-mode-xwidget--api-*'
;; wrappers, so none of these tests needs xwidgets or a display.

(defmacro pygn-mode-xwidget-test-with-api (&rest body)
  "Run BODY with the xwidget API wrappers replaced by recorders.
Binds `calls' (newest first), the `props' hash of xwidget properties, and
`xw', the fake xwidget (a symbol)."
  (declare (indent 0))
  `(let ((calls nil)
         (props (make-hash-table :test 'equal))
         (xw 'fake-xwidget))
     (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () t))
               ((symbol-function 'pygn-mode-xwidget--api-insert-webkit)
                (lambda (w h) (push (list 'insert w h) calls) xw))
               ((symbol-function 'pygn-mode-xwidget--api-at-point-min) (lambda () nil))
               ((symbol-function 'pygn-mode-xwidget--api-goto-uri)
                (lambda (x uri) (push (list 'goto x uri) calls)))
               ((symbol-function 'pygn-mode-xwidget--api-execute-script)
                (lambda (x s) (push (list 'script x s) calls)))
               ((symbol-function 'pygn-mode-xwidget--api-resize)
                (lambda (x w h) (push (list 'resize x w h) calls)))
               ((symbol-function 'pygn-mode-xwidget--api-put)
                (lambda (x k v) (puthash (cons x k) v props)))
               ((symbol-function 'pygn-mode-xwidget--api-get)
                (lambda (x k) (gethash (cons x k) props)))
               ((symbol-function 'pygn-mode-xwidget--window-pixel-size)
                (lambda (_w) '(300 . 200)))
               ((symbol-function 'pygn-mode-xwidget--board-html-file)
                (lambda () "/tmp/pygn test/board.html")))
       ,@body)))

;;; supported-p / require-support

(ert-deftest pygn-mode-xwidget-supported-p-01 nil
  "`pygn-mode-xwidget-supported-p' is t when the API is available."
  (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () t)))
    (should (eq t (pygn-mode-xwidget-supported-p)))))

(ert-deftest pygn-mode-xwidget-supported-p-02 nil
  "`pygn-mode-xwidget-supported-p' is nil when the API is unavailable."
  (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () nil)))
    (should-not (pygn-mode-xwidget-supported-p))))

(ert-deftest pygn-mode-xwidget-require-support-01 nil
  "`pygn-mode-xwidget-require-support' returns quietly when supported."
  (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () t)))
    (pygn-mode-test-with-captured-log log
      (pygn-mode-xwidget-require-support)
      (should-not log))))

(ert-deftest pygn-mode-xwidget-require-support-02 nil
  "`pygn-mode-xwidget-require-support' signals a `user-error' and logs when unsupported."
  (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () nil)))
    (pygn-mode-test-with-captured-log log
      (let ((err (should-error (pygn-mode-xwidget-require-support) :type 'user-error)))
        (should (string-match-p "xwidgets" (cadr err))))
      (should (pygn-mode-test-log-matches-p log "xwidget: unsupported")))))

;;; html file

(ert-deftest pygn-mode-xwidget--board-html-file-01 nil
  "The board page lives under lib/ in `pygn-mode-script-directory'."
  (let ((pygn-mode-script-directory "/opt/pygn/"))
    (should (equal "/opt/pygn/lib/pygn-board.html"
                   (pygn-mode-xwidget--board-html-file)))))

(ert-deftest pygn-mode-xwidget--board-html-file-02 nil
  "The bundled board page is shipped in the repository."
  (should (file-readable-p (pygn-mode-xwidget--board-html-file))))

;;; window size

(ert-deftest pygn-mode-xwidget--window-pixel-size-01 nil
  "`pygn-mode-xwidget--window-pixel-size' is the inside edge extent."
  (cl-letf (((symbol-function 'window-inside-pixel-edges)
             (lambda (_w) '(10 20 310 220))))
    (should (equal '(300 . 200) (pygn-mode-xwidget--window-pixel-size nil)))))

;;; board-in-buffer

(ert-deftest pygn-mode-xwidget-board-in-buffer-01 nil
  "`pygn-mode-xwidget-board-in-buffer' asks for the xwidget in the given buffer."
  (let ((buf (generate-new-buffer " *xw-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'pygn-mode-xwidget--api-at-point-min)
                   (lambda () (and (eq (current-buffer) buf) 'found))))
          (should (eq 'found (pygn-mode-xwidget-board-in-buffer buf))))
      (kill-buffer buf))))

;;; ensure-board

(ert-deftest pygn-mode-xwidget-ensure-board-01 nil
  "`pygn-mode-xwidget-ensure-board' creates and loads a board when none exists."
  (pygn-mode-xwidget-test-with-api
    (let ((buf (generate-new-buffer " *xw-test*")))
      (unwind-protect
          (cl-letf (((symbol-function 'pygn-mode-xwidget--board-html-file)
                     (lambda () (expand-file-name "pygn_server.py" pygn-mode-script-directory))))
            (with-current-buffer buf (insert "stale text"))
            (should (eq xw (pygn-mode-xwidget-ensure-board buf 'my-handler)))
            (should (equal '(insert 300 200) (nth 1 calls)))
            (should (eq #'pygn-mode-xwidget--callback (gethash (cons xw 'callback) props)))
            (should (eq 'my-handler (gethash (cons xw 'pygn-message-handler) props)))
            (let ((goto (car calls)))
              (should (eq 'goto (car goto)))
              (should (string-prefix-p "file:///" (nth 2 goto))))
            (with-current-buffer buf
              (should (equal " " (buffer-string)))))
        (kill-buffer buf)))))

(ert-deftest pygn-mode-xwidget-ensure-board-02 nil
  "`pygn-mode-xwidget-ensure-board' reuses an existing board and loads nothing."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-at-point-min) (lambda () xw)))
      (let ((buf (generate-new-buffer " *xw-test*")))
        (unwind-protect
            (should (eq xw (pygn-mode-xwidget-ensure-board buf 'my-handler)))
          (kill-buffer buf))
        (should-not calls)))))

(ert-deftest pygn-mode-xwidget-ensure-board-03 nil
  "`pygn-mode-xwidget-ensure-board' signals and logs when the page file is missing."
  (pygn-mode-xwidget-test-with-api
    (let ((buf (generate-new-buffer " *xw-test*")))
      (unwind-protect
          (pygn-mode-test-with-captured-log log
            (with-current-buffer buf (insert "keep me"))
            (let ((err (should-error (pygn-mode-xwidget-ensure-board buf 'my-handler) :type 'user-error)))
              (should (string-match-p "make board" (cadr err))))
            (should (pygn-mode-test-log-matches-p log "xwidget: board page missing file=/tmp/pygn test/board.html"))
            (should-not calls)
            (with-current-buffer buf
              (should (equal "keep me" (buffer-string)))))
        (kill-buffer buf)))))

(ert-deftest pygn-mode-xwidget-ensure-board-04 nil
  "`pygn-mode-xwidget-ensure-board' signals and touches nothing when unsupported."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () nil)))
      (let ((buf (generate-new-buffer " *xw-test*")))
        (unwind-protect
            (pygn-mode-test-with-captured-log log
              (should-error (pygn-mode-xwidget-ensure-board buf 'my-handler) :type 'user-error)
              (should (pygn-mode-test-log-matches-p log "xwidget: unsupported"))
              (should-not calls))
          (kill-buffer buf))))))

(ert-deftest pygn-mode-xwidget-ensure-board-05 nil
  "A buffer holding a board is killed without a question; other buffers still ask."
  (pygn-mode-xwidget-test-with-api
    ;; Emacs 27 also runs these functions when killing temp buffers, so both
    ;; must be callable.
    (cl-letf (((symbol-function 'xwidget-kill-buffer-query-function) (lambda () t))
              ((symbol-function 'pygn-mode-xwidget-test-other-query) (lambda () t))
              ((symbol-function 'pygn-mode-xwidget--board-html-file)
               (lambda () (expand-file-name "pygn_server.py" pygn-mode-script-directory))))
      (let ((kill-buffer-query-functions '(xwidget-kill-buffer-query-function
                                           pygn-mode-xwidget-test-other-query)))
        (with-temp-buffer
          (pygn-mode-xwidget-ensure-board (current-buffer) 'my-handler)
          (should (equal '(pygn-mode-xwidget-test-other-query) kill-buffer-query-functions))
          (should (memq 'xwidget-kill-buffer-query-function
                        (default-value 'kill-buffer-query-functions))))))))

;;; push-state and callback

(ert-deftest pygn-mode-xwidget-push-state-01 nil
  "A state pushed before the page loads is held, not sent."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--require-board) (lambda (_b) xw)))
      (pygn-mode-xwidget-push nil "setState" "{\"a\":1}")
      (should-not calls)
      (should (equal '(("setState" . "{\"a\":1}")) (gethash (cons xw 'pygn-pending) props))))))

(ert-deftest pygn-mode-xwidget-push-state-02 nil
  "A state pushed after the page loads runs `pygnBoard.setState' in the page."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--require-board) (lambda (_b) xw)))
      (puthash (cons xw 'pygn-loaded) t props)
      (pygn-mode-xwidget-push nil "setState" "{\"a\":1}")
      (should (equal `((script ,xw "pygnBoard.setState({\"a\":1});")) calls))
      (should-not (gethash (cons xw 'pygn-pending) props)))))

(ert-deftest pygn-mode-xwidget-push-state-03 nil
  "A later held state replaces an earlier one, so only the latest is delivered."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--require-board) (lambda (_b) xw))
              ((symbol-function 'pygn-mode-xwidget--api-load-finished-event-p) (lambda () t)))
      (pygn-mode-xwidget-push nil "setState" "1")
      (pygn-mode-xwidget-push nil "setState" "2")
      (pygn-mode-xwidget--callback xw 'load-changed)
      (should (equal `((script ,xw "pygnBoard.setState(2);")) calls)))))

(ert-deftest pygn-mode-xwidget--callback-01 nil
  "A finished load marks the page loaded and delivers the held state once."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-load-finished-event-p) (lambda () t)))
      (puthash (cons xw 'pygn-pending) '(("setGames" . "[]") ("setState" . "{}")) props)
      (pygn-mode-xwidget--callback xw 'load-changed)
      (should (gethash (cons xw 'pygn-loaded) props))
      (should-not (gethash (cons xw 'pygn-pending) props))
      (should (equal `((script ,xw "pygnBoard.setGames([]);") (script ,xw "pygnBoard.setState({});"))
                     (reverse calls))))))

(ert-deftest pygn-mode-xwidget--callback-02 nil
  "A finished load with nothing held marks the page loaded and runs no script."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-load-finished-event-p) (lambda () t)))
      (pygn-mode-xwidget--callback xw 'load-changed)
      (should (gethash (cons xw 'pygn-loaded) props))
      (should-not calls))))

(ert-deftest pygn-mode-xwidget--callback-03 nil
  "An unfinished load changes nothing."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-load-finished-event-p) (lambda () nil)))
      (puthash (cons xw 'pygn-pending) '(("setState" . "{}")) props)
      (pygn-mode-xwidget--callback xw 'load-changed)
      (should-not (gethash (cons xw 'pygn-loaded) props))
      (should (gethash (cons xw 'pygn-pending) props))
      (should-not calls))))

(ert-deftest pygn-mode-xwidget--callback-04 nil
  "Events other than `load-changed' are ignored."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-load-finished-event-p) (lambda () t)))
      (pygn-mode-xwidget--callback xw 'javascript-callback)
      (should-not (gethash (cons xw 'pygn-loaded) props))
      (should-not calls))))

(ert-deftest pygn-mode-xwidget--api-load-finished-event-p-01 nil
  "The load-finished predicate reads the fourth element of `last-input-event'."
  (let ((last-input-event '(xwidget-event 1 2 "load-finished")))
    (should (pygn-mode-xwidget--api-load-finished-event-p)))
  (let ((last-input-event '(xwidget-event 1 2 "load-started")))
    (should-not (pygn-mode-xwidget--api-load-finished-event-p))))

(ert-deftest pygn-mode-xwidget-push-05 nil
  "A push identical to the last one for the same page function is skipped."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--require-board) (lambda (_b) xw)))
      (puthash (cons xw 'pygn-loaded) t props)
      (pygn-mode-xwidget-push nil "setGames" "[1]")
      (pygn-mode-xwidget-push nil "setGames" "[1]")
      (pygn-mode-xwidget-push nil "setState" "[1]")
      (pygn-mode-xwidget-push nil "setGames" "[2]")
      (should (equal (list (list 'script xw "pygnBoard.setGames([1]);")
                           (list 'script xw "pygnBoard.setState([1]);")
                           (list 'script xw "pygnBoard.setGames([2]);"))
                     (reverse calls))))))

(ert-deftest pygn-mode-xwidget--alist-set-01 nil
  "`pygn-mode-xwidget--alist-set' replaces in place or appends."
  (should (equal '(("a" . 9) ("b" . 2)) (pygn-mode-xwidget--alist-set '(("a" . 1) ("b" . 2)) "a" 9)))
  (should (equal '(("a" . 1) ("c" . 3)) (pygn-mode-xwidget--alist-set '(("a" . 1)) "c" 3))))

;;; page messages and page calls

(ert-deftest pygn-mode-xwidget--callback-05 nil
  "A `script-message' goes to the xwidget's message handler, by name."
  (pygn-mode-xwidget-test-with-api
    (let (got)
      (cl-letf (((symbol-function 'pygn-mode-xwidget--api-script-message-body) (lambda () "{\"kind\":\"x\"}"))
                ((symbol-function 'pygn-mode-xwidget-test-handler) (lambda (raw) (setq got raw))))
        (puthash (cons xw 'pygn-message-handler) 'pygn-mode-xwidget-test-handler props)
        (pygn-mode-xwidget--callback xw 'script-message))
      (should (equal "{\"kind\":\"x\"}" got)))))

(ert-deftest pygn-mode-xwidget--callback-06 nil
  "A `script-message' for an xwidget with no handler logs and signals."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-script-message-body) (lambda () "{}")))
      (pygn-mode-test-with-captured-log log
        (should-error (pygn-mode-xwidget--callback xw 'script-message))
        (should (pygn-mode-test-log-matches-p log "xwidget: page message with no handler"))))))

(ert-deftest pygn-mode-xwidget--api-script-message-body-01 nil
  "The page message body is the fourth element of `last-input-event'."
  (let ((last-input-event '(xwidget-event 1 script-message "{\"a\":1}")))
    (should (equal "{\"a\":1}" (pygn-mode-xwidget--api-script-message-body)))))

(ert-deftest pygn-mode-xwidget--page-call-script-01 nil
  "Page calls go through the page's pygnBoard object."
  (should (equal "pygnBoard.onAnalysis({\"id\":1});"
                 (pygn-mode-xwidget--page-call-script "onAnalysis" "{\"id\":1}"))))

(ert-deftest pygn-mode-xwidget-call-01 nil
  "`pygn-mode-xwidget-call' runs the page function on a loaded page."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--require-board) (lambda (_b) xw)))
      (puthash (cons xw 'pygn-loaded) t props)
      (pygn-mode-xwidget-call nil "setConfig" "{}")
      (should (equal `((script ,xw "pygnBoard.setConfig({});")) calls)))))

(ert-deftest pygn-mode-xwidget-call-02 nil
  "`pygn-mode-xwidget-call' signals and logs before the page has loaded."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--require-board) (lambda (_b) xw)))
      (pygn-mode-test-with-captured-log log
        (should-error (pygn-mode-xwidget-call nil "setConfig" "{}"))
        (should (pygn-mode-test-log-matches-p log "xwidget: call before page load function=setConfig")))
      (should-not calls))))

(ert-deftest pygn-mode-xwidget--require-board-01 nil
  "`pygn-mode-xwidget--require-board' returns the board or signals and logs."
  (pygn-mode-xwidget-test-with-api
    (let ((buf (generate-new-buffer " *xw-test*")))
      (unwind-protect
          (progn
            (pygn-mode-test-with-captured-log log
              (should-error (pygn-mode-xwidget--require-board buf))
              (should (pygn-mode-test-log-matches-p log "xwidget: no board xwidget in buffer")))
            (cl-letf (((symbol-function 'pygn-mode-xwidget--api-at-point-min) (lambda () xw)))
              (should (eq xw (pygn-mode-xwidget--require-board buf)))))
        (kill-buffer buf)))))

(ert-deftest pygn-mode-xwidget-push-state-04 nil
  "Pushing a state to a buffer with no board signals instead of creating one."
  (pygn-mode-xwidget-test-with-api
    (let ((buf (generate-new-buffer " *xw-test*")))
      (unwind-protect
          (pygn-mode-test-with-captured-log _log
            (should-error (pygn-mode-xwidget-push buf "setState" "{}"))
            (should-not calls))
        (kill-buffer buf)))))

;;; fit-to-window

(ert-deftest pygn-mode-xwidget-fit-to-window-01 nil
  "`pygn-mode-xwidget-fit-to-window' resizes to the window's inside size."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-at-point-min) (lambda () xw))
              ((symbol-function 'get-buffer-window) (lambda (&rest _) 'win)))
      (pygn-mode-xwidget-fit-to-window (current-buffer))
      (should (equal `((resize ,xw 300 200)) calls)))))

(ert-deftest pygn-mode-xwidget-fit-to-window-02 nil
  "`pygn-mode-xwidget-fit-to-window' does nothing without a displayed window."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-at-point-min) (lambda () xw))
              ((symbol-function 'get-buffer-window) (lambda (&rest _) nil)))
      (pygn-mode-xwidget-fit-to-window (current-buffer))
      (should-not calls))))

(ert-deftest pygn-mode-xwidget-fit-to-window-03 nil
  "`pygn-mode-xwidget-fit-to-window' does nothing for a buffer with no board."
  (pygn-mode-xwidget-test-with-api
    (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'win)))
      (pygn-mode-xwidget-fit-to-window (current-buffer))
      (should-not calls))))

(ert-deftest pygn-mode-xwidget--on-window-size-change-01 nil
  "The size-change hook fits only windows whose buffer holds a board."
  (let ((fitted nil)
        (board-buf (generate-new-buffer " *board*"))
        (other-buf (generate-new-buffer " *other*")))
    (unwind-protect
        (cl-letf (((symbol-function 'window-list) (lambda (&rest _) '(w1 w2)))
                  ((symbol-function 'window-buffer)
                   (lambda (w) (if (eq w 'w1) board-buf other-buf)))
                  ((symbol-function 'pygn-mode-xwidget-board-in-buffer)
                   (lambda (b) (eq b board-buf)))
                  ((symbol-function 'pygn-mode-xwidget-fit-to-window)
                   (lambda (b) (push b fitted))))
          (pygn-mode-xwidget--on-window-size-change nil)
          (should (equal (list board-buf) fitted)))
      (kill-buffer board-buf)
      (kill-buffer other-buf))))

(ert-deftest pygn-mode-xwidget--on-window-size-change-02 nil
  "The size-change hook is installed on `window-size-change-functions'."
  (should (memq #'pygn-mode-xwidget--on-window-size-change window-size-change-functions)))

;;; pygn-mode-xwidget-test.el ends here
