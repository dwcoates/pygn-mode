;;; pygn-mode-xwidget.el --- xwidget-webkit boundary for the pygn-mode board  -*- lexical-binding: t -*-

;; Copyright (c) 2019-2024, Roland Walker, Dodge Coates

;; This file is part of pygn-mode.

;;; Commentary:

;; This file is the ONLY place pygn-mode touches the xwidget API.  The
;; `pygn-mode-xwidget--api-*' functions are single-purpose wrappers (one raw
;; call each, no logic); tests mock them.  Everything above them speaks in the
;; board's own terms: ensure a board page exists in a buffer, push a board
;; state into it, fit it to its window.
;;
;; The board page (lib/pygn-board.html, built from board/ by `make board') is
;; loaded ONCE per xwidget.  Positions are pushed into the live page with
;; `xwidget-webkit-execute-script'.  A push that arrives before the page
;; finishes loading is held on the xwidget and delivered by the load-finished
;; callback, so ordering never depends on timing.

;;; Code:

(require 'cl-lib)
(require 'url-util)

(defvar pygn-mode-script-directory)
(declare-function pygn-mode--log "pygn-mode")
(declare-function pygn-mode--log-verbose "pygn-mode")

;; xwidget API, only present in Emacs built with --with-xwidgets.
(declare-function xwidget-insert "xwidget")
(declare-function xwidget-at "xwidget")
(declare-function xwidget-put "xwidget")
(declare-function xwidget-get "xwidget")
(declare-function xwidget-resize "xwidget")
(declare-function xwidget-webkit-goto-uri "xwidget")
(declare-function xwidget-webkit-execute-script "xwidget")

;;; Raw wrappers (the mock boundary)

(defun pygn-mode-xwidget--api-available-p ()
  "Return non-nil when this Emacs can host an xwidget-webkit session."
  (and (display-graphic-p)
       (featurep 'xwidget-internal)
       (require 'xwidget nil t)))

(defun pygn-mode-xwidget--api-insert-webkit (width height)
  "Insert a WIDTH by HEIGHT webkit xwidget at `point-min' of the current buffer.
Return the xwidget."
  (xwidget-insert (point-min) 'webkit (buffer-name) width height))

(defun pygn-mode-xwidget--api-at-point-min ()
  "Return the live xwidget at `point-min' of the current buffer, or nil."
  (xwidget-at (point-min)))

(defun pygn-mode-xwidget--api-goto-uri (xwidget uri)
  "Make XWIDGET load URI."
  (xwidget-webkit-goto-uri xwidget uri))

(defun pygn-mode-xwidget--api-execute-script (xwidget script)
  "Run the JavaScript string SCRIPT in XWIDGET's page."
  (xwidget-webkit-execute-script xwidget script))

(defun pygn-mode-xwidget--api-resize (xwidget width height)
  "Resize XWIDGET to WIDTH by HEIGHT pixels."
  (xwidget-resize xwidget width height))

(defun pygn-mode-xwidget--api-put (xwidget key value)
  "Store VALUE under KEY on XWIDGET's property list."
  (xwidget-put xwidget key value))

(defun pygn-mode-xwidget--api-get (xwidget key)
  "Return the value stored under KEY on XWIDGET's property list."
  (xwidget-get xwidget key))

(defun pygn-mode-xwidget--api-load-finished-event-p ()
  "Return non-nil when the xwidget event being handled is a finished page load."
  (equal "load-finished" (nth 3 last-input-event)))

(defun pygn-mode-xwidget--api-script-message-body ()
  "Return the string body of the `script-message' event being handled.
Only an Emacs whose xwidgets deliver page messages (zettel-emacs, feature
`xwidget-agent-repl-pages') sends such events: the page posts them with
window.webkit.messageHandlers.agentRepl.postMessage."
  (nth 3 last-input-event))

;;; Board semantics

(defun pygn-mode-xwidget--board-html-file ()
  "Return the path of the bundled board page."
  (expand-file-name "lib/pygn-board.html" pygn-mode-script-directory))

(defun pygn-mode-xwidget-supported-p ()
  "Return non-nil when the board can be shown in an xwidget here."
  (and (pygn-mode-xwidget--api-available-p) t))

(defun pygn-mode-xwidget-require-support ()
  "Signal a `user-error' unless xwidget-webkit is usable in this Emacs."
  (unless (pygn-mode-xwidget-supported-p)
    (pygn-mode--log "xwidget: unsupported display-graphic=%s xwidget-internal=%s"
                    (display-graphic-p) (featurep 'xwidget-internal))
    (user-error "The pygn-mode xwidget board needs a graphical Emacs built with xwidgets")))

(defun pygn-mode-xwidget-board-in-buffer (buffer)
  "Return the board xwidget shown in BUFFER, or nil."
  (with-current-buffer buffer
    (pygn-mode-xwidget--api-at-point-min)))

(defun pygn-mode-xwidget--window-pixel-size (window)
  "Return (WIDTH . HEIGHT) of the inside of WINDOW in pixels."
  (let ((edges (window-inside-pixel-edges window)))
    (cons (- (nth 2 edges) (nth 0 edges))
          (- (nth 3 edges) (nth 1 edges)))))

(defun pygn-mode-xwidget--page-call-script (function json)
  "Return the script calling the page's pygnBoard.FUNCTION with JSON."
  (format "pygnBoard.%s(%s);" function json))

(defun pygn-mode-xwidget--alist-set (alist key value)
  "Return ALIST with KEY's entry set to VALUE, keeping an existing entry's place."
  (if (assoc key alist)
      (mapcar (lambda (cell) (if (equal (car cell) key) (cons key value) cell)) alist)
    (append alist (list (cons key value)))))

(defun pygn-mode-xwidget--run-script-or-hold (xwidget function json)
  "Call the page's FUNCTION with JSON in XWIDGET, or hold it until the page loads.
Only the latest JSON per FUNCTION is held, and held calls run in the order
their functions were first held."
  (if (pygn-mode-xwidget--api-get xwidget 'pygn-loaded)
      (pygn-mode-xwidget--api-execute-script
       xwidget (pygn-mode-xwidget--page-call-script function json))
    (pygn-mode-xwidget--api-put
     xwidget 'pygn-pending
     (pygn-mode-xwidget--alist-set (pygn-mode-xwidget--api-get xwidget 'pygn-pending)
                                   function json))))

(defun pygn-mode-xwidget--on-script-message (xwidget)
  "Hand the page message being handled to XWIDGET's message handler.
The handler is stored by name, so a reload of its definition reaches a
page that is already open."
  (let ((handler (pygn-mode-xwidget--api-get xwidget 'pygn-message-handler)))
    (unless handler
      (pygn-mode--log "xwidget: page message with no handler")
      (error "The pygn-mode board xwidget has no page message handler"))
    (funcall handler (pygn-mode-xwidget--api-script-message-body))))

(defun pygn-mode-xwidget--callback (xwidget event-type)
  "Handle EVENT-TYPE for the board XWIDGET.
On a finished page load, mark the page ready and deliver any held state.
A `script-message' is the page speaking, and goes to its message handler."
  (cond
   ((eq event-type 'script-message)
    (pygn-mode-xwidget--on-script-message xwidget))
   ((and (eq event-type 'load-changed)
         (pygn-mode-xwidget--api-load-finished-event-p))
    (pygn-mode--log-verbose "xwidget: board page loaded")
    (pygn-mode-xwidget--api-put xwidget 'pygn-loaded t)
    (let ((pending (pygn-mode-xwidget--api-get xwidget 'pygn-pending)))
      (pygn-mode-xwidget--api-put xwidget 'pygn-pending nil)
      (dolist (call pending)
        (pygn-mode-xwidget--run-script-or-hold xwidget (car call) (cdr call)))))))

(defun pygn-mode-xwidget-ensure-board (buffer message-handler)
  "Return the board xwidget in BUFFER, creating it if BUFFER has none.
Creation replaces BUFFER's contents and starts loading the board page.
MESSAGE-HANDLER, a function symbol, receives each message the page posts
as its raw string.  Signal a `user-error' when xwidgets are unavailable or
the page is missing."
  (pygn-mode-xwidget-require-support)
  (or (pygn-mode-xwidget-board-in-buffer buffer)
      (let ((html (pygn-mode-xwidget--board-html-file)))
        (unless (file-readable-p html)
          (pygn-mode--log "xwidget: board page missing file=%s" html)
          (user-error "Board page %s is missing; run `make board' in the pygn-mode directory" html))
        (with-current-buffer buffer
          (let* ((inhibit-read-only t)
                 (size (pygn-mode-xwidget--window-pixel-size
                        (or (get-buffer-window buffer) (selected-window))))
                 xwidget)
            (erase-buffer)
            (insert " ")
            (setq xwidget (pygn-mode-xwidget--api-insert-webkit (car size) (cdr size)))
            (setq cursor-type nil)
            ;; WHY: xwidget.el asks before killing any buffer holding an
            ;; xwidget.  The board holds nothing to lose, and the other
            ;; boards close without a question.
            (setq-local kill-buffer-query-functions
                        (remq 'xwidget-kill-buffer-query-function
                              kill-buffer-query-functions))
            (pygn-mode-xwidget--api-put xwidget 'callback #'pygn-mode-xwidget--callback)
            (pygn-mode-xwidget--api-put xwidget 'pygn-message-handler message-handler)
            (pygn-mode--log "xwidget: loading board page file=%s size=%dx%d"
                            html (car size) (cdr size))
            (pygn-mode-xwidget--api-goto-uri
             xwidget (url-encode-url (concat "file://" html)))
            xwidget)))))

(defun pygn-mode-xwidget--require-board (buffer)
  "Return the board xwidget in BUFFER; signal when BUFFER holds none."
  (or (pygn-mode-xwidget-board-in-buffer buffer)
      (progn
        (pygn-mode--log "xwidget: no board xwidget in buffer=%s" (buffer-name buffer))
        (error "Buffer %s holds no pygn-mode board" (buffer-name buffer)))))

(defun pygn-mode-xwidget-push (buffer function json)
  "Give the page in BUFFER's board the latest JSON for its FUNCTION.
A push made before the page has loaded is delivered when it loads.  A push
identical to the last one for FUNCTION is skipped, since the page already
shows it; a new page (a new xwidget) has pushed nothing yet."
  (let* ((xwidget (pygn-mode-xwidget--require-board buffer))
         (pushed (pygn-mode-xwidget--api-get xwidget 'pygn-pushed)))
    (unless (equal json (cdr (assoc function pushed)))
      (pygn-mode-xwidget--api-put xwidget 'pygn-pushed
                                  (pygn-mode-xwidget--alist-set pushed function json))
      (pygn-mode-xwidget--run-script-or-hold xwidget function json))))

(defun pygn-mode-xwidget-call (buffer function json)
  "Call the page's pygnBoard.FUNCTION with JSON in the board in BUFFER.
Only the page's own messages lead here, so the page has always loaded."
  (let ((xwidget (pygn-mode-xwidget--require-board buffer)))
    (unless (pygn-mode-xwidget--api-get xwidget 'pygn-loaded)
      (pygn-mode--log "xwidget: call before page load function=%s" function)
      (error "The pygn-mode board page has not loaded; cannot call %s" function))
    (pygn-mode-xwidget--api-execute-script
     xwidget (pygn-mode-xwidget--page-call-script function json))))

(defun pygn-mode-xwidget-fit-to-window (buffer)
  "Resize the board xwidget in BUFFER to the window showing BUFFER."
  (let ((xwidget (pygn-mode-xwidget-board-in-buffer buffer))
        (window (get-buffer-window buffer)))
    (when (and xwidget window)
      (let ((size (pygn-mode-xwidget--window-pixel-size window)))
        (pygn-mode-xwidget--api-resize xwidget (car size) (cdr size))))))

(defun pygn-mode-xwidget--on-window-size-change (frame)
  "Fit board xwidgets in FRAME's windows to their windows.
Intended for `window-size-change-functions'."
  (dolist (window (window-list frame 'no-minibuf))
    (let ((buffer (window-buffer window)))
      (when (pygn-mode-xwidget-board-in-buffer buffer)
        (pygn-mode-xwidget-fit-to-window buffer)))))

(add-hook 'window-size-change-functions #'pygn-mode-xwidget--on-window-size-change)

(provide 'pygn-mode-xwidget)

;;; pygn-mode-xwidget.el ends here
