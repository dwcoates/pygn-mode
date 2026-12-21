;; -*- lexical-binding: t -*-

(require 'pygn-mode)
(require 'pygn-mode-test-helpers)

(defconst pygn-mode-board-test-state
  "{\"fen\": \"8/8/8/8/8/8/8/8\", \"lastMove\": null, \"flipped\": false}"
  "A board state payload as the server sends it.")

(defmacro pygn-mode-board-test-with-server (response &rest body)
  "Run BODY with the server query mocked to return RESPONSE.
Binds `queries' to the list of keyword arguments each query received."
  (declare (indent 1))
  `(let ((queries nil))
     (cl-letf (((symbol-function 'pygn-mode--server-query)
                (lambda (&rest args) (push args queries) ,response)))
       ,@body)))

(defmacro pygn-mode-board-test-with-board-buffer (&rest body)
  "Run BODY with `pygn-mode-board-buffer-name' naming a fresh scratch buffer."
  (declare (indent 0))
  `(let ((pygn-mode-board-buffer-name " *pygn-board-test*"))
     (unwind-protect (progn ,@body)
       (when (get-buffer pygn-mode-board-buffer-name)
         (kill-buffer pygn-mode-board-buffer-name)))))

;;; removed SVG board

(ert-deftest pygn-mode-board-svg-removed-01 nil
  "The SVG board commands and helpers no longer exist."
  (should-not (fboundp 'pygn-mode-display-gui-board-at-pos))
  (should-not (fboundp 'pygn-mode--save-gui-board-at-pos))
  (should-not (boundp 'pygn-mode-board-size)))

;;; pygn-mode-pgn-to-board

(ert-deftest pygn-mode-pgn-to-board-01 nil
  "`pygn-mode-pgn-to-board' requests the text format and returns the payload."
  (pygn-mode-board-test-with-server
      (format ":version %s :board-text a\\nb" pygn-mode-version)
    (should (equal "a\\nb" (pygn-mode-pgn-to-board "*\n")))
    (should (equal '(:board_format text) (plist-get (car queries) :options)))
    (should (eq :pgn-to-board (plist-get (car queries) :command)))))

(ert-deftest pygn-mode-pgn-to-board-02 nil
  "`pygn-mode-pgn-to-board' errors and logs on an SVG (or any other) response."
  (pygn-mode-board-test-with-server
      (format ":version %s :board-svg <svg/>" pygn-mode-version)
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode-pgn-to-board "*\n"))
      (should (pygn-mode-test-log-matches-p
               log "pgn-to-board: unexpected response type=:board-svg")))))

;;; pygn-mode-pgn-to-board-state

(ert-deftest pygn-mode-pgn-to-board-state-01 nil
  "`pygn-mode-pgn-to-board-state' returns the JSON payload and sends the flipped state."
  (pygn-mode-board-test-with-server
      (format ":version %s :board-state %s" pygn-mode-version pygn-mode-board-test-state)
    (let ((pygn-mode-board-flipped nil))
      (should (equal pygn-mode-board-test-state (pygn-mode-pgn-to-board-state "*\n"))))
    (should (eq :pgn-to-board-state (plist-get (car queries) :command)))
    (should (equal '(:flipped nil) (plist-get (car queries) :options)))))

(ert-deftest pygn-mode-pgn-to-board-state-02 nil
  "`pygn-mode-pgn-to-board-state' passes `pygn-mode-board-flipped' to the server."
  (pygn-mode-board-test-with-server
      (format ":version %s :board-state {}" pygn-mode-version)
    (let ((pygn-mode-board-flipped t))
      (pygn-mode-pgn-to-board-state "*\n"))
    (should (equal '(:flipped t) (plist-get (car queries) :options)))))

(ert-deftest pygn-mode-pgn-to-board-state-03 nil
  "`pygn-mode-pgn-to-board-state' errors and logs on an unexpected response type."
  (pygn-mode-board-test-with-server
      (format ":version %s :fen x" pygn-mode-version)
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode-pgn-to-board-state "*\n"))
      (should (pygn-mode-test-log-matches-p
               log "pgn-to-board-state: unexpected response type=:fen")))))

;;; pygn-mode--display-board-buffer

(defmacro pygn-mode-board-test-with-window-mocks (existing-window &rest body)
  "Run BODY with window functions mocked; bind `window-calls' (newest first).
EXISTING-WINDOW is what `get-buffer-window' returns before display."
  (declare (indent 1))
  `(let ((window-calls nil) (displayed nil))
     (cl-letf (((symbol-function 'get-buffer-window)
                (lambda (&rest _) (if displayed 'new-win ,existing-window)))
               ((symbol-function 'display-buffer)
                (lambda (&rest _) (setq displayed t) (push 'display window-calls)))
               ((symbol-function 'set-window-dedicated-p)
                (lambda (w f) (push (list 'dedicated w f) window-calls)))
               ((symbol-function 'resize-temp-buffer-window)
                (lambda (w) (push (list 'resize w) window-calls))))
       ,@body)))

(ert-deftest pygn-mode--display-board-buffer-01 nil
  "A new window is dedicated and fitted to content when asked."
  (pygn-mode-board-test-with-window-mocks nil
    (pygn-mode--display-board-buffer (current-buffer) t)
    (should (equal '((resize new-win) (dedicated new-win t) display) window-calls))))

(ert-deftest pygn-mode--display-board-buffer-02 nil
  "A new window is dedicated but not resized when fitting is not asked for."
  (pygn-mode-board-test-with-window-mocks nil
    (pygn-mode--display-board-buffer (current-buffer) nil)
    (should (equal '((dedicated new-win t) display) window-calls))))

(ert-deftest pygn-mode--display-board-buffer-03 nil
  "An already displayed buffer keeps its window untouched."
  (pygn-mode-board-test-with-window-mocks 'old-win
    (pygn-mode--display-board-buffer (current-buffer) t)
    (should (equal '(display) window-calls))))

;;; pygn-mode-display-xwidget-board-at-pos

(defmacro pygn-mode-board-test-with-xwidget-mocks (&rest body)
  "Run BODY with the board's xwidget layer and window display mocked.
Binds `steps', the ordered list of recorded step descriptions (newest first)."
  (declare (indent 0))
  `(let ((steps nil))
     (pygn-mode-board-test-with-board-buffer
       (cl-letf (((symbol-function 'pygn-mode-xwidget-require-support)
                  (lambda () (push 'require steps)))
                 ((symbol-function 'pygn-mode-pgn-to-board-state)
                  (lambda (pgn) (push (list 'state pgn) steps) "{state}"))
                 ((symbol-function 'pygn-mode-xwidget-ensure-board)
                  (lambda (b handler) (push (list 'ensure (buffer-name b) handler) steps)))
                 ((symbol-function 'pygn-mode--display-board-buffer)
                  (lambda (_b fit) (push (list 'display fit) steps)))
                 ((symbol-function 'pygn-mode-xwidget-fit-to-window)
                  (lambda (b) (push (list 'fit (buffer-name b)) steps)))
                 ((symbol-function 'pygn-mode-xwidget-push-state)
                  (lambda (b json) (push (list 'push (buffer-name b) json) steps))))
         ,@body))))

(ert-deftest pygn-mode-display-xwidget-board-at-pos-01 nil
  "The xwidget board is ensured, displayed unfitted, fitted, then given the state."
  (pygn-mode-board-test-with-xwidget-mocks
    (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 e5 *\n"
      (search-forward "e4")
      (pygn-mode-display-xwidget-board-at-pos (point)))
    (let ((name pygn-mode-board-buffer-name))
      (should (equal `(require
                       (state "[Event \"?\"]\n\n1.e4 *\n")
                       (ensure ,name pygn-mode--board-on-page-message) (display nil) (fit ,name) (push ,name "{state}"))
                     (reverse steps))))))

(ert-deftest pygn-mode-display-xwidget-board-at-pos-02 nil
  "Unsupported xwidgets abort before any server query or buffer change."
  (pygn-mode-board-test-with-xwidget-mocks
    (cl-letf (((symbol-function 'pygn-mode-xwidget-require-support)
               (lambda () (user-error "no xwidgets"))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (should-error (pygn-mode-display-xwidget-board-at-pos (point)) :type 'user-error))
      (should-not steps)
      (should-not (get-buffer pygn-mode-board-buffer-name)))))

(ert-deftest pygn-mode-display-xwidget-board-at-pos-03 nil
  "A server failure aborts before the xwidget board is created or shown."
  (pygn-mode-board-test-with-xwidget-mocks
    (cl-letf (((symbol-function 'pygn-mode-pgn-to-board-state)
               (lambda (_pgn) (error "Bad response from `pygn-mode' server"))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (should-error (pygn-mode-display-xwidget-board-at-pos (point))))
      (should (equal '(require) steps)))))

(ert-deftest pygn-mode-display-xwidget-board-at-pos-04 nil
  "Repeated display pushes to the same board buffer."
  (pygn-mode-board-test-with-xwidget-mocks
    (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 e5 *\n"
      (pygn-mode-display-xwidget-board-at-pos (point-min))
      (pygn-mode-display-xwidget-board-at-pos (point-max)))
    (let ((pushes (cl-remove-if-not (lambda (s) (eq 'push (car-safe s))) steps)))
      (should (= 2 (length pushes)))
      (should (equal (nth 1 (car pushes)) (nth 1 (cadr pushes)))))))

;;; pygn-mode-display-text-board-at-pos

(ert-deftest pygn-mode-display-text-board-at-pos-01 nil
  "The text board fills the board buffer with unescaped text and fits the window."
  (pygn-mode-board-test-with-board-buffer
    (let (fit)
      (cl-letf (((symbol-function 'pygn-mode-pgn-to-board) (lambda (_pgn) "row1\\nrow2"))
                ((symbol-function 'pygn-mode--display-board-buffer)
                 (lambda (_b f) (setq fit f))))
        (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
          (pygn-mode-display-text-board-at-pos (point)))
        (with-current-buffer pygn-mode-board-buffer-name
          (should (equal "row1\nrow2" (buffer-string)))
          (should (eq 'pygn-board-mode major-mode)))
        (should (eq t fit))))))

;;; pygn-mode-display-board-at-pos

(ert-deftest pygn-mode-display-board-at-pos-01 nil
  "A graphical display gets the xwidget board."
  (let (called)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'pygn-mode-display-xwidget-board-at-pos)
               (lambda (pos) (setq called (list 'xwidget pos))))
              ((symbol-function 'pygn-mode-display-text-board-at-pos)
               (lambda (pos) (setq called (list 'text pos)))))
      (pygn-mode-display-board-at-pos 7)
      (should (equal '(xwidget 7) called)))))

(ert-deftest pygn-mode-display-board-at-pos-02 nil
  "A non-graphical display gets the text board."
  (let (called)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
              ((symbol-function 'pygn-mode-display-xwidget-board-at-pos)
               (lambda (pos) (setq called (list 'xwidget pos))))
              ((symbol-function 'pygn-mode-display-text-board-at-pos)
               (lambda (pos) (setq called (list 'text pos)))))
      (pygn-mode-display-board-at-pos 7)
      (should (equal '(text 7) called)))))

(ert-deftest pygn-mode-display-board-at-pos-03 nil
  "A graphical display without xwidgets signals a `user-error' and shows no SVG."
  (let ((called nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () nil))
              ((symbol-function 'pygn-mode-display-text-board-at-pos)
               (lambda (_pos) (setq called t))))
      (pygn-mode-test-with-captured-log log
        (should-error (pygn-mode-display-board-at-pos 1) :type 'user-error)
        (should (pygn-mode-test-log-matches-p log "xwidget: unsupported")))
      (should-not called))))

;;; pygn-mode-flip-board and variation boards

(ert-deftest pygn-mode-flip-board-01 nil
  "`pygn-mode-flip-board' toggles the flipped state and redisplays the board."
  (let ((pygn-mode-board-flipped nil) (shown nil))
    (cl-letf (((symbol-function 'pygn-mode-display-board-at-pos)
               (lambda (pos) (push (list pos pygn-mode-board-flipped) shown))))
      (with-temp-buffer
        (insert "abc")
        (pygn-mode-flip-board)
        (pygn-mode-flip-board)))
    (should (equal '((4 nil) (4 t)) shown))))

(ert-deftest pygn-mode-display-variation-board-at-pos-01 nil
  "`pygn-mode-display-variation-board-at-pos' displays the board at the end of the variation PGN."
  (let (shown)
    (cl-letf (((symbol-function 'pygn-mode-display-board-at-pos)
               (lambda (pos) (setq shown (cons pos (buffer-string))))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 (1. d4 d5) e5 *\n"
        (search-forward "d5")
        (pygn-mode-display-variation-board-at-pos (point))))
    (should (string-match-p "d4 d5" (cdr shown)))
    (should (= (car shown) (1+ (length (cdr shown)))))))

(ert-deftest pygn-mode-display-variation-board-at-pos-02 nil
  "Follow-mode's hook displays the variation board at point."
  (let (shown)
    (cl-letf (((symbol-function 'pygn-mode-describe-annotation-at-pos) #'ignore)
              ((symbol-function 'pygn-mode-display-variation-board-at-pos)
               (lambda (pos) (setq shown pos))))
      (with-temp-buffer
        (insert "xyz")
        (pygn-mode-follow-mode-post-command-hook)))
    (should (= 4 shown))))



;;; page messages

(defmacro pygn-mode-board-test-with-analysis-send (&rest body)
  "Run BODY with `pygn-mode-analysis-send' recorded in `requests' (newest first)."
  (declare (indent 0))
  `(let ((requests nil))
     (cl-letf (((symbol-function 'pygn-mode-analysis-send)
                (lambda (handler command options payload-type payload)
                  (push (list handler command options payload-type payload) requests))))
       ,@body)))

(ert-deftest pygn-mode--board-on-page-message-01 nil
  "An analyze message becomes an :analyze request for the FEN."
  (pygn-mode-board-test-with-analysis-send
    (let ((pygn-mode-engine-executable "sf"))
      (pygn-mode--board-on-page-message
       "{\"kind\":\"analyze\",\"id\":3,\"fen\":\"8/8/8/8/8/8/8/8 w - - 0 1\",\"lines\":2,\"depth\":12,\"threats\":true}"))
    (should (equal '((pygn-mode--board-on-analysis-output :analyze
                      (:id 3 :lines 2 :depth 12 :threats t :engine "sf")
                      :fen "8/8/8/8/8/8/8/8 w - - 0 1"))
                   requests))))

(ert-deftest pygn-mode--board-on-page-message-02 nil
  "An analyze message with threats false sends no -threats flag."
  (pygn-mode-board-test-with-analysis-send
    (pygn-mode--board-on-page-message
     "{\"kind\":\"analyze\",\"id\":1,\"fen\":\"x\",\"lines\":1,\"depth\":1,\"threats\":false}")
    (should (eq nil (plist-get (nth 2 (car requests)) :threats)))))

(ert-deftest pygn-mode--board-on-page-message-03 nil
  "Stop and config messages become their server requests."
  (pygn-mode-board-test-with-analysis-send
    (pygn-mode--board-on-page-message "{\"kind\":\"stop\"}")
    (pygn-mode--board-on-page-message "{\"kind\":\"config-get\"}")
    (pygn-mode--board-on-page-message
     "{\"kind\":\"config-set\",\"config\":{\"analysis\":false,\"lines\":2}}")
    (should (equal '((:stop nil :none "-")
                     (:config-get nil :none "-")
                     (:config-set nil :json "{\"analysis\":false,\"lines\":2}"))
                   (mapcar #'cdr (reverse requests))))))

(ert-deftest pygn-mode--board-on-page-message-04 nil
  "An unknown kind logs and signals without sending anything."
  (pygn-mode-board-test-with-analysis-send
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode--board-on-page-message "{\"kind\":\"dance\"}"))
      (should (pygn-mode-test-log-matches-p log "board: unknown page message kind=dance")))
    (should-not requests)))

(ert-deftest pygn-mode--board-on-page-message-05 nil
  "Unreadable messages log and signal without sending anything."
  (pygn-mode-board-test-with-analysis-send
    (dolist (raw '("not json" "[1,2]" "{\"kind\":3}"))
      (pygn-mode-test-with-captured-log log
        (should-error (pygn-mode--board-on-page-message raw))
        (should (pygn-mode-test-log-matches-p log "board: unreadable page message"))))
    (should-not requests)))

;;; analysis output

(defmacro pygn-mode-board-test-with-page-calls (has-board &rest body)
  "Run BODY with page calls recorded in `page-calls' (newest first).
The board buffer holds a board when HAS-BOARD is non-nil."
  (declare (indent 1))
  `(let ((page-calls nil) (killed nil))
     (pygn-mode-board-test-with-board-buffer
       (get-buffer-create pygn-mode-board-buffer-name)
       (cl-letf (((symbol-function 'pygn-mode-xwidget-board-in-buffer) (lambda (_b) ,has-board))
                 ((symbol-function 'pygn-mode-xwidget-call)
                  (lambda (_b function json) (push (list function json) page-calls)))
                 ((symbol-function 'pygn-mode-analysis-kill) (lambda () (setq killed t))))
         ,@body))))

(ert-deftest pygn-mode--board-on-analysis-output-01 nil
  "Each analysis response type reaches its page function."
  (pygn-mode-board-test-with-page-calls t
    (pygn-mode--board-on-analysis-output :analysis "{\"id\":1}")
    (pygn-mode--board-on-analysis-output :analysis-error "{\"id\":1}")
    (pygn-mode--board-on-analysis-output :config "{}")
    (should (equal '(("onAnalysis" "{\"id\":1}") ("onAnalysisError" "{\"id\":1}") ("setConfig" "{}"))
                   (reverse page-calls)))))

(ert-deftest pygn-mode--board-on-analysis-output-02 nil
  "An unexpected server exit reaches the page as an analysis error."
  (pygn-mode-board-test-with-page-calls t
    (pygn-mode--board-on-analysis-output :analysis-exit "exited abnormally")
    (should (equal "onAnalysisError" (car (car page-calls))))
    (should (string-match-p "exited abnormally" (cadr (car page-calls))))))

(ert-deftest pygn-mode--board-on-analysis-output-03 nil
  "Output arriving with no board stops the analysis server and logs."
  (pygn-mode-board-test-with-page-calls nil
    (pygn-mode-test-with-captured-log log
      (pygn-mode--board-on-analysis-output :analysis "{}")
      (should (pygn-mode-test-log-matches-p log "board: analysis output with no board")))
    (should killed)
    (should-not page-calls)))

(ert-deftest pygn-mode--board-on-analysis-output-04 nil
  "An unknown response type logs and signals."
  (pygn-mode-board-test-with-page-calls t
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode--board-on-analysis-output :mystery "{}"))
      (should (pygn-mode-test-log-matches-p log "board: unknown analysis response type=:mystery")))
    (should-not page-calls)))

(ert-deftest pygn-board-mode-kill-analysis-01 nil
  "Killing the board buffer stops the analysis server."
  (let (killed)
    (cl-letf (((symbol-function 'pygn-mode-analysis-kill) (lambda () (setq killed t))))
      (with-current-buffer (generate-new-buffer " *board-kill-test*")
        (pygn-board-mode)
        (kill-buffer)))
    (should killed)))
;;; pygn-mode-board-test.el ends here
