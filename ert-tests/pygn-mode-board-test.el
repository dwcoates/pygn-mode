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

;;; pygn-mode-pgn-to-board

(ert-deftest pygn-mode-pgn-to-board-01 nil
  "`pygn-mode-pgn-to-board' requests FORMAT and returns the payload."
  (dolist (format '(text svg))
    (pygn-mode-board-test-with-server
        (format ":version %s :board-%s a\\nb" pygn-mode-version format)
      (let ((pygn-mode-board-size 250) (pygn-mode-board-flipped t))
        (should (equal "a\\nb" (pygn-mode-pgn-to-board "*\n" format))))
      (should (equal `(:pixels 250 :board_format ,format :flipped t)
                     (plist-get (car queries) :options)))
      (should (eq :pgn-to-board (plist-get (car queries) :command))))))

(ert-deftest pygn-mode-pgn-to-board-02 nil
  "`pygn-mode-pgn-to-board' errors and logs on a response in another format."
  (pygn-mode-board-test-with-server
      (format ":version %s :board-svg <svg/>" pygn-mode-version)
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode-pgn-to-board "*\n" 'text))
      (should (pygn-mode-test-log-matches-p
               log "pgn-to-board: unexpected response type=:board-svg format=text")))))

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
                 ((symbol-function 'pygn-mode--board-install-keys)
                  (lambda (b source) (push (list 'keys (buffer-name b) (eq source (current-buffer))) steps)))
                 ((symbol-function 'pygn-mode--board-games-json)
                  (lambda (_source _pos) "{games}"))
                 ((symbol-function 'pygn-mode-xwidget-push)
                  (lambda (b function json) (push (list 'push (buffer-name b) function json) steps))))
         ,@body))))

(ert-deftest pygn-mode-display-xwidget-board-at-pos-01 nil
  "The xwidget board is ensured, displayed unfitted, fitted, then given games and state."
  (pygn-mode-board-test-with-xwidget-mocks
    (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 e5 *\n"
      (search-forward "e4")
      (pygn-mode-display-xwidget-board-at-pos (point)))
    (let ((name pygn-mode-board-buffer-name))
      (should (equal `(require
                       (state "[Event \"?\"]\n\n1.e4 *\n")
                       (ensure ,name pygn-mode--board-on-page-message) (display nil) (fit ,name)
                       (push ,name "setGames" "{games}") (push ,name "setState" "{state}")
                       (keys ,name t))
                     (reverse steps))))))

(ert-deftest pygn-mode-display-xwidget-board-at-pos-05 nil
  "The displaying buffer becomes the board's source buffer."
  (pygn-mode-board-test-with-xwidget-mocks
    (let ((pygn-mode--board-source-buffer nil))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (pygn-mode-display-xwidget-board-at-pos (point))
        (should (eq (current-buffer) pygn-mode--board-source-buffer))))))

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
    (let ((pushes (cl-remove-if-not (lambda (s) (and (consp s) (equal "setState" (nth 2 s)))) steps)))
      (should (= 2 (length pushes)))
      (should (equal (nth 1 (car pushes)) (nth 1 (cadr pushes)))))))

;;; pygn-mode-display-text-board-at-pos

(ert-deftest pygn-mode-display-text-board-at-pos-01 nil
  "The text board fills the board buffer with unescaped text and fits the window."
  (pygn-mode-board-test-with-board-buffer
    (let (fit)
      (cl-letf (((symbol-function 'pygn-mode-pgn-to-board) (lambda (_pgn format) (should (eq 'text format)) "row1\\nrow2"))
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
  "A graphical display gets the GUI board for the PGN at POS of this buffer."
  (let (called)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'pygn-mode--display-gui-board)
               (lambda (pgn source pos) (setq called (list 'gui pgn source pos))))
              ((symbol-function 'pygn-mode--display-text-board)
               (lambda (pgn) (setq called (list 'text pgn)))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (search-forward "e4")
        (pygn-mode-display-board-at-pos (point))
        (should (equal (list 'gui (pygn-mode--pgn-at-pos-or-stub (point)) (current-buffer) (point))
                       called))))))

(ert-deftest pygn-mode-display-board-at-pos-02 nil
  "A non-graphical display gets the text board."
  (let (called)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
              ((symbol-function 'pygn-mode--display-gui-board)
               (lambda (&rest _) (setq called 'gui)))
              ((symbol-function 'pygn-mode--display-text-board)
               (lambda (_pgn) (setq called 'text))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (pygn-mode-display-board-at-pos (point)))
      (should (eq 'text called)))))

(ert-deftest pygn-mode-display-board-at-pos-03 nil
  "A prefix argument saves the board image instead of displaying a board."
  (let (called)
    (cl-letf (((symbol-function 'pygn-mode--save-gui-board-at-pos)
               (lambda (pos) (push (list 'save pos) called)))
              ((symbol-function 'pygn-mode--display-board-pgn)
               (lambda (&rest _) (push 'display called))))
      (pygn-mode-display-board-at-pos 5 '(4)))
    (should (equal '((save 5)) called))))

;;; choosing the GUI board

(defun pygn-mode-board-test-gui-board (use-xwidget supported)
  "Return which board is shown with the USE-XWIDGET option and SUPPORTED xwidgets."
  (let ((pygn-mode-board-use-xwidget use-xwidget) (called nil))
    (cl-letf (((symbol-function 'pygn-mode-xwidget--api-available-p) (lambda () supported))
              ((symbol-function 'pygn-mode--display-xwidget-board)
               (lambda (pgn source pos) (push (list 'xwidget pgn source pos) called)))
              ((symbol-function 'pygn-mode--display-svg-board)
               (lambda (pgn) (push (list 'svg pgn) called))))
      (pygn-mode--display-gui-board "P" 'src 4))
    called))

(ert-deftest pygn-mode--display-gui-board-01 nil
  "The xwidget board is shown only when wanted and supported, else the SVG board."
  (should (equal '((xwidget "P" src 4)) (pygn-mode-board-test-gui-board t t)))
  (should (equal '((svg "P")) (pygn-mode-board-test-gui-board t nil)))
  (should (equal '((svg "P")) (pygn-mode-board-test-gui-board nil t)))
  (should (equal '((svg "P")) (pygn-mode-board-test-gui-board nil nil))))

(ert-deftest pygn-mode-board-use-xwidget-01 nil
  "The xwidget board is wanted by default."
  (should (eq t (default-value 'pygn-mode-board-use-xwidget))))

(ert-deftest pygn-mode-display-gui-board-at-pos-01 nil
  "`pygn-mode-display-gui-board-at-pos' shows the GUI board for POS of this buffer."
  (let (called)
    (cl-letf (((symbol-function 'pygn-mode--display-gui-board)
               (lambda (&rest args) (setq called args))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (pygn-mode-display-gui-board-at-pos (point-max))
        (should (equal (list (pygn-mode--pgn-at-pos-or-stub (point-max)) (current-buffer) (point-max))
                       called))))))

;;; SVG board

(ert-deftest pygn-mode-display-svg-board-at-pos-01 nil
  "The SVG board replaces the board buffer's contents with the image and fits the window."
  (pygn-mode-board-test-with-board-buffer
    (let (fit)
      (cl-letf (((symbol-function 'pygn-mode-pgn-to-board)
                 (lambda (_pgn format) (should (eq 'svg format)) "<svg/>"))
                ((symbol-function 'create-image) (lambda (&rest args) (cons 'image args)))
                ((symbol-function 'insert-image) (lambda (image) (insert (format "%S" image))))
                ((symbol-function 'pygn-mode--display-board-buffer)
                 (lambda (_b f) (setq fit f))))
        (with-current-buffer (pygn-mode--get-or-create-board-buffer)
          (let ((inhibit-read-only t)) (insert "stale")))
        (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
          (pygn-mode-display-svg-board-at-pos (point)))
        (with-current-buffer pygn-mode-board-buffer-name
          (should (equal "(image \"<svg/>\" svg t)" (buffer-string)))
          (should-not cursor-type))
        (should (eq t fit))))))

(ert-deftest pygn-mode-display-svg-board-at-pos-02 nil
  "A server failure leaves the board buffer untouched."
  (pygn-mode-board-test-with-board-buffer
    (cl-letf (((symbol-function 'pygn-mode-pgn-to-board) (lambda (&rest _) (error "Bad response"))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
        (should-error (pygn-mode-display-svg-board-at-pos (point)))))
    (should-not (get-buffer pygn-mode-board-buffer-name))))

(ert-deftest pygn-mode--save-gui-board-at-pos-01 nil
  "Saving writes the SVG at the chosen size to the chosen file."
  (let (saved size)
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest args) (should (equal "400" (nth 6 args))) "250"))
              ((symbol-function 'read-file-name) (lambda (&rest _) "board.svg"))
              ((symbol-function 'pygn-mode-pgn-to-board)
               (lambda (_pgn _format) (setq size pygn-mode-board-size) "<svg/>"))
              ((symbol-function 'write-file)
               (lambda (name &rest _) (setq saved (cons name (buffer-string))))))
      (let ((pygn-mode-board-size 400))
        (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 *\n"
          (pygn-mode--save-gui-board-at-pos (point)))))
    (should (equal "250" size))
    (should (equal '("board.svg" . "<svg/>") saved))))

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
  "`pygn-mode-display-variation-board-at-pos' shows the variation's PGN, standing for POS in this buffer."
  (let (shown)
    (cl-letf (((symbol-function 'pygn-mode--display-board-pgn)
               (lambda (pgn source pos) (setq shown (list pgn source pos)))))
      (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 (1. d4 d5) e5 *\n"
        (search-forward "d5")
        (pygn-mode-display-variation-board-at-pos (point))
        (should (eq (current-buffer) (nth 1 shown)))
        (should (= (point) (nth 2 shown)))))
    (should (string-match-p "1\\. ?d4 d5" (car shown)))
    (should-not (string-match-p "e5" (car shown)))))

(ert-deftest pygn-mode-display-variation-board-at-pos-03 nil
  "Outside any game, the variation board shows the stub game."
  (let (shown)
    (cl-letf (((symbol-function 'pygn-mode--display-board-pgn)
               (lambda (pgn _source _pos) (setq shown pgn)))
              ((symbol-function 'pygn-mode-pgn-at-pos-as-if-variation) (lambda (_pos) nil)))
      (with-temp-buffer
        (pygn-mode-display-variation-board-at-pos 1)))
    (should (equal (pygn-mode--pgn-or-stub nil) shown))))

(ert-deftest pygn-mode-mouse-display-variation-board-01 nil
  "A mouse click displays the variation board at the clicked position of the clicked window's buffer."
  ;; WHY a real event: byte-compiled code inlines the `posn-*' and
  ;; `event-start' accessors, so mocking those functions has no effect there.
  (let ((buf (generate-new-buffer " *mouse-test*")) shown)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer buf (insert "abcdef"))
          (set-window-buffer (selected-window) buf)
          (cl-letf (((symbol-function 'pygn-mode-display-variation-board-at-pos)
                     (lambda (pos) (setq shown (cons (current-buffer) pos)))))
            (with-temp-buffer
              (pygn-mode-mouse-display-variation-board
               `(mouse-2 (,(selected-window) 3 (0 . 0) 0)))))
          (should (equal (cons buf 3) shown)))
      (kill-buffer buf))))

(ert-deftest pygn-mode--display-board-pgn-01 nil
  "`pygn-mode--display-board-pgn' picks the GUI board when graphical, else text."
  (let (called)
    (cl-letf (((symbol-function 'pygn-mode--display-gui-board)
               (lambda (pgn source pos) (setq called (list 'gui pgn source pos))))
              ((symbol-function 'pygn-mode--display-text-board)
               (lambda (pgn) (setq called (list 'text pgn)))))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
        (pygn-mode--display-board-pgn "P" 'src 4)
        (should (equal '(gui "P" src 4) called)))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
        (pygn-mode--display-board-pgn "P" 'src 4)
        (should (equal '(text "P") called))))))

;;; board keys

(defmacro pygn-mode-board-test-with-source (&rest body)
  "Run BODY in a two-move PGN buffer that is the board's source, point at its start.
Binds `shown' to the positions displayed, newest first."
  (declare (indent 0))
  `(let ((shown nil))
     (pygn-mode-test-with-string "[Event \"?\"]\n\n1. e4 e5 *\n"
       (let ((pygn-mode--board-source-buffer (current-buffer)))
         (cl-letf (((symbol-function 'pygn-mode-display-variation-board-at-pos)
                    (lambda (pos) (push (list 'variation (current-buffer) pos) shown)))
                   ((symbol-function 'pygn-mode-display-board-at-pos)
                    (lambda (pos &rest _) (push (list 'mainline (current-buffer) pos) shown))))
           ,@body)))))

(ert-deftest pygn-mode--board-relay-01 nil
  "A relayed move steps the PGN buffer and shows the new position."
  (pygn-mode-board-test-with-source
    (let ((source (current-buffer)))
      (with-temp-buffer (pygn-mode--board-relay 'pygn-mode-next-move))
      (should (looking-at-p "e4"))
      (should (equal (list (list 'variation source (point))) shown)))))

(ert-deftest pygn-mode--board-relay-02 nil
  "A relayed command that displays the board itself is displayed once."
  (pygn-mode-board-test-with-source
    (with-temp-buffer (pygn-mode--board-relay 'pygn-mode-next-move-follow-board))
    (should (equal (list (list 'mainline (current-buffer) (point))) shown))))

(ert-deftest pygn-mode--board-relay-03 nil
  "With the PGN buffer displayed, its window's point moves and the selection is kept."
  (pygn-mode-board-test-with-source
    (let ((source (current-buffer)))
      (save-window-excursion
        (delete-other-windows)
        (let ((board-win (selected-window)) (win (split-window)))
          (set-window-buffer win source)
          (set-window-point win (point-min))
          (pygn-mode--board-relay 'pygn-mode-next-move)
          (should (eq board-win (selected-window)))
          (should (= (window-point win) (nth 2 (car shown))))
          (should (> (window-point win) 1)))))))

(ert-deftest pygn-mode--board-relay-04 nil
  "Relaying with no live PGN buffer logs and signals."
  (let ((pygn-mode--board-source-buffer nil))
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode--board-relay 'pygn-mode-next-move))
      (should (pygn-mode-test-log-matches-p log "board: no live source buffer")))))

(ert-deftest pygn-mode--board-relayed-commands-01 nil
  "Every relayed command exists."
  (dolist (cell pygn-mode--board-relayed-commands)
    (should (commandp (car cell)))))

(ert-deftest pygn-mode--board-keymap-01 nil
  "The board map relays exactly the keys the PGN buffer uses, and ends previews."
  (let (relayed)
    (cl-letf (((symbol-function 'pygn-mode--board-relay) (lambda (c) (push c relayed))))
      (with-temp-buffer
        (let ((local (make-sparse-keymap)))
          (define-key local "l" #'pygn-mode-next-move)
          (define-key local "h" #'pygn-mode-previous-move)
          (define-key local "x" #'pygn-mode-echo-fen-at-pos)
          (use-local-map local))
        (let ((map (pygn-mode--board-keymap (current-buffer))))
          (call-interactively (lookup-key map "l"))
          (call-interactively (lookup-key map "h"))
          (should (equal '(pygn-mode-previous-move pygn-mode-next-move) relayed))
          (should-not (lookup-key map "x"))
          (should-not (lookup-key map [menu-bar]))
          (should (eq 'pygn-mode-board-end-preview (lookup-key map [escape]))))))))

(ert-deftest pygn-mode--board-install-keys-01 nil
  "Keys outrank emulation maps, and are read again only for another PGN buffer."
  (let ((reads 0) (map (make-sparse-keymap)) (emulation (make-sparse-keymap)))
    (define-key map "l" 'from-board)
    (define-key emulation "l" 'from-emulation)
    (cl-letf (((symbol-function 'pygn-mode--board-keymap) (lambda (_s) (cl-incf reads) map)))
      (with-temp-buffer
        (insert " ")
        (goto-char (point-min))
        (pygn-mode--board-install-keys (current-buffer) 'a)
        (pygn-mode--board-install-keys (current-buffer) 'a)
        (should (= 1 reads))
        (let ((emulation-mode-map-alists (list (list (cons t emulation)))))
          (should (eq 'from-board (key-binding "l")))
          (goto-char (point-max))
          (should (eq 'from-board (key-binding "l"))))
        (pygn-mode--board-install-keys (current-buffer) 'b)
        (should (= 2 reads))))))

(ert-deftest pygn-mode-board-end-preview-01 nil
  "Ending a preview calls the page."
  (let (called)
    (cl-letf (((symbol-function 'pygn-mode-xwidget-call) (lambda (_b f json) (setq called (list f json)))))
      (pygn-mode-board-end-preview))
    (should (equal '("endPreview" "null") called))))

;;; games list

(defconst pygn-mode-board-test-games
  "[Event \"Open\"]\n[Date \"2020.01.01\"]\n[White \"Ann\"]\n[Black \"Bob\"]\n[Result \"1-0\"]\n\n1. e4 e5 1-0\n\n[Event \"Cup\"]\n[White \"C \\\"Q\\\" D\"]\n\n1. d4 *\n"
  "Two games, the second missing tags and quoting a name.")

(ert-deftest pygn-mode--board-header-tags-01 nil
  "Header tags are read in order, unescaping quotes."
  (should (equal '(("Event" . "A") ("White" . "C \"Q\" D"))
                 (pygn-mode--board-header-tags "[Event \"A\"]\n[White \"C \\\"Q\\\" D\"]"))))

(ert-deftest pygn-mode--board-games-01 nil
  "Games are listed with their headers, \"?\" for missing tags."
  (pygn-mode-test-with-string pygn-mode-board-test-games
    (let ((games (pygn-mode--board-games (current-buffer))))
      (should (= 2 (length games)))
      (should (equal '(0 "Ann" "Bob" "1-0" "Open" "2020.01.01")
                     (mapcar (lambda (k) (plist-get (nth 0 games) k))
                             '(:index :white :black :result :event :date))))
      (should (equal '(1 "C \"Q\" D" "?" "?")
                     (mapcar (lambda (k) (plist-get (nth 1 games) k))
                             '(:index :white :black :result))))
      (should (< (plist-get (nth 0 games) :start) (plist-get (nth 1 games) :start))))))

(ert-deftest pygn-mode--board-games-02 nil
  "The games list is cached until the buffer changes."
  (pygn-mode-test-with-string pygn-mode-board-test-games
    (let ((walks 0) (real (symbol-function 'pygn-mode--map-games)))
      (cl-letf (((symbol-function 'pygn-mode--map-games)
                 (lambda (f) (cl-incf walks) (funcall real f))))
        (pygn-mode--board-games (current-buffer))
        (pygn-mode--board-games (current-buffer))
        (should (= 1 walks))
        (goto-char (point-max))
        (insert "\n")
        (pygn-mode--board-games (current-buffer))
        (should (= 2 walks))))))

(ert-deftest pygn-mode--board-games-json-01 nil
  "The games JSON names the source, the current game and each game without positions."
  (pygn-mode-test-with-string pygn-mode-board-test-games
    (search-forward "d4")
    (let ((json (json-parse-string (pygn-mode--board-games-json (current-buffer) (point))
                                   :object-type 'alist)))
      (should (equal (buffer-name) (alist-get 'source json)))
      (should (= 1 (alist-get 'current json)))
      (should (equal "Ann" (alist-get 'white (aref (alist-get 'games json) 0))))
      (should-not (assq 'start (aref (alist-get 'games json) 0))))))

(ert-deftest pygn-mode--board-games-json-02 nil
  "Outside every game the current game is null."
  (pygn-mode-test-with-string pygn-mode-board-test-games
    (cl-letf (((symbol-function 'pygn-mode-game-start-position) (lambda (_pos) nil)))
      (should (eq :null (alist-get 'current (json-parse-string
                                             (pygn-mode--board-games-json (current-buffer) 1)
                                             :object-type 'alist)))))))

(ert-deftest pygn-mode--board-goto-game-01 nil
  "Going to a game moves point in the source buffer and shows that position."
  (pygn-mode-test-with-string pygn-mode-board-test-games
    (let ((pygn-mode--board-source-buffer (current-buffer)) shown)
      (cl-letf (((symbol-function 'pygn-mode-display-board-at-pos)
                 (lambda (pos) (setq shown (cons (current-buffer) pos)))))
        (goto-char (point-min))
        (pygn-mode--board-goto-game 1))
      (should (= (point) (plist-get (nth 1 (pygn-mode--board-games (current-buffer))) :start)))
      (should (equal (cons (current-buffer) (point)) shown)))))

(ert-deftest pygn-mode--board-goto-game-02 nil
  "An unknown game index logs and signals without moving point."
  (pygn-mode-test-with-string pygn-mode-board-test-games
    (let ((pygn-mode--board-source-buffer (current-buffer)))
      (pygn-mode-test-with-captured-log log
        (should-error (pygn-mode--board-goto-game 7))
        (should (pygn-mode-test-log-matches-p log "board: goto-game with unknown index=7")))
      (should (= (point) (point-min))))))

(ert-deftest pygn-mode--board-goto-game-03 nil
  "A dead source buffer logs and signals."
  (let ((pygn-mode--board-source-buffer (generate-new-buffer " *gone*")))
    (kill-buffer pygn-mode--board-source-buffer)
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode--board-goto-game 0))
      (should (pygn-mode-test-log-matches-p log "board: no live source buffer")))))

(ert-deftest pygn-mode--board-on-page-message-06 nil
  "A goto-game message goes to that game."
  (let (went)
    (cl-letf (((symbol-function 'pygn-mode--board-goto-game) (lambda (i) (setq went i))))
      (pygn-mode--board-on-page-message "{\"kind\":\"goto-game\",\"index\":4}"))
    (should (= 4 went))))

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

(ert-deftest pygn-mode--board-analysis-send-01 nil
  "Board requests route the analysis server's output back to the board."
  (pygn-mode-board-test-with-analysis-send
    (pygn-mode--board-analysis-send :stop nil :none "-")
    (should (equal '((pygn-mode--board-on-analysis-output :stop nil :none "-")) requests))))

(ert-deftest pygn-mode--board-on-page-message-07 nil
  "Every page message reaches the server through `pygn-mode--board-analysis-send'."
  (let (kinds)
    (cl-letf (((symbol-function 'pygn-mode--board-analysis-send)
               (lambda (command &rest _) (push command kinds)))
              ((symbol-function 'pygn-mode-analysis-send)
               (lambda (&rest _) (error "Hand-rolled send"))))
      (dolist (raw '("{\"kind\":\"stop\"}" "{\"kind\":\"config-get\"}"
                     "{\"kind\":\"config-set\",\"config\":{}}"
                     "{\"kind\":\"analyze\",\"id\":1,\"fen\":\"x\",\"lines\":1,\"depth\":1,\"threats\":false}"))
        (pygn-mode--board-on-page-message raw)))
    (should (equal '(:stop :config-get :config-set :analyze) (reverse kinds)))))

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
