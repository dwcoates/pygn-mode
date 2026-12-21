;; -*- lexical-binding: t -*-

(require 'pygn-mode)
(require 'pygn-mode-test-helpers)

;; No process is ever started: `pygn-mode--start-server-process' and the
;; process primitives are mocked, and process properties live on a fake
;; process symbol.

(defmacro pygn-mode-analysis-test-with-process (&rest body)
  "Run BODY with a fake live analysis process.
Binds `sent' (requests written, newest first), `started' (start calls),
`handled' (handler calls, newest first) and `proc'."
  (declare (indent 0))
  `(let ((sent nil) (started nil) (handled nil) (live t)
         (proc 'fake-proc) (pprops (make-hash-table))
         (pygn-mode-analysis--process nil))
     (cl-letf (((symbol-function 'pygn-mode--python-chess-guard) #'ignore)
               ((symbol-function 'pygn-mode--start-server-process)
                (lambda (&rest args) (push args started) proc))
               ((symbol-function 'process-live-p) (lambda (_p) live))
               ((symbol-function 'process-put) (lambda (_p k v) (puthash k v pprops)))
               ((symbol-function 'process-get) (lambda (_p k) (gethash k pprops)))
               ((symbol-function 'process-id) (lambda (_p) 42))
               ((symbol-function 'process-send-string) (lambda (_p s) (push s sent)))
               ((symbol-function 'delete-process) (lambda (_p) (setq live nil)))
               ((symbol-function 'pygn-mode-analysis-test-handler)
                (lambda (type payload) (push (list type payload) handled))))
       ,@body)))

;;; start / send / kill

(ert-deftest pygn-mode-analysis-send-01 nil
  "The first send starts the server in analysis mode with the config file."
  (pygn-mode-analysis-test-with-process
    (let ((pygn-mode-board-config-file "/tmp/cfg.json"))
      (pygn-mode-analysis-send 'pygn-mode-analysis-test-handler :stop nil :none "-"))
    (should (= 1 (length started)))
    (let ((args (car started)))
      (should (equal "pygn-mode-analysis" (nth 0 args)))
      (should (equal '("--analysis" "--config-file" "/tmp/cfg.json") (nth 1 args)))
      (should (eq #'pygn-mode-analysis--filter (plist-get (nthcdr 2 args) :filter)))
      (should (eq #'pygn-mode-analysis--sentinel (plist-get (nthcdr 2 args) :sentinel))))
    (should (eq 'pygn-mode-analysis-test-handler (process-get proc 'pygn-handler)))
    (should (equal (list (format ":version %s :stop  -- :none -\n" pygn-mode-version)) sent))))

(ert-deftest pygn-mode-analysis-send-02 nil
  "Later sends reuse the running server."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis-send 'pygn-mode-analysis-test-handler :stop nil :none "-")
    (pygn-mode-analysis-send 'pygn-mode-analysis-test-handler :config-get nil :none "-")
    (should (= 1 (length started)))
    (should (= 2 (length sent)))))

(ert-deftest pygn-mode-analysis-kill-01 nil
  "Killing marks the exit as wanted, deletes the process and forgets it."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis-send 'pygn-mode-analysis-test-handler :stop nil :none "-")
    (pygn-mode-test-with-captured-log log
      (pygn-mode-analysis-kill)
      (should (pygn-mode-test-log-matches-p log "analysis: killing pid=42")))
    (should (process-get proc 'pygn-killed))
    (should-not live)
    (should-not pygn-mode-analysis--process)))

(ert-deftest pygn-mode-analysis-kill-02 nil
  "Killing with no server running does nothing."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis-kill)
    (should live)))

;;; filter and dispatch

(ert-deftest pygn-mode-analysis--filter-01 nil
  "Output is dispatched line by line, holding back an unfinished line."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (let ((v pygn-mode-version))
      (pygn-mode-test-with-captured-log _log
        (pygn-mode-analysis--filter proc (format "Server started.\n:version %s :config {\"a\"" v))
        (should-not handled)
        (pygn-mode-analysis--filter proc (format ": 1}\n\n:version %s :analysis {}\n" v))))
    (should (equal '((:config "{\"a\": 1}") (:analysis "{}")) (reverse handled)))
    (should (equal "" (process-get proc 'pygn-partial)))))

(ert-deftest pygn-mode-analysis--dispatch-line-01 nil
  "The startup line is logged, not handed to the handler."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (pygn-mode-test-with-captured-log log
      (pygn-mode-analysis--dispatch-line proc "Server started.")
      (should (pygn-mode-test-log-matches-p log "analysis: server ready pid=42")))
    (should-not handled)))

(ert-deftest pygn-mode-analysis--dispatch-line-02 nil
  "A version mismatch logs, stops the server and signals."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode-analysis--dispatch-line proc ":version 0.0.1 :config {}"))
      (should (pygn-mode-test-log-matches-p log "analysis: version mismatch .* got=0.0.1")))
    (should-not live)
    (should-not handled)))

(ert-deftest pygn-mode-analysis--dispatch-line-03 nil
  "A line with no response type logs and signals."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode-analysis--dispatch-line
                     proc (format ":version %s config" pygn-mode-version)))
      (should (pygn-mode-test-log-matches-p log "analysis: malformed line")))
    (should-not handled)))

;;; sentinel

(ert-deftest pygn-mode-analysis--sentinel-01 nil
  "An unexpected exit is logged and reported to the handler."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (setq live nil)
    (pygn-mode-test-with-captured-log log
      (pygn-mode-analysis--sentinel proc "exited abnormally with code 1\n")
      (should (pygn-mode-test-log-matches-p log "analysis: server exited unexpectedly")))
    (should (equal '((:analysis-exit "exited abnormally with code 1")) handled))
    (should-not pygn-mode-analysis--process)))

(ert-deftest pygn-mode-analysis--sentinel-02 nil
  "A wanted exit (after `pygn-mode-analysis-kill') is not reported."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (pygn-mode-analysis-kill)
    (pygn-mode-analysis--sentinel proc "killed\n")
    (should-not handled)))

(ert-deftest pygn-mode-analysis--sentinel-03 nil
  "A status change of a live process is ignored."
  (pygn-mode-analysis-test-with-process
    (pygn-mode-analysis--start 'pygn-mode-analysis-test-handler)
    (pygn-mode-analysis--sentinel proc "run\n")
    (should-not handled)
    (should (eq proc pygn-mode-analysis--process))))

;;; pygn-mode-analysis-test.el ends here
