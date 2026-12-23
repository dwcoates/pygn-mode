;; -*- lexical-binding: t -*-

(require 'pygn-mode)
(require 'pygn-mode-test-helpers)

;;; pygn-mode--split-response

(ert-deftest pygn-mode--split-response-01 nil
  "A well-formed response splits into version, type keyword and payload."
  (should (equal '("0.7.0" :fen "a b c")
                 (pygn-mode--split-response ":version 0.7.0 :fen a b c\n"))))

(ert-deftest pygn-mode--split-response-02 nil
  "A response without :version has a nil version."
  (should (equal '(nil nil nil) (pygn-mode--split-response ":fen x\n"))))

(ert-deftest pygn-mode--split-response-03 nil
  "A response with a version but no type keyword has nil type and payload."
  (should (equal '("0.7.0" nil nil) (pygn-mode--split-response ":version 0.7.0 fen\n"))))

(ert-deftest pygn-mode--split-response-04 nil
  "An empty response signals."
  (should-error (pygn-mode--split-response "\n\n")))

;;; pygn-mode--parse-response

(ert-deftest pygn-mode--parse-response-01 nil
  "A matching version yields (TYPE PAYLOAD)."
  (should (equal '(:fen "x") (pygn-mode--parse-response
                              (format ":version %s :fen x\n" pygn-mode-version)))))

(ert-deftest pygn-mode--parse-response-02 nil
  "A version mismatch restarts the server, logs and signals."
  (let (restarted)
    (cl-letf (((symbol-function 'pygn-mode--server-start) (lambda (f) (setq restarted f))))
      (pygn-mode-test-with-captured-log log
        (should-error (pygn-mode--parse-response ":version 0.0.1 :fen x\n"))
        (should (pygn-mode-test-log-matches-p log "version mismatch expected=.* got=0.0.1"))))
    (should (eq 'force restarted))))

(ert-deftest pygn-mode--parse-response-03 nil
  "A malformed response after the version logs and signals without restarting."
  (cl-letf (((symbol-function 'pygn-mode--server-start) (lambda (&rest _) (error "No restart expected"))))
    (pygn-mode-test-with-captured-log log
      (should-error (pygn-mode--parse-response (format ":version %s fen\n" pygn-mode-version)))
      (should (pygn-mode-test-log-matches-p log "malformed response")))))

;;; pygn-mode--format-request

(ert-deftest pygn-mode--format-request-01 nil
  "A request is one line: payload newlines escaped, one real newline at the end."
  (should (equal (format ":version %s :pgn-to-fen  -flipped -- :pgn a\\nb\\n\\n\n" pygn-mode-version)
                 (pygn-mode--format-request :pgn-to-fen '(:flipped t) :pgn "a\nb\n\n"))))

;;; pygn-mode--server-command and pygn-mode--start-server-process

(ert-deftest pygn-mode--server-command-01 nil
  "The command runs the server script with EXTRA-ARGS, log file and debug flag."
  (let ((pygn-mode-python-executable "py")
        (pygn-mode-script-directory "/s/")
        (pygn-mode-log-file "/tmp/l.log")
        (pygn-mode-debug 'verbose))
    (should (equal '("py" "-u" "/s/pygn_server.py" "-" "--analysis" "--log-file" "/tmp/l.log" "--debug")
                   (pygn-mode--server-command '("--analysis"))))))

(ert-deftest pygn-mode--server-command-02 nil
  "Without logging or debug, only the script and EXTRA-ARGS are passed."
  (let ((pygn-mode-python-executable "py")
        (pygn-mode-script-directory "/s/")
        (pygn-mode-log-file nil)
        (pygn-mode-debug nil))
    (should (equal '("py" "-u" "/s/pygn_server.py" "-")
                   (pygn-mode--server-command nil)))))

(ert-deftest pygn-mode--start-server-process-01 nil
  "The process gets the server command, a pipe, UTF-8, and the extra keywords."
  (let (args)
    (cl-letf (((symbol-function 'pygn-mode--make-process)
               (lambda (&rest a) (setq args a) 'proc))
              ((symbol-function 'pygn-mode--server-command)
               (lambda (extra) (cons "cmd" extra))))
      (let ((pygn-mode-pythonpath nil))
        (should (eq 'proc (pygn-mode--start-server-process "n" '("--x") :filter #'ignore)))))
    (should (equal "n" (plist-get args :name)))
    (should (equal '("cmd" "--x") (plist-get args :command)))
    (should (eq 'pipe (plist-get args :connection-type)))
    (should (eq 'utf-8 (plist-get args :coding)))
    (should (eq #'ignore (plist-get args :filter)))))

;;; pygn-mode-server-test.el ends here
