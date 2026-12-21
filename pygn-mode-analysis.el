;;; pygn-mode-analysis.el --- streaming engine analysis process for pygn-mode  -*- lexical-binding: t -*-

;; Copyright (c) 2019-2024, Roland Walker, Dodge Coates

;; This file is part of pygn-mode.

;;; Commentary:

;; The board's engine analysis runs in a second `pygn_server.py' process,
;; started with --analysis.  Unlike the request/response server, it answers
;; asynchronously: an :analyze request streams one :analysis line per
;; completed depth until the next request supersedes it.  This file owns
;; that process: it starts it on first use, writes requests to it, splits
;; its output into lines and hands each parsed line to the handler named at
;; start (by symbol, so a reload of the handler reaches a running process).
;;
;; The process also owns the board's saved settings, in
;; `pygn-mode-board-config-file'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar pygn-mode-version)
(declare-function pygn-mode--log "pygn-mode")
(declare-function pygn-mode--log-verbose "pygn-mode")
(declare-function pygn-mode--start-server-process "pygn-mode")
(declare-function pygn-mode--format-request "pygn-mode")
(declare-function pygn-mode--split-response "pygn-mode")
(declare-function pygn-mode--python-chess-guard "pygn-mode")

(defcustom pygn-mode-board-config-file
  (locate-user-emacs-file "pygn-mode-board.json")
  "File in which the graphical board saves its analysis settings.
The analysis server reads and writes it; the board page edits it."
  :group 'pygn
  :type 'file)

(defvar pygn-mode-analysis--process nil
  "The running analysis server process, or nil.")

(defun pygn-mode-analysis-running-p ()
  "Return non-nil when the analysis server process is live."
  (and pygn-mode-analysis--process
       (process-live-p pygn-mode-analysis--process)))

(defun pygn-mode-analysis--start (handler)
  "Start the analysis server, sending its parsed output to HANDLER.
HANDLER is a function symbol called with (TYPE PAYLOAD) for each line."
  (pygn-mode--python-chess-guard)
  (let ((config (expand-file-name pygn-mode-board-config-file)))
    (pygn-mode--log "analysis: starting config=%s" config)
    (setq pygn-mode-analysis--process
          (pygn-mode--start-server-process
           "pygn-mode-analysis" (list "--analysis" "--config-file" config)
           :filter #'pygn-mode-analysis--filter
           :sentinel #'pygn-mode-analysis--sentinel))
    (process-put pygn-mode-analysis--process 'pygn-handler handler)
    (process-put pygn-mode-analysis--process 'pygn-partial "")
    pygn-mode-analysis--process))

(defun pygn-mode-analysis-kill ()
  "Stop the analysis server process, if it is running."
  (when (pygn-mode-analysis-running-p)
    (pygn-mode--log "analysis: killing pid=%s" (process-id pygn-mode-analysis--process))
    ;; WHY: mark the kill as wanted first, so the sentinel does not report
    ;; this exit to the page as a crash.
    (process-put pygn-mode-analysis--process 'pygn-killed t)
    (delete-process pygn-mode-analysis--process))
  (setq pygn-mode-analysis--process nil))

(defun pygn-mode-analysis-send (handler command options payload-type payload)
  "Send COMMAND with OPTIONS, PAYLOAD-TYPE and PAYLOAD to the analysis server.
Start the server first, with HANDLER (see `pygn-mode-analysis--start'),
when it is not running.  Requests written before the server reads them
wait in its input pipe, so none is lost to its startup."
  (unless (pygn-mode-analysis-running-p)
    (pygn-mode-analysis--start handler))
  (pygn-mode--log-verbose "analysis: send cmd=%s" command)
  (process-send-string pygn-mode-analysis--process
                       (pygn-mode--format-request command options payload-type payload)))

(defun pygn-mode-analysis--filter (process output)
  "Split OUTPUT of PROCESS into lines and dispatch each complete one."
  (let* ((text (concat (process-get process 'pygn-partial) output))
         (lines (split-string text "\n")))
    ;; WHY: the last element is the text after the final newline, a line
    ;; still being written; it waits for the next chunk.
    (process-put process 'pygn-partial (car (last lines)))
    (dolist (line (butlast lines))
      (unless (string-empty-p line)
        (pygn-mode-analysis--dispatch-line process line)))))

(defun pygn-mode-analysis--dispatch-line (process line)
  "Parse LINE from PROCESS and hand it to the process's handler."
  (if (string= line "Server started.")
      (pygn-mode--log "analysis: server ready pid=%s" (process-id process))
    (pcase-let ((`(,version ,type ,payload) (pygn-mode--split-response line)))
      (unless (equal version pygn-mode-version)
        (pygn-mode--log "analysis: version mismatch expected=%s got=%s line=%S"
                        pygn-mode-version version line)
        (pygn-mode-analysis-kill)
        (error "The pygn-mode analysis server answered version %s, expected %s; stopped it"
               version pygn-mode-version))
      (unless type
        (pygn-mode--log "analysis: malformed line=%S" line)
        (error "Malformed line from the pygn-mode analysis server: %S" line))
      (funcall (process-get process 'pygn-handler) type payload))))

(defun pygn-mode-analysis--sentinel (process event)
  "Report an unexpected exit of PROCESS, described by EVENT, to its handler."
  (unless (process-live-p process)
    (when (eq process pygn-mode-analysis--process)
      (setq pygn-mode-analysis--process nil))
    (unless (process-get process 'pygn-killed)
      (let ((what (string-trim event)))
        (pygn-mode--log "analysis: server exited unexpectedly event=%s" what)
        (funcall (process-get process 'pygn-handler) :analysis-exit what)))))

(provide 'pygn-mode-analysis)

;;; pygn-mode-analysis.el ends here
