;;; js-debug.el -- a source-level debugger for EmacsScript

;; Author: Steve Yegge (steve.yegge@gmail.com)
;; Version: 2008.10.30
;; Keywords:  javascript languages

;; Copyright 2008 Steve Yegge
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
;; implied.  See the License for the specific language governing
;; permissions and limitations under the License.

;;; Commentary:
;;
;; An incurably dodgy debugger interface.
;; Uses the simplest workable approach:
;;  - debugger is global, and globally on or off
;;  - js-exec calls debugger (if present) on every entry/exit

;;; Code:

(require 'js-exec)

(defun js-debug ()
  "Toggle the JS debugger on or off."
  (interactive)
  (if js-exec-debugger
      (progn
        (js-exec-unregister-debugger)
        (message "JS debugging disabled"))
    (js-exec-register-debugger #'js-debug-callback)
    (message "JS debugging enabled")))

(defun js-debug-callback (op context node &rest args)
  "Debugger callback for JS evaluator.
OP is the operation being signaled to the debugger.
It can be any of:

  'enter - about to execute an AST node
  'exit  - finished executing an AST node
  'unwind - the stack is unwinding from an exceptino

CONTEXT is the current execution context.
NODE is the current AST node.
ARGS is dependent on OP:

  'enter - (EXECUTOR) - the evaluator function about to execute
  'exit  - (RESULT)   - the result of the evaluation
  'unwind - nil       - no extra arguments"
  (case op
    (enter (js-debug-exec context node (car args)))
    (exit (js-debug-exit context node (car args)))
    (unwind (js-debug-unwind context node))
    (t
     (error "Unknown debugger op: %s" op))))

;;; Plan:
;;
;; - integrate with console for the shell
;; - maintain user breakpoint list (file/line/enabled/code-to-run)
;; - step-over sets a breakpoint "after" current expression
;;   (simplest approach => next line)
;; - step-into sets a "stop after next exec" global flag
;; - call `recursive-edit' to "pause" when breakpoint is hit
;; - pull up source file and line if available, highlight w/ overlay
;;   - put source file in special minor-mode

(defun js-debug-exec (context node executor)
  (read-string (format "Executing %s " executor)))

(defun js-debug-exit (context node executor)
  nil)

(defun js-debug-unwind (context node)
  nil)

(provide 'js-debug)
