;;; js-math.el -- emulates JavaScript arithmetic functions with calc library

;; Author:  Steve Yegge (steve.yegge@gmail.com)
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
;; The `js-runtime' library uses Emacs 64-bit floats to represent numbers,
;; which usually yields the same results as math in SpiderMonkey and Rhino.
;;
;; Emacs provides floating-point versions of ceiling, floor, and many of
;; the other built-in functions used by (or provided by) JavaScript.
;; However, some are missing -- e.g., the shift functions lsh, rsh, ash --
;; and truncating the arguments to Emacs integers yields wrong results
;; for larger operands.
;;
;; Emacs 22 bundles Dave Gillespie's world-class `calc' mathematics package.
;; Calc provides lisp-level programmability, so we can use it to obtain as
;; much precision as we need.  The easiest way to do this is with `defmath',
;; a macro that automatically converts Emacs built-in functions and data
;; types to Calc's representations.
;;
;; There are a few problems to solve.  One is restricting Calc's precision
;; to that specified by ECMA.  Another passing numbers into and out of our
;; defmath functions. A third problem is emulating the mistakes:  for instance,
;; (7 << 29) yields -536870912 in JavaScript.  We should try to fake the same
;; integer overflow/underflow produced by the C library functions.
;;
;; Eventually I'd like to structure things so that calc is only loaded when
;; a script actually needs the additional power it provides.  Initially, though,
;; I've got to focus on compatibility with ECMA-262 and SpiderMonkey, so I'll
;; worry about the autoloads later.

;;; Code:

;; Lots of work to do - this is just a placeholder.
;; The results of these functions do not fake C lib overflow/underflow.

;; Since these -particular- functions can be implemented with multiplication
;; and division, I'll leave them as examples.

(defmath js-lsh (x y)
  "Left-shift X by Y.
This macro produces the function `calcFunc-js-lsh'.
The return value is a string containing the result."
  (calc-eval (lsh x y)))

(defmath js-rsh (x y)
  "Right-shift X by Y.
This macro produces the function `calcFunc-js-rsh'.
The return value is a string containing the result."
  (calc-eval (ash x (- y))))

(defmath js-ursh (x y)
  "Unsigned -shift X by Y.
This macro produces the function `calcFunc-js-ursh'.
The return value is a string containing the result.
The result does not fake integer overflow or underflow, so its precision
is currently too high for properly emulating the standard C math library."
  (calc-eval (lsh x (- y))))

(provide 'js-math)

;;; js-math.el ends here
