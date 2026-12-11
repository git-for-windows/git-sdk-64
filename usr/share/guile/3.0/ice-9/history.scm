;;;; 	Copyright (C) 2000, 2001, 2004, 2006, 2010 Free Software Foundation, Inc.
;;;; 
;;;; This library is free software; you can redistribute it and/or
;;;; modify it under the terms of the GNU Lesser General Public
;;;; License as published by the Free Software Foundation; either
;;;; version 3 of the License, or (at your option) any later version.
;;;; 
;;;; This library is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;;; Lesser General Public License for more details.
;;;; 
;;;; You should have received a copy of the GNU Lesser General Public
;;;; License along with this library; if not, write to the Free Software
;;;; Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
;;;; 

;;;; A simple value history support

(define-module (ice-9 history)
  #:autoload (system syntax) (syntax?)
  #:use-module (ice-9 match)
  #:export (value-history-enabled?
            enable-value-history!
            disable-value-history!
            clear-value-history!))

(define-module* '(value-history))

(define *value-history-enabled?* #f)
(define (value-history-enabled?)
  *value-history-enabled?*)

(define (use-value-history x)
  (module-use! (current-module)
	       (resolve-interface '(value-history))))

;;; Similar to Common Lisp REPL:
;;;
;;;  $+ $++ $+++: Are inputs history that are shifted on each expression
;;;  evaluated.  These are transformed to datum if the expression was a
;;;  syntax.
;;;
;;;  $* $** $***: Are individual outputs history that are shifted on
;;;  each returned value.  An expression returning multiple values will
;;;  shift the output history by the amount of returned values.
;;;
;;;  $/ $// $///: Are group outputs history that are shift on each
;;;  expression evaluted.
;;;
;;; Example:
;;;   scheme@(guile-user)> 1
;;;   $1 = 1
;;;   scheme@(guile-user)> (values $+ $* $/)
;;;   $2 = 1
;;;   $3 = 1
;;;   $4 = (1)
;;;   scheme@(guile-user)> (values 1 2 3 4 5)
;;;   $5 = 1
;;;   $6 = 2
;;;   $7 = 3
;;;   $8 = 4
;;;   $9 = 5
;;;   scheme@(guile-user)> (values $+ $* $/ $++ $** $//)
;;;   $10 = (values 1 2 3 4 5)
;;;   $11 = 5
;;;   $12 = (1 2 3 4 5)
;;;   $13 = (values $+ $* $/)
;;;   $14 = 4
;;;   $15 = (1 1 (1))
(define shift-recent-history-variables
  (let ((nothing (list 'nothing))
        (history (resolve-module '(value-history))))
    (lambda (exp values)
      "Shift the recent history variables by pushing an expression EXP and a
list of VALUES,

EXP is used to shift the recent history variables $+, $++, and $+++.

Each value in VALUES is used to shift the recent variables $*, $**, and
$***.

The list VALUES is used to hift the recent variables $/, $//, and $///.
"
      (define (shift! value chain)
        (match chain
          ((head . tail)
           (let ((old (module-ref history head nothing)))
             (cond
              ((eq? old nothing)
               (module-define! history head value)
               (module-export! history (list head)))
              (else
               (module-set! history head value)
               (shift! old tail)))))
          (() #f)))

      (let ((exp (if (syntax? exp)
                     (syntax->datum exp)
                     exp)))
        (shift! exp '($+ $++ $+++)))

      (for-each
       (lambda (value)
         (shift! value '($* $** $***)))
       values)

      (shift! values '($/ $// $///)))))

(define save-value-history
  (let ((count 0)
	(history (resolve-module '(value-history))))
    (lambda (v)
      (if (not (unspecified? v))
	  (let* ((c (1+ count))
		 (s (string->symbol (simple-format #f "$~A" c))))
	    (simple-format #t "~A = " s)
	    (module-define! history s v)
	    (module-export! history (list s))
	    (set! count c))))))

(define (enable-value-history!)
  (if (not (value-history-enabled?))
      (begin
        (add-hook! before-eval-hook use-value-history)
        (add-hook! before-print-hook save-value-history)
        (add-hook! before-print-with-exp-hook shift-recent-history-variables)
        (set! *value-history-enabled?* #t))))

(define (disable-value-history!)
  (if (value-history-enabled?)
      (begin
        (remove-hook! before-eval-hook use-value-history)
        (remove-hook! before-print-hook save-value-history)
        (remove-hook! before-print-with-exp-hook shift-recent-history-variables)
        (set! *value-history-enabled?* #f))))

(define (clear-value-history!)
  (let ((history (resolve-module '(value-history))))
    (hash-clear! (module-obarray history))
    (hash-clear! (module-obarray (module-public-interface history)))))

(enable-value-history!)
