;;;; SRFI 253: Data (Type-)Checking
;;;;
;;;; Copyright (C) 2024 Artyom Bologov
;;;;
;;;; Permission is hereby granted, free of charge, to any person
;;;; obtaining a copy of this software and associated documentation
;;;; files (the "Software"), to deal in the Software without
;;;; restriction, including without limitation the rights to use,
;;;; copy, modify, merge, publish, distribute, sublicense, and/or
;;;; sell copies of the Software, and to permit persons to whom the
;;;; Software is furnished to do so, subject to the following
;;;; conditions:
;;;;
;;;; The above copyright notice and this permission notice shall be
;;;; included in all copies or substantial portions of the Software.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES
;;;; OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
;;;; HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
;;;; WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
;;;; OTHER DEALINGS IN THE SOFTWARE.

;;; Commentary:

;;; This is an implementation of SRFI 253: Data (Type-)Checking

;;; Code:

(define-module (srfi srfi-253)
  #:autoload (oop goops) (is-a?)
  #:use-module (rnrs base)
  #:use-module (srfi srfi-16)
  #:use-module (srfi srfi-9)
  #:export (check-arg
            values-checked
            check-case
            lambda-checked define-checked
            case-lambda-checked
            define-record-type-checked
            check-impl?))

;; assume will assert its first argument and then evaluate
;; unconditionally to #t; assume ignore the rest of its arguments.
(define-syntax assume
  (syntax-rules ()
    ((_ expr rest ...)
     (begin (assert expr) #t))))

(define (check-impl? class)
  (lambda (val)
    (is-a? val class)))

;; check-arg uses optional caller argument in SRFI, but it is not used
;; due to assume single-expression nature.
(define-syntax check-arg
  (syntax-rules ()
    ((_ pred val caller)
     (assume (pred val)))
    ((_ pred val)
     (check-arg pred val 'check-arg))))

;; values-checked needs to let-bind the value in order to return it
;; after checking.
(define-syntax values-checked
  (syntax-rules ()
    ((_ (predicate) value)
     (let ((v value))
       (check-arg predicate v 'values-checked)
       v))
    ((_ (predicate ...) value ...)
     (values (values-checked (predicate) value) ...))))

;; Helper to check-case
;; Parses every clause separately and turns it into a cond clause
(define-syntax %check-case
  (syntax-rules (else)
    ;; If there's an explicit else clause, insert literally.
    ((_ val (clause ...) (else body ...))
     (cond
      clause ...
      (else body ...)))
    ;; If there's no explicit else clause, insert assume.
    ;; The assume is guaranteed to fail if no other clause matches.
    ;; But it tends to list a useful error message, thus the use.
    ((_ val ((clause-check clause-body ...) ...))
     (cond
      (clause-check clause-body ...)
      ...
      (else (assume (or clause-check ...)))))
    ;; Turn the (pred body ...) clause into a proper cond clause
    ((_ val (clause ...) (pred body ...) rest ...)
     (%check-case
      val
      (clause ... ((pred val) body ...))
      rest ...))))

;; check-case binds the value before delegating to %check-case to
;; prevent multiple evaluation that'd happen otherwise.
(define-syntax check-case
  (syntax-rules ()
    ((_ value clause ...)
     (let ((v value))
       (%check-case v () clause ...)))))

;; %lambda-checked walks the list of arguments (the tail of the form)
;; and sorts them into checks (whenever checked) and arg names (for each
;; of them.) Special clause is made for return type checks via =>
;; syntax.
(define-syntax %lambda-checked
  (syntax-rules (=>)
    ;; Terminating clauses, either with returns or without them
    ((_ name (=> (returns ...) body ...) args (checks ...))
     (lambda args
       checks ...
       (values-checked
        (returns ...)
        (begin body ...))))
    ((_ name (body ...) args (checks ...))
     (lambda args
       checks ...
       body ...))
    ;; (arg pred) argument: insert a new check
    ((_ name body (args ...) (checks ...) (arg pred) . rest)
     (%lambda-checked
      name body
      (args ... arg) (checks ... (check-arg pred arg 'name)) . rest))
    ;; Regular symbol arg: simply collect it, no checks
    ((_ name body (args ...) (checks ...) arg . rest)
     (%lambda-checked
      name body
      (args ... arg) (checks ...) . rest))
    ;; Rest argument
    ((_ name body (args ...) (checks ...) . last)
     (%lambda-checked
      name body
      (args ... . last) (checks ...)))))

;; lambda-checked special-cases three lambda argument syntaxes: empty
;; arguments, non-empty list arguments, and symbol "rest" argument.
;; Special cases for empty and rest argument with return checks are
;; provided, with regular args case covered by %lambda-checked.
(define-syntax lambda-checked
  (syntax-rules (=>)
    ;; Empty args with return type checking
    ((_ () => (returns ...) body ...)
     (lambda ()
       (values-checked (returns ...) (begin body ...))))
    ;; No need to parse as there are no args
    ((_ () body ...)
     (lambda () body ...))
    ;; Regular (positional ... [. rest]) arglist
    ((_ (arg . args) body ...)
     (%lambda-checked lambda-checked (body ...) () () arg . args))
    ;; arg->list lambda, but with return checking
    ((_ arg => (returns ...) body ...)
     (lambda arg
       (values-checked (returns ...) (begin body ...))))
    ;; Case of arg->list lambda, no-op.
    ((_ arg body ...)
     (lambda arg body ...))))

;; %case-lambda-checked is a helper that generates case-lambda clauses
;; based on the checked argument lists. It walks the list of current
;; arguments picking out checked ones. After the list is exhausted, it
;; moves on to the next checked case-lambda clause until there are no
;; more clause.
(define-syntax %case-lambda-checked
  (syntax-rules (=>)
    ;; Terminal case, generate the lambda
    ((_ (clauses-so-far ...)
        ()
        args-so-far (checks-so-far ...) (body ...))
     (case-lambda
       clauses-so-far ...
       (args-so-far
        checks-so-far ...
        body ...)))
    ;; Empty args with returns
    ((_ (clauses-so-far ...)
        ((() => (returns ...) body-to-process ...) clauses-to-process ...)
        args-so-far (checks-so-far ...) (body ...))
     (%case-lambda-checked
      (clauses-so-far ... (args-so-far checks-so-far ... body ...))
      (clauses-to-process ...)
      () () ((values-checked (returns ...) (begin body-to-process ...)))))
    ;; Empty args without returns
    ((_ (clauses-so-far ...)
        ((() body-to-process ...) clauses-to-process ...)
        args-so-far (checks-so-far ...) (body ...))
     (%case-lambda-checked
      (clauses-so-far ... (args-so-far checks-so-far ... body ...))
      (clauses-to-process ...)
      () () (body-to-process ...)))
    ;; Regular args with returns
    ((_ (clauses-so-far ...)
        (((arg . args-to-process) => (returns ...) body-to-process ...) clauses-to-process ...)
        args-so-far (checks-so-far ...) (body ...))
     (%case-lambda-checked
      (clauses-so-far ... (args-so-far checks-so-far ... body ...))
      (clauses-to-process ...)
      () () ((values-checked (returns ...) (begin body-to-process ...))) arg . args-to-process))
    ;; Regular args without returns
    ((_ (clauses-so-far ...)
        (((arg . args-to-process) body-to-process ...) clauses-to-process ...)
        args-so-far (checks-so-far ...) (body ...))
     (%case-lambda-checked
      (clauses-so-far ... (args-so-far checks-so-far ... body ...))
      (clauses-to-process ...)
      () () (body-to-process ...) arg . args-to-process))
    ;; Rest arg with returns
    ((_ (clauses-so-far ...)
        ((arg-to-process => (returns ...) body-to-process ...) clauses-to-process ...)
        args-so-far (checks-so-far ...) (body ...))
     (%case-lambda-checked
      (clauses-so-far ... (args-so-far checks-so-far ... body ...))
      (clauses-to-process ...)
      arg-to-process () ((values-checked (returns ...) (begin body-to-process ...)))))
    ;; Rest arg without returns
    ((_ (clauses-so-far ...)
        ((arg-to-process body-to-process ...) clauses-to-process ...)
        args-so-far (checks-so-far ...) (body ...))
     (%case-lambda-checked
      (clauses-so-far ... (args-so-far checks-so-far ... body ...))
      (clauses-to-process ...)
      arg-to-process () (body-to-process ...)))
    ;; Consume arg with predicate / check
    ((_ (clauses-so-far ...) (clauses-to-process ...)
        (args-so-far ...) (checks-so-far ...) (body ...) (arg pred) . args)
     (%case-lambda-checked
      (clauses-so-far ...) (clauses-to-process ...)
      (args-so-far ... arg)
      (checks-so-far ... (check-arg pred arg 'case-lambda-checked))
      (body ...) . args))
    ;; Consume regular arg
    ((_ (clauses-so-far ...) (clauses-to-process ...)
        (args-so-far ...) (checks-so-far ...) (body ...) arg . args)
     (%case-lambda-checked
      (clauses-so-far ...) (clauses-to-process ...)
      (args-so-far ... arg) (checks-so-far ...) (body ...) . args))
    ;; Consume rest arg
    ((_ (clauses-so-far ...) (clauses-to-process ...)
        (args-so-far ...) (checks-so-far ...) (body ...) . arg)
     (%case-lambda-checked
      (clauses-so-far ...) (clauses-to-process ...)
      (args-so-far ... . arg) (checks-so-far ...) (body ...)))))

;; case-lambda-checked processes the first clause in its body specially,
;; to set up the arguments to %case-lambda-checked. Otherwise it's a
;; wrapper to %case-lambda-checked.
(define-syntax case-lambda-checked
  (syntax-rules (=>)
    ;; Empty args with returns.
    ;; Need to process them separately (and the clauses below.)
    ;; Because they are then passed to %case-lambda-checked processed already.
    ((_ (() => (returns ...) first-body ...) rest-clauses ...)
     (%case-lambda-checked () (rest-clauses ...) () ()
                           ((values-checked (returns ...) (begin first-body ...)))))
    ;; Empty args without returns
    ((_ (() first-body ...) rest-clauses ...)
     (%case-lambda-checked () (rest-clauses ...) () () (first-body ...)))
    ;; Regular arglist with returns
    ((_ ((first-arg . first-args) => (returns ...) first-body ...) rest-clauses ...)
     (%case-lambda-checked () (rest-clauses ...) () ()
                           ((values-checked (returns ...) (begin first-body ...)))
                           first-arg . first-args))
    ;; Regular arglist without returns
    ((_ ((first-arg . first-args) first-body ...) rest-clauses ...)
     (%case-lambda-checked () (rest-clauses ...) () () (first-body ...)
                           first-arg . first-args))
    ;; Rest arglist with returns
    ((_ (args-var => (returns ...) first-body ...) rest-clauses ...)
     (%case-lambda-checked () (rest-clauses ...) args-var ()
                           ((values-checked (returns ...) (begin first-body ...)))))
    ;; Rest arglist without returns
    ((_ (args-var first-body ...) rest-clauses ...)
     (%case-lambda-checked () (rest-clauses ...) args-var () (first-body ...)))))

;; define-checked delegates all the checking to %lambda-checked (not
;; lambda-checked because it’s less instrumentalizable than
;; %lambda-checked)
(define-syntax define-checked
  (syntax-rules ()
    ;; Procedure
    ((_ (name . args) body ...)
     (define name (%lambda-checked name (body ...) () () . args)))
    ;; Variable
    ((_ name pred value)
     (define name (values-checked (pred) value)))))

;; %define-record-type-checked walks the fields of the record type
;; definition, generating accessors and modifiers for them based on
;; their checking predicate.
(define-syntax %define-record-type-checked
  (syntax-rules ()
    ;; Terminal clause: generate the record type and splice wrappers
    ((_ type-name constructor predicate
        (fields ...) (field-wrappers ...))
     (begin
       (define-record-type
           type-name constructor predicate
           fields ...)
       field-wrappers ...))
    ;; Field with both accessor and modifier:
    ;; generate checked accessor and modifier, and recur
    ((_ type-name constructor predicate
        (fields ...) (field-wrappers ...) (field pred accessor modifier)
        fields-to-process ...)
     (%define-record-type-checked
      type-name constructor predicate
      (fields ... (field internal-accessor internal-modifier))
      (field-wrappers
       ...
       (define-checked (accessor (record predicate))
         (internal-accessor record))
       (define-checked (modifier (record predicate) (val pred))
         (internal-modifier record val)))
      fields-to-process ...))
    ;; Field with accessor only: generate checked accessor and recur
    ((_ type-name constructor predicate
        (fields ...) (field-wrappers ...) (field pred accessor)
        fields-to-process ...)
     (%define-record-type-checked
      type-name constructor predicate
      (fields ... (field internal-accessor))
      (field-wrappers
       ...
       (define-checked (accessor (record predicate))
         (internal-accessor record)))
      fields-to-process ...))))

;; %wrap-constructor is necessary to walk through the list of fields and
;; collect the checks. Then, define-checked is generated with these
;; checks in the argument list.
(define-syntax %wrap-constructor
  (syntax-rules ()
    ;; Terminal clause: generate the actual constructor with checks in args.
    ((_ constructor internal-constructor (arg-names ...) (args ...))
     (define-checked (constructor args ...)
       (internal-constructor arg-names ...)))
    ;; Take the name of the field and its predicate and collect it to
    ;; the constructor arglist.
    ;; Then recur to the next field until exhausted.
    ((_ constructor internal-constructor (arg-names ...) (args ...)
        (name pred rest ...) fields-to-process ...)
     (%wrap-constructor constructor internal-constructor
                        (arg-names ... name) (args ... (name pred))
                        fields-to-process ...))))

;; define-record-type-checked is mainly a wrapper around
;; %define-record-type-checked and %wrap-constructor, setting up the
;; data for these.
(define-syntax define-record-type-checked
  (syntax-rules ()
    ((_ type-name (constructor constructor-args ...) predicate field ...)
     (begin
       (%define-record-type-checked
        type-name
        (internal-constructor constructor-args ...)
        predicate
        () () field ...)
       (%wrap-constructor constructor internal-constructor () () field ...)))))

(cond-expand-provide (current-module) '(srfi-253))
