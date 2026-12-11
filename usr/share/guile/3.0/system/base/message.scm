;;; User interface messages

;;; Copyright (C) 2009-2012,2016,2018,2020-2021,2023 Free Software Foundation, Inc.
;;; Copyright (c) 2026 Olivier Dion <olivier.dion@polymtl.ca>

;;; This library is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU Lesser General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; This library is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Lesser
;;; General Public License for more details.
;;;
;;; You should have received a copy of the GNU Lesser General Public License
;;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;;
;;; This module provide a simple interface to send messages to the user.
;;; TODO: Internationalize messages.
;;;
;;; Note:
;;;
;;; If you want to see the rendering of all warning types, compile the
;;; example in test-suite/tests/analyze-example.scm with:
;;;
;;;  guild compile -W9 -Winvalid-warning -o file.go file.scm
;;;
;;; Code:

(define-module (system base message)
  #:autoload (ice-9 format) (format)
  #:autoload (ice-9 textual-ports) (get-line
                                    get-string-n)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 colors)
  #:use-module (ice-9 match)
  #:use-module (system syntax)
  #:export (*current-warning-port*
            *current-warning-prefix*
            current-diagnostic-flags
            current-warning-context
            default-diagnostic-flags
            promote-current-warning-to-error?
            warning

            warning-type? warning-type-name warning-type-description
            warning-type-printer lookup-warning-type

            %warning-types))



;;;
;;; Colors
;;;
(define %error-color (color red-fg bold))
(define %warning-color (color magenta-fg bold))
(define %note-color (color cyan-fg bold))


;;;
;;; Source location
;;;

(define (location-string loc)
  (define (format-loc file line column)
    (format #f "~a:~a:~a"
            (or file "<stdin>")
            (1+ line)
            (1+ column)))
  (match loc
    (#(file line column)
     (format-loc file line column))
    ((? pair? loc)
     (format-loc (assoc-ref loc 'filename)
                 (assoc-ref loc 'line)
                 (assoc-ref loc 'column)))
    (_ "<unknown-location>")))


;;;
;;; Warnings
;;;

;; This name existed before %current-warning-port was introduced, but
;; otherwise it is a deprecated binding.
(define *current-warning-port*
  ;; Can't play the identifier-syntax deprecation game in Guile 2.0, as
  ;; other modules might depend on this being a normal binding and not a
  ;; syntax binding.
  (parameter-fluid current-warning-port))

(define *current-warning-prefix*
  ;; Prefix string when emitting a warning.
  (make-fluid ";;; "))

(define default-diagnostic-flags
  (make-parameter '(colors hyperlink note pretty-source)))

;;; Control how diagnostic messages are printed.
(define current-diagnostic-flags
  (make-parameter (default-diagnostic-flags)))

(define (diagnostic-flag? flag)
  (let ((flags (current-diagnostic-flags)))
    (and (list? flags) (memq flag flags) #t)))

(define (make-colorizer* . args)
  (or
   (and (diagnostic-flag? 'colors)
        (apply make-colorizer args))
   (lambda (str . rest) str)))

(define (make-hyperlinker* . args)
  (or
   (and (diagnostic-flag? 'hyperlink)
        (apply make-hyperlinker args))
   (lambda (name . rest) name)))

(define-record-type <warning-type>
  (make-warning-type name description printer)
  warning-type?
  (name         warning-type-name)
  (description  warning-type-description)
  (printer      warning-type-printer))

;;; Move PORT by LINUM count.
(define (move-port-at-linum port linum)
  (let loop ((linum linum))
    (if (zero? linum)
        #t
        (let ((line (get-line port)))
          (if (eof-object? line)
              #f
              (loop (1- linum)))))))

;;; Move PORT bY COLUMN count.
(define (move-port-at-column port column)
  (let loop ()
    (unless (>= (port-column port) column)
      (read-char port)
      (loop))))

;;; Read the Scheme expression in FILENAME at LINUM:COLUMN.  If
;;; successfull, call K in tail-position with the line that contains the
;;; expression and the expression.  Otherwise, return #f.
(define (read-expr=> filename linum column k)
  (call-with-input-file (or (%search-load-path filename) filename)
    (lambda (port)
      (if (move-port-at-linum port linum)
          (let* ((pos (ftell port))
                 (linum* (port-line port))
                 (column* (port-column port))
                 (line (get-line port)))
            (seek port pos SEEK_SET)
            (set-port-line! port linum*)
            (set-port-column! port column*)
            (if (move-port-at-column port column)
                (k line (read-syntax port))
                #f))
          #f))))

;;; Nice pretty printer with colorization and hyperlink for filename
;;; location.
(define (pretty-location location colorize hyperlinkize)
  (match location
    (#((? string? filename) (? number? linum) (? number? column))
     (let ((path (or (%search-load-path filename) filename)))
       (hyperlinkize (colorize (location-string location) (color bold)) "file"
                     (format #f "~a~a~@[#L~d~]~@[:~d~]"
                             (gethostname)
                             path
                             (1+ linum)
                             (and linum (1+ column))))))
    (_ #f)))

;;; The source printer will try to find the expression EXPR in LINE and
;;; split LINE in 3 parts.  The middle part is underline with
;;; HINT-COLOR.
(define* (source-printer port colorize linum column line expr
                         #:key (hint-color (color bold)))

  (define before-position
    (let loop ((k 0)
               (n 0))
      (if (= n column)
          k
          (loop (1+ k)
                (case (string-ref line k)
                  ((#\tab)
                   (- (+ 8 n)
                      (modulo n 8)))
                  (else
                   (1+ n)))))))

  (define (split-expr)
    (with-exception-handler
        (lambda (exn)
          expr)
      (lambda ()
        (let ((before (substring/shared line 0 before-position)))
          (let ((at (object->string (syntax->datum expr))))
            (values before
                    at
                    (substring/shared line (+ before-position (string-length at)))))))
      #:unwind? #t))

  (define (blank-it string)
    (let loop ((in (string->list string))
               (out '()))
      (match in
        (() (reverse-list->string out))
        ((head . tail)
         (loop tail
               (cons
                (case head
                  ((#\tab)
                   head)
                  (else
                   #\space))
                out))))))

  (define (print-line before at after)
    (format port "~5d |~a~a~a\n" (1+ linum) before (colorize at hint-color) after)
    (display "      |" port)
    (display (blank-it before) port)
    (display (colorize (string-append "^" (make-string (1- (string-length at)) #\~))
                       hint-color)
             port)
    (newline port))

  (call-with-values
      split-expr
    print-line))

(define (source-printer/error . args)
  (apply source-printer (append args (list #:hint-color %error-color))))

(define (source-printer/warning . args)
  (apply source-printer (append args (list #:hint-color %warning-color))))

(define (source-printer/note . args)
  (apply source-printer (append args (list #:hint-color %note-color))))

;;; This is a best effort to print the source-line of a warning or note.
;;; It might fail but we don't want any exception to clobber the actual
;;; message.
(define (try-emit-source-line port colorize location source-printer)
  (when (diagnostic-flag? 'pretty-source)
    (false-if-exception
     (match location
       (#(filename linum column)
        (read-expr=>
         filename linum column
         (lambda (line expr)
           (source-printer port colorize linum column line expr))))
       (_ #f)))))

(define (bolderize colorize args)
  (define (->string x)
    (if (string? x)
        x
        (object->string x)))
  (map (lambda (arg)
         (colorize (->string arg) (color bold)))
       args))

(define promote-current-warning-to-error?
  (make-parameter #f))

(define* (warn port fmt
               #:key
               (args '())
               switch
               location
               (source-print? #t)
               (promote-to-error? (promote-current-warning-to-error?)))
  (let ((colorize (make-colorizer* port))
        (hyperlinkize (make-hyperlinker* port))
        (warning-color (if promote-to-error? %error-color %warning-color)))
    (format port "~@[~a~]~@[~a: ~]~a: ~? ~@[[~a]~]\n"
            (fluid-ref *current-warning-prefix*)
            (and location (pretty-location location colorize hyperlinkize))
            (colorize (if promote-to-error? "error" "warning") warning-color)
            fmt
            (bolderize colorize args)
            (and switch (colorize switch warning-color)))
    (when (and source-print? location)
      (try-emit-source-line port colorize location
                            (if promote-to-error?
                                source-printer/error
                                source-printer/warning)))))

(define* (note port fmt
               #:key
               (args '())
               location
               (print-source? #t))
  (when (diagnostic-flag? 'note)
    (let ((colorize (make-colorizer* port))
           (hyperlinkize (make-hyperlinker* port)))
       (format port "~@[~a: ~]~a: ~?\n"
               (and location (pretty-location location colorize hyperlinkize))
               (colorize "note" (color cyan-fg bold))
               fmt
               (bolderize colorize args))
       (when (and print-source? location)
         (try-emit-source-line port colorize location source-printer/note)))))

;;; Try to read an expression at LOCATION and call PROC with the line
;;; containing with the expression and the expression.  Otherwise,
;;; return LOCATION.
(define (find-location location proc)
  (or
   (match location
     (#((? string? filename) (? number? linum) (? number? column))
      (read-expr=>
       filename linum column
       proc))
     (_ #f))
   location))

;;; Find the `#:use-module USE-NAME' syntax source of the
;;; `define-module' form at LOCATION.
(define (find-use-module-location use-name location)
  (find-location
   location
   (lambda (line expr)
     (syntax-case expr (define-module)
       ((define-module name specs ...)
        (let loop ((specs #'(specs ...)))
          (unless (null? specs)
            (syntax-case specs ()
              ((#:use-module name . tail)
               (let ((name* (syntax->datum #'name)))
                 (if (equal? name* use-name)
                     (syntax-sourcev #'name)
                     (loop #'tail))))
              ((head . tail)
               (loop #'tail))
              (_ #f)))))))))

;;; Find an expression of the form (define NAME ...) or its other
;;; variant at LOCATION.  Return the syntax-source of NAME if it is
;;; equal to TOP-NAME.
(define (find-toplevel-location top-name location)
  (find-location
   location
   (lambda (line expr)

     (define (check-name name)
       (and (equal? (syntax->datum name) top-name)
            (syntax-sourcev name)))

     (syntax-case expr (define define*)
       ((define (name . rest) . body)
        (check-name #'name))
       ((define* (name . rest) . body)
        (check-name #'name))
       ((define name . rest)
        (check-name #'name))
       ((define* name . rest)
        (check-name #'name))
       (_ #f)))))

(define %warning-types
  ;; List of known warning types.
  (map (lambda (args)
         (apply  make-warning-type args))
       `((unsupported-warning ;; a "meta warning"
          "warn about unknown warning types"
          ,(lambda (port unused name)
             (warn port
                   "unknown warning type `~a'"
                   #:args (list name))))

         ;; FIXME: Unfortunatelly, the tree-il objects does not keep the
         ;; syntax location of names for <let> and so on.  We could
         ;; estimate the location by parsing the expression, but we
         ;; might report false information in some context where
         ;; duplicated identifiers are defined.
         (unused-variable
          "report unused variables"
          ,(lambda (port location name)
             (warn port "unused variable `~a'"
                   #:args (list name)
                   #:switch "unused-variable"
                   #:location location
                   #:source-print? #f)))

         (unused-toplevel
          "report unused local top-level variables"
          ,(lambda (port location name)
             (warn port "possibly unused local top-level variable `~a'"
                   #:args (list name)
                   #:switch "unused-toplevel"
                   #:location (find-toplevel-location name location))))

         (unused-module
          "report unused modules"
          ,(lambda (port location name definitely-unused?)
             (warn port
                   (if definitely-unused?
                       "unused module `~a'"
                       "possibly unused module `~a'")
                   #:args (list name)
                   #:switch "unused-module"
                   #:location (find-use-module-location name location))))

         (shadowed-toplevel
          "report shadowed top-level variables"
          ,(lambda (port location name previous-location)
             (warn port
                   "definition of `~a' shadows previous definition"
                   #:args (list name)
                   #:switch "shadowed-toplevel"
                   #:location (find-toplevel-location name location))
             (note port
                   "shadowed definition is here"
                   #:location
                   (find-toplevel-location name previous-location))))

         (unbound-variable
          "report possibly unbound variables"
          ,(lambda (port location name)
             (warn port
                   "possibly unbound variable `~a'"
                   #:args (list name)
                   #:switch "unbound-variable"
                   #:location location)))

         ;; FIXME: How do we trigger this?
         (macro-use-before-definition
          "report possibly mis-use of macros before they are defined"
          ,(lambda (port location name)
             (warn port
                   "macro `~a' used before definition"
                   #:args (list name)
                   #:switch "macro-use-before-definition"
                   #:location location
                   #:source-print? #f)))

         (use-before-definition
          "report uses of top-levels before they are defined"
          ,(lambda* (port location name #:optional definition-location)
             (warn port
                   "`~a` used before definition"
                   #:args (list name)
                   #:switch "use-before-definition"
                   #:location location)
             (when definition-location
               (note port
                     "definition is here"
                     #:location
                     (find-toplevel-location name definition-location)))))

         (non-idempotent-definition
          "report names that can refer to imports on first load, but module definitions on second load"
          ,(lambda* (port location name #:optional imported-from)
             (warn port
                   "non-idempotent binding for `~a'. When first loaded,
value for `~a` comes from imported binding, but later module-local definition
overrides it; any module reload would capture module-local binding rather than
import."
                   #:args (list name name)
                   #:switch "non-idempotent-definition"
                   #:location
                   (find-toplevel-location name location))
             (when (module? imported-from)
               (note port
                     "binding `~a' was imported from `~a'"
                     #:args (list name (module-name imported-from))
                     #:print-source? #f))))

         (arity-mismatch
          "report procedure arity mismatches (wrong number of arguments)"
          ,(lambda* (port location name certain? #:optional def-location)
             (warn port
                   (if certain?
                       "wrong number of arguments to `~a'"
                       "possibly wrong number of arguments to `~a'")
                   #:args (list name)
                   #:switch "arity-mismatch"
                   #:location location)
             (when def-location
               (note port "procedure `~a' is defined here"
                     #:args (list name)
                     #:location
                     (find-toplevel-location name def-location)))))

         (duplicate-case-datum
          "report a duplicate datum in a case expression"
          ,(lambda (port location datum clause case-expr)
             (warn port
                   "duplicate datum `~a' in clause `~a' of case expression `~a'"
                   #:args (list datum clause case-expr)
                   #:switch "duplicate-case-datum"
                   #:location location)))

         (bad-case-datum
          "report a case datum that cannot be meaningfully compared using `eqv?'"
          ,(lambda (port location datum clause case-expr)
             (warn port
                   "datum `~a' cannot be meaningfully compared using `eqv?' in clause `~a' of case expression `~a'"
                   #:args (list datum clause case-expr)
                   #:switch "duplicate-case-datum"
                   #:location location)))

         (format
          "report wrong number of arguments to `format'"
          ,(lambda (port location . rest)
             (define (escape-newlines str)
               (list->string
                (string-fold-right (lambda (c r)
                                     (if (eq? c #\newline)
                                         (append '(#\\ #\n) r)
                                         (cons c r)))
                                   '()
                                   str)))

             (define (range min max)
               (cond ((eq? min 'any)
                      (if (eq? max 'any)
                          "any number" ;; can't happen
                          (format #f "up to ~a" max)))
                     ((eq? max 'any)
                      (format #f "at least ~a" min))
                     ((= min max) (number->string min))
                     (else
                      (format #f "~a to ~a" min max))))

             ;; Don't ask me why, but using the literal list in
             ;; syntax-case with `format' does not seem to work.
             (define (format-identifier? id)
               (and (identifier? id)
                    (eq? (syntax->datum id) 'format)))

             (define (find-format-location/port location)
               (find-location
                location
                (lambda (line expr)
                  (syntax-case expr ()
                    ((id port fmt args ...)
                     (format-identifier? #'id)
                     (syntax-sourcev #'port))
                    (_ #f)))))

             (define (find-format-location/fmt location)
               (find-location
                location
                (lambda (line expr)
                  (syntax-case expr ()
                    ((id port fmt args ...)
                     (format-identifier? #'id)
                     (syntax-sourcev #'fmt))
                    (_ #f)))))

             (match rest
               (('simple-format fmt opt)
                (warn port
                      "unsupported format option `~~~a` in `~a'"
                      #:args (list (format #f "~a" opt) (escape-newlines fmt))
                      #:switch "format"
                      #:location location)
                (note port
                      "try to import `~a'"
                      #:args '((ice-9 format))))
               (('wrong-format-arg-count fmt min max actual)
                (warn port
                      "`~a': wrong number of `format' arguments: expected ~a, got ~a"
                      #:args (list (escape-newlines fmt) (range min max) actual)
                      #:switch "format"
                      #:location location))
               (('syntax-error 'unterminated-iteration fmt)
                (warn port
                      "`~a': unterminated iteration"
                      #:args (list (escape-newlines fmt))
                      #:switch "format"
                      #:location location))
               (('syntax-error 'unterminated-conditional fmt)
                (warn port
                      "`~a': unterminated conditional"
                      #:args (list (escape-newlines fmt))
                      #:switch "format"
                      #:location location))
               (('syntax-error 'unexpected-semicolon fmt)
                (warn port
                      "`~a': unexpected `~a'"
                      #:args (list (escape-newlines fmt) "~;")
                      #:switch "format"
                      #:location location)
                (note port
                      "`~a' is only valid within a conditional format"
                      #:args (list "~;")))
               (('syntax-error 'unexpected-conditional-termination fmt)
                (warn port
                      "`~a': unexpected `~a'"
                      #:args (list (escape-newlines fmt) "~]")
                      #:switch "format"
                      #:location location))
               (('wrong-port wrong-port)
                (warn port
                      "`~a': wrong port argument"
                      #:args (list wrong-port)
                      #:switch "format"
                      #:location (find-format-location/port location)))
               (('wrong-format-string fmt)
                (warn port
                      "`~a': wrong format string"
                      #:args (list fmt)
                      #:switch "format"
                      #:location (find-format-location/fmt location)))
               (('non-literal-format-string)
                (warn port
                      "non-literal format string"
                      #:switch "format"
                      #:location (find-format-location/fmt location)))
               (('wrong-num-args count)
                (warn port
                      "wrong number of arguments (~a) to `~a'"
                      #:args (list count 'format)
                      #:switch "format"
                      #:location location)
                (note port
                      "The signature of `~a' is: (~a ~a ~a ~a)"
                      #:args '(format format port fmt args...)))
               (else
                (warn port
                      "`~a' warning"
                      #:args '(format)
                      #:switch "format"
                      #:location location
                      #:source-print? #f))))))))


(define (lookup-warning-type name)
  "Return the warning type NAME or `#f' if not found."
  (find (lambda (wt)
          (eq? name (warning-type-name wt)))
        %warning-types))

(define (canonicalize-location location)
  (cond
   ((list? location)
    (let ((filename (assq-ref location 'filename))
          (linum (assq-ref location 'line))
          (column (assq-ref location 'column)))
      (and filename linum column
           (vector filename linum column))))
   ((vector? location)
    location)
   (else
    #f)))

(define current-warning-context
  (make-parameter #f))

(define (warning type location . args)
  "Emit a warning of type TYPE for source location LOCATION (a source
property alist) using the data in ARGS."

  (define (%warning type location . args)
    (let ((wt (lookup-warning-type type))
          (port (current-warning-port)))

      (if (warning-type? wt)
          (apply (warning-type-printer wt)
                 port (canonicalize-location location)
                 args)
          (warning 'unsupported-warning #f type))))

  (let ((context (current-warning-context)))
    (if context
        (apply context %warning type location args)
        (apply %warning type location args))))
