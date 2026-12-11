;;; SPDX-License-Identifier: LGPL-3.0-or-later
;;;
;;; Copyright (c) 2026 Olivier Dion <olivier.dion@polymtl.ca>
;;;
;;; Commentary:
;;;
;;; ASCII escape sequences for 4-bit colors and OSC hyperlinks.
;;;
;;; Note that when we speak of colors, this include also hyperlinks.
;;;
;;; The API is compose of 2 functions, 1 syntax and 1 parameter.
;;;
;;; The parameter `current-color-policy' dictated when colorization
;;; happens:
;;;
;;;   - auto (default) :: Do the colorization if all the following criteria
;;;   are met :
;;;
;;;     1. The NO_COLOR environment not set or is the empty string
;;;     2. The TERM environment is set and is not TERM=dumb
;;;     3. The target port is a TTY
;;;
;;;   - always :: Always do the colorization
;;;
;;;   - never :: Never do the colorization
;;;
;;; To use colors, users must create a colorizer/hyperlinker.  Both of
;;; these functions accepts a single parameter, a port, and return a
;;; prettifier.
;;;
;;; For the prettifiers returned by `make-colorizer', it is called with
;;; a string and a color to apply on that string.  Depending on the port
;;; and the `current-color-policy', at the moment of the prettifier
;;; creation, the color is either apply and a new string is returns or
;;; the original string is returned if no colors were applied.
;;;
;;; For the prettifiers returned by `make-hyperlinker', it is called
;;; with 3 arguments.  The visible name, the scheme and the URI.  When
;;; applied, the prettifier is applied, then a new string is returned
;;; with the OSC 8 escape sequences surrounding the name, containing the
;;; scheme and the URI.  Otherwise, the original name is returned.
;;;
;;; To select a color to pass to a colorizer, user can define colors
;;; using the `color' syntax.  It takes a list of name of color to apply.
;;;
;;; Example:
;;;
;;;  (define colorize-error (make-colorizer (current-error-port)))
;;;  (display (colorize-error (current-error-port) (color red-fg bold))
;;;  (newline (current-error-port)
;;;
;;; Code:

(define-module (ice-9 colors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (system syntax)
  #:export (color
            current-color-policy
            make-colorizer
            make-hyperlinker))

(define dumb-terminal?
  (match (getenv "TERM")
    ((or "dumb" #f) #t)
    (_ #f)))

(define NO_COLOR
  (and=> (getenv "NO_COLOR")
         (negate string-null?)))

(define (ensure-color-policy value)
  (case value
    ((always auto never) value)
    (else
     (raise-exception
      (make-exception
       (make-programming-error)
       (make-exception-with-origin ensure-color-policy)
       (make-exception-with-irritants
        `(#:policy ,value
          #:valid-values (always auto never)))
       (make-exception-with-message
        "POLICY is an invalid color policy.  Valid values are VALID-VALUES."))))))

(define current-color-policy
  (make-parameter 'auto ensure-color-policy))

(define +ansi-colors+
  '((reset            . "0")
    (bold             . "1")
    (dark             . "2")
    (italic           . "3")
    (underline        . "4")
    (slow-blink       . "5")
    (fast-blink       . "6")
    (reverse          . "7")
    (conceal          . "8")
    (crossed-out      . "9")
    (primary         . "10")
    (alternate-1     . "11")
    (alternate-2     . "12")
    (alternate-3     . "13")
    (alternate-4     . "14")
    (alternate-5     . "15")
    (alternate-6     . "16")
    (alternate-7     . "17")
    (alternate-8     . "18")
    (alternate-9     . "19")
    (fraktur         . "20")
    (bold-off        . "21")
    (normal          . "22")
    (italic-off      . "23")
    (underline-off   . "24")
    (blink-off       . "25")
    ;; no 26
    (inverse-off     . "27")
    (conceal-off     . "28")
    (crossed-out-off . "29")
    (black-fg        . "30")
    (red-fg          . "31")
    (green-fg        . "32")
    (yellow-fg       . "33")
    (blue-fg         . "34")
    (magenta-fg      . "35")
    (cyan-fg         . "36")
    (white-fg        . "37")
    (set-fg          . "38")
    (default-fg      . "39")
    (black-bg        . "40")
    (red-bg          . "41")
    (green-bg        . "42")
    (yellow-bg       . "43")
    (blue-bg         . "44")
    (magenta-bg      . "45")
    (cyan-bg         . "46")
    (white-bg        . "47")
    (set-bg          . "48")
    (default-bg      . "49")))

(define (color->code color)
  (assq-ref +ansi-colors+ color))

(define-syntax color
  (lambda (stx)

    (define (%color names)

      (define (color->code-or-raise name)
        (or (color->code name)
            (raise-exception
             (make-exception
              (make-programming-error)
              (make-exception-with-origin (syntax-sourcev stx))
              (make-exception-with-irritants
               `(#:expression ,(syntax->datum stx)
                 #:color ,name))
              (make-exception-with-message
               "COLOR in EXPRESSION is not a valid color.")))))

      (define codes
        (map color->code-or-raise names))

      (string-append (string #\esc #\[)
                     (string-join codes ";" 'infix)
                     "m"))

    (syntax-case stx ()
      ((_ names ...)
       (with-syntax ((str (%color (map syntax->datum #'(names ...)))))
         #'str)))))

(define (make-prettifier port prettifier pass-through)
  (case (current-color-policy)
    ((auto)
     (or
      (and
       (not NO_COLOR)
       (not dumb-terminal?)
       (isatty? port)
       prettifier)
      pass-through))
    ((always)
     prettifier)
    (else
     pass-through)))


(define (make-colorizer port)

  (define (colorize str with-color)
    (string-append with-color str (color reset)))

  (define (dont-colorize str with-color)
    str)

  (make-prettifier port colorize dont-colorize))

(define (make-hyperlinker port)

  ;; The format for hyperlink is:
  ;;
  ;;   OSC 8 ; params ... ; URI ST cells ... OSC 8 ; ; ST
  ;;
  ;; OSC = ESC ] = \x1b]
  ;; params is null, we don't support them
  ;; ST is ESC \ = \x1b\\
  ;;
  ;; but we will use BEL (\a) instead of ST because it is more widely
  ;; supported.
  (define (hyperlinkize name scheme uri)
    (string-append "\x1b]8;;" scheme "://" uri "\a" name "\x1b]8;;\a"))

  (define (dont-hyperlinkize name scheme uri)
    name)

  (make-prettifier port hyperlinkize dont-hyperlinkize))
