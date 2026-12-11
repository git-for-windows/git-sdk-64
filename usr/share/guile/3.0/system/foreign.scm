;;; Copyright (C) 2010-2011,2013-2014,2024 Free Software Foundation, Inc.
;;;
;;; This library is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU Lesser General Public License as
;;; published by the Free Software Foundation, either version 3 of the
;;; License, or (at your option) any later version.
;;;
;;; This library is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;; Lesser General Public License for more details.
;;;
;;; You should have received a copy of the GNU Lesser General Public
;;; License along with this program.  If not, see
;;; <http://www.gnu.org/licenses/>.


(define-module (system foreign)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (srfi srfi-11)
  #:use-module (system base target)
  #:export (void
            float double
            complex-float complex-double
            short
            unsigned-short
            int unsigned-int long unsigned-long size_t ssize_t ptrdiff_t
            int8 uint8
            uint16 int16
            uint32 int32
            uint64 int64
            intptr_t uintptr_t

            sizeof alignof

            %null-pointer
            null-pointer?
            pointer?
            make-pointer
            pointer->scm
            scm->pointer
            pointer-address

            pointer->bytevector
            bytevector->pointer
            set-pointer-finalizer!

            dereference-pointer
            string->pointer
            pointer->string

            pointer->procedure
            ;; procedure->pointer (see below)

            read-c-struct write-c-struct
            make-c-struct parse-c-struct

            define-wrapped-pointer-type))

(eval-when (expand load eval)
  (load-extension (string-append "libguile-" (effective-version))
                  "scm_init_foreign"))


;;;
;;; Pointers.
;;;

(define (null-pointer? pointer)
  "Return true if POINTER is the null pointer."
  (= (pointer-address pointer) 0))

(if (defined? 'procedure->pointer)
    (export procedure->pointer))


;;;
;;; Structures.
;;;

(define-syntax compile-time-eval
  (lambda (stx)
    "Evaluate the target-dependent expression EXP at compile-time if we are
not cross-compiling; otherwise leave it to be evaluated at run-time."
    (syntax-case stx ()
      ((_ exp)
       (if (equal? (target-type) %host-type)
           #`(quote
              #,(datum->syntax #'here
                               (primitive-eval (syntax->datum #'exp))))
           #'exp)))))

;; Note that in a cross-compiled Guile, the host and the target may have
;; different values of, say, `long'.  However the explicitly-sized types
;; int8, float, etc have the same value on all platforms.  sizeof on
;; these types is also a target-invariant primitive.  alignof is notably
;; *not* target-invariant.

(define-syntax switch/compile-time-keys
  (syntax-rules (else)
    ((_ x (k expr) ... (else alt))
     (let ((t x))
       (cond
        ((eq? t (compile-time-eval k)) expr)
        ...
        (else alt))))))

(define-syntax-parameter struct-endianness
  (lambda (stx)
    #'(quote native)))

(define-syntax-rule (align off alignment)
  (1+ (logior (1- off) (1- alignment))))

(define bytevector-pointer-ref
  (case (sizeof '*)
    ((8) (lambda (bv offset)
           (make-pointer (bytevector-u64-native-ref bv offset))))
    ((4) (lambda (bv offset)
           (make-pointer (bytevector-u32-native-ref bv offset))))
    (else (error "what machine is this?"))))

(define bytevector-pointer-set!
  (case (sizeof '*)
    ((8) (lambda (bv offset ptr)
           (bytevector-u64-native-set! bv offset (pointer-address ptr))))
    ((4) (lambda (bv offset ptr)
           (bytevector-u32-native-set! bv offset (pointer-address ptr))))
    (else (error "what machine is this?"))))

(define-syntax-rule (define-complex-accessors/native (read write) (%read %write size))
  (begin
    (define (read bv offset)
      (make-rectangular
       (%read bv offset)
       (%read bv (+ offset size))))
    (define (write bv offset val)
      (%write bv offset (real-part val))
      (%write bv (+ offset size) (imag-part val)))))

(define-syntax-rule (define-complex-accessors (read write) (%read %write size))
  (begin
    (define (read bv offset endianness)
      (make-rectangular
       (%read bv offset endianness)
       (%read bv (+ offset size) endianness)))
    (define (write bv offset val endianness)
      (%write bv offset (real-part val) endianness)
      (%write bv (+ offset size) (imag-part val) endianness))))

(define-complex-accessors/native
  (bytevector-complex-single-native-ref bytevector-complex-single-native-set!)
  (bytevector-ieee-single-native-ref bytevector-ieee-single-native-set! 4))

(define-complex-accessors/native
  (bytevector-complex-double-native-ref bytevector-complex-double-native-set!)
  (bytevector-ieee-double-native-ref bytevector-ieee-double-native-set! 8))

(define-complex-accessors
  (bytevector-complex-single-ref bytevector-complex-single-set!)
  (bytevector-ieee-single-ref bytevector-ieee-single-set! 4))

(define-complex-accessors
  (bytevector-complex-double-ref bytevector-complex-double-set!)
  (bytevector-ieee-double-ref bytevector-ieee-double-set! 8))

(define-syntax-rule (read-field %bv %offset %type)
  (let ((bv %bv)
        (offset %offset)
        (type %type))
    (define-syntax %read
      (lambda (stx)
        (syntax-case stx ()
          ((_ type native-reader generic-reader)
           #`(let* ((offset (align offset (compile-time-eval (alignof type))))
                    (val (#,(case (struct-endianness)
                              ((native) #'native-reader)
                              (else #'generic-reader))
                          bv offset
                          #,@(case (struct-endianness)
                               ((native) '())
                               (else
                                (case (syntax->datum #'generic-reader)
                                  ((bytevector-s8-ref
                                    bytevector-u8-ref
                                    bytevector-pointer-ref)
                                   '())
                                  (else
                                   (list
                                    (datum->syntax #f `(endianness ,(struct-endianness)))))))))))
               (values val
                       (+ offset (compile-time-eval (sizeof type)))))))))
    (define-syntax dispatch-read
      (lambda (stx)
        (syntax-case stx ()
          ((_ type (%%type native-reader generic-reader) (... ...))
           #`(switch/compile-time-keys
              type
              (%%type (%read %%type native-reader generic-reader))
              (... ...)
              (else
               (let ((offset (align offset (alignof type))))
                 (values (#,(case (struct-endianness)
                              ((big)
                               #'%parse-c-struct/big)
                              ((little)
                               #'%parse-c-struct/little)
                              (else
                               #'%parse-c-struct))
                          bv offset type)
                         (+ offset (sizeof type))))))))))
    (dispatch-read
     type
     (int8 bytevector-s8-ref bytevector-s8-ref)
     (uint8 bytevector-u8-ref bytevector-u8-ref)
     (int16 bytevector-s16-native-ref bytevector-s16-ref)
     (uint16 bytevector-u16-native-ref bytevector-u16-ref)
     (int32 bytevector-s32-native-ref bytevector-s32-ref)
     (uint32 bytevector-u32-native-ref bytevector-u32-ref)
     (int64 bytevector-s64-native-ref bytevector-s64-ref)
     (uint64 bytevector-u64-native-ref bytevector-u64-ref)
     (float bytevector-ieee-single-native-ref bytevector-ieee-single-ref)
     (double bytevector-ieee-double-native-ref bytevector-ieee-double-ref)
     (complex-float bytevector-complex-single-native-ref bytevector-complex-single-ref)
     (complex-double bytevector-complex-double-native-ref bytevector-complex-double-ref)
     ('* bytevector-pointer-ref bytevector-pointer-ref))))

(define-syntax read-c-struct
  (syntax-rules ()
    ((_ %bv %offset ((field type) ...) k)
     (let ((bv %bv)
           (offset %offset)
           (size (compile-time-eval (sizeof (list type ...)))))
       (when (< (- (bytevector-length bv) offset) size)
         (error "source bytevector too small"))
       (let*-values (((field offset)
                      (read-field bv offset (compile-time-eval type)))
                     ...)
         (k field ...))))
    ((_ %bv %offset fields k e)
     (let ((requested-endianness e))
       (cond
        ((equal? requested-endianness (native-endianness))
         (read-c-struct %bv %offset fields k))
        ((equal? requested-endianness (endianness little))
         (syntax-parameterize ((struct-endianness
                                (syntax-rules ()
                                  ((_) (endianness little)))))
           (read-c-struct %bv %offset fields k)))
        ((equal? requested-endianness (endianness big))
         (syntax-parameterize ((struct-endianness
                                (syntax-rules ()
                                  ((_) (endianness big)))))
           (read-c-struct %bv %offset fields k)))
        (else
         (error "bad endianness ~a" requested-endianness)))))))

(define-syntax-rule (write-field %bv %offset %type %value)
  (let ((bv %bv)
        (offset %offset)
        (type %type)
        (value %value))
    (define-syntax %write
      (lambda (stx)
        (syntax-case stx ()
          ((_ type native-writer generic-writer)
           #`(let ((offset (align offset (compile-time-eval (alignof type)))))
               (#,(case (struct-endianness)
                    ((native) #'native-writer)
                    (else #'generic-writer))
                bv offset value
                #,@(case (struct-endianness)
                     ((native) '())
                     (else
                      (case (syntax->datum #'generic-writer)
                        ((bytevector-s8-set!
                          bytevector-u8-set!
                          bytevector-pointer-set!)
                         '())
                        (else
                         (list
                          (datum->syntax #f `(endianness ,(struct-endianness)))))))))
               (+ offset (compile-time-eval (sizeof type))))))))
    (define-syntax dispatch-write
      (lambda (stx)
        (syntax-case stx ()
          ((_ type (%%type native-writer generic-writer) (... ...))
           #`(switch/compile-time-keys
              type
              (%%type (%write %%type native-writer generic-writer))
              (... ...)
              (else
               (let ((offset (align offset (alignof type))))
                 (#,(case (struct-endianness)
                      ((big) #'%make-c-struct/big)
                      ((little) #'%make-c-struct/little)
                      (else #'%make-c-struct))
                  bv offset type value)
                 (+ offset (sizeof type)))))))))
    (dispatch-write
     type
     (int8 bytevector-s8-set! bytevector-s8-set!)
     (uint8 bytevector-u8-set! bytevector-u8-set!)
     (int16 bytevector-s16-native-set! bytevector-s16-set!)
     (uint16 bytevector-u16-native-set! bytevector-u16-set!)
     (int32 bytevector-s32-native-set! bytevector-s32-set!)
     (uint32 bytevector-u32-native-set! bytevector-u32-set!)
     (int64 bytevector-s64-native-set! bytevector-s64-set!)
     (uint64 bytevector-u64-native-set! bytevector-u64-set!)
     (float bytevector-ieee-single-native-set! bytevector-ieee-single-set!)
     (double bytevector-ieee-double-native-set! bytevector-ieee-double-set!)
     (complex-float bytevector-complex-single-native-set! bytevector-complex-single-set!)
     (complex-double bytevector-complex-double-native-set! bytevector-complex-double-set!)
     ('* bytevector-pointer-set! bytevector-pointer-set!))))

(define-syntax write-c-struct
  (syntax-rules ()
    ((_ %bv %offset ((field type) ...))
     (let ((bv %bv)
           (offset %offset)
           (size (compile-time-eval (sizeof (list type ...)))))
       (when (< (- (bytevector-length bv) offset) size)
         (error "destination bytevector too small"))
       (let* ((offset (write-field bv offset (compile-time-eval type) field))
              ...)
         (values))))
    ((_ %bv %offset fields e)
     (let ((requested-endianness e))
       (cond
        ((equal? requested-endianness (native-endianness))
         (write-c-struct %bv %offset fields))
        ((equal? requested-endianness (endianness little))
         (syntax-parameterize ((struct-endianness
                                (syntax-rules ()
                                  ((_) (endianness little)))))
           (write-c-struct %bv %offset fields)))
        ((equal? requested-endianness (endianness big))
         (syntax-parameterize ((struct-endianness
                                (syntax-rules ()
                                  ((_) (endianness big)))))
           (write-c-struct %bv %offset fields)))
        (else
         (error "bad endianness ~a" requested-endianness)))))))

;; Same as write-c-struct, but with run-time dispatch.
(let-syntax ((make-c-struct-template
              (syntax-rules ()
                ((_ types vals impl)
                 (let ((bv (make-bytevector (sizeof types) 0)))
                   (impl bv 0 types vals)
                   (bytevector->pointer bv)))))
             (make-c-struct-body
              (syntax-rules ()
                ((_ bv offset types vals)
                 (let lp ((offset offset) (types types) (vals vals))
                   (match types
                     (() (match vals
                           (() #t)
                           (_ (error "too many values" vals))))
                     ((type . types)
                      (match vals
                        ((val . vals)
                         (lp (write-field bv offset type val) types vals))
                        (() (error "too few values" vals))))))))))

  (define (%make-c-struct bv offset types vals)
    (make-c-struct-body bv offset types vals))

  (define (%make-c-struct/big bv offset types vals)
    (syntax-parameterize ((struct-endianness
                           (syntax-rules ()
                             ((_) (endianness big)))))
      (make-c-struct-body bv offset types vals)))

  (define (%make-c-struct/little bv offset types vals)
    (syntax-parameterize ((struct-endianness
                           (syntax-rules ()
                             ((_) (endianness little)))))
      (make-c-struct-body bv offset types vals)))

  (define make-c-struct
    (case-lambda
      ((types vals)
       (make-c-struct-template types vals %make-c-struct))
      ((types vals e)
       (let ((e e))
         (cond
          ((equal? e (native-endianness))
           (make-c-struct-template types vals %make-c-struct))
          ((equal? e (endianness little))
           (make-c-struct-template types vals %make-c-struct/little))
          ((equal? e (endianness big))
           (make-c-struct-template types vals %make-c-struct/big))
          (else
           (error "bad endianness ~a" e))))))))

;; Same as read-c-struct, but with run-time dispatch.
(let-syntax ((parse-c-struct-template
              (syntax-rules ()
                ((_ foreign types impl)
                 (impl (pointer->bytevector
                        foreign (sizeof types))
                       0 types))))
             (parse-c-struct-body
              (syntax-rules ()
                ((_ bv offset types)
                 (let lp ((offset offset) (types types))
                   (match types
                     (() '())
                     ((type . types)
                      (call-with-values (lambda () (read-field bv offset type))
                        (lambda (val offset)
                          (cons val (lp offset types)))))))))))

  (define (%parse-c-struct bv offset types)
    (parse-c-struct-body bv offset types))

  (define (%parse-c-struct/big bv offset types)
    (syntax-parameterize ((struct-endianness
                           (syntax-rules ()
                             ((_) (endianness big)))))
      (parse-c-struct-body bv offset types)))

  (define (%parse-c-struct/little bv offset types)
    (syntax-parameterize ((struct-endianness
                           (syntax-rules ()
                             ((_) (endianness little)))))
      (parse-c-struct-body bv offset types)))

  (define parse-c-struct
    (case-lambda
      ((foreign types)
       (parse-c-struct-template foreign types %parse-c-struct))
      ((foreign types e)
       (let ((e e))
         (cond
          ((equal? e (native-endianness))
           (parse-c-struct-template foreign types %parse-c-struct))
          ((equal? e (endianness little))
           (parse-c-struct-template foreign types %parse-c-struct/little))
          ((equal? e (endianness big))
           (parse-c-struct-template foreign types %parse-c-struct/big))
          (else
           (error "bad endianness ~a" e))))))))



;;;
;;; Wrapped pointer types.
;;;

(define-syntax define-wrapped-pointer-type
  (lambda (stx)
    "Define helper procedures to wrap pointer objects into Scheme
objects with a disjoint type.  Specifically, this macro defines PRED, a
predicate for the new Scheme type, WRAP, a procedure that takes a
pointer object and returns an object that satisfies PRED, and UNWRAP
which does the reverse.  PRINT must name a user-defined object printer."
    (syntax-case stx ()
      ((_ type-name pred wrap unwrap print)
       (with-syntax ((%wrap (datum->syntax #'wrap (gensym "wrap"))))
         #'(begin
             (define-record-type type-name
               (%wrap pointer)
               pred
               (pointer unwrap))
             (define wrap
               ;; Use a weak hash table to preserve pointer identity, i.e.,
               ;; PTR1 == PTR2 <-> (eq? (wrap PTR1) (wrap PTR2)).
               (let ((ptr->obj (make-weak-value-hash-table 3000)))
                 (lambda (ptr)
                   (or (hash-ref ptr->obj ptr)
                       (let ((o (%wrap ptr)))
                         (hash-set! ptr->obj ptr o)
                         o)))))
             (set-record-type-printer! type-name print)))))))
