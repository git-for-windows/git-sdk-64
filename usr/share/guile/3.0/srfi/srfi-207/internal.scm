;;;; SRFI 207 internal-only shared exports
;;;;
;;;; Copyright (C) 2026 Free Software Foundation, Inc.
;;;;
;;;; This library is free software: you can redistribute it and/or
;;;; modify it under the terms of the GNU Lesser General Public License
;;;; as published by the Free Software Foundation, either version 3 of
;;;; the License, or (at your option) any later version.
;;;;
;;;; This library is distributed in the hope that it will be useful, but
;;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;;; Lesser General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU Lesser General Public
;;;; License along with this program.  If not, see
;;;; <http://www.gnu.org/licenses/>.

;;; Commentary:
;;;
;;; Exports for internal use only, shared by read.scm, (ice-9
;;; exceptions), and srfi-207.  Subject to change in any release.
;;;
;;; Code:

(define-module (srfi srfi-207 internal)
  #:use-module ((ice-9 exceptions) #:select (&irritants &message))
  #:export (&irritants &message bytestring-error? bytestring-error))

(define &message
  (make-exception-type '&message &exception '(message)))

(define &irritants
  (make-exception-type '&irritants &exception '(irritants)))

(define &bytestring-error
  (make-exception-type '&bytestring-error &error '()))

(define bytestring-error? (exception-predicate &bytestring-error))

(define (bytestring-error message . irritants)
  (raise-exception
   (make-exception ((record-constructor &bytestring-error))
                   ((record-constructor &message) message)
                   ((record-constructor &irritants) irritants))))
