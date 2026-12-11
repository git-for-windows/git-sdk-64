;;; Guile VM core

;;; Copyright (C) 2001,2009-2010,2013-2014,2018 Free Software Foundation, Inc.
;;;
;;; This library is free software; you can redistribute it and/or
;;; modify it under the terms of the GNU Lesser General Public
;;; License as published by the Free Software Foundation; either
;;; version 3 of the License, or (at your option) any later version.
;;;
;;; This library is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;; Lesser General Public License for more details.
;;;
;;; You should have received a copy of the GNU Lesser General Public
;;; License along with this library; if not, write to the Free Software
;;; Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA

;;; Code:

(define-module (system vm vm)
  #:export (call-with-vm
            call-with-stack-overflow-handler
            call-with-heap-allocation-limit
            vm-trace-level set-vm-trace-level!
            vm-engine set-vm-engine! set-default-vm-engine!
            vm-add-apply-hook! vm-add-return-hook!
            vm-add-next-hook! vm-add-abort-hook!
            vm-remove-apply-hook! vm-remove-return-hook!
            vm-remove-next-hook! vm-remove-abort-hook!))

;;; Load at expansion time to avoid compiler warnings about possibly
;;; unbound variables.
(eval-when (expand load eval)
  (load-extension (string-append "libguile-" (effective-version))
                  "scm_init_vm"))

(define (call-with-heap-allocation-limit limit thunk)
  "Call @var{thunk} in an environment in which the heap limit has
been reduced to @var{limit} additional bytes.  If the limit is
reached, a out of memory exception is raised."
  (let ((limit (%make-heap-allocation-limit limit)))
    (let ((value (thunk)))
      (%done-heap-allocation-limit limit)
      value)))

(define (call-with-stack-overflow-handler limit thunk handler)
  "Call @var{thunk} in an environment in which the stack limit has
been reduced to @var{limit} additional words.  If the limit is
reached, @var{handler} (a thunk) will be invoked in the dynamic
environment of the error.  For the extent of the call to
@var{handler}, the stack limit and handler are restored to the
values that were in place when
@code{call-with-stack-overflow-handler} was called."
  (let ((handler (%make-stack-overflow-handler limit handler)))
    (let ((value (thunk)))
      (%done-stack-overflow-handler handler)
      value)))
