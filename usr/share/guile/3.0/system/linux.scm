;;; SPDX-License-Identifier: LGPL-3.0-or-later
;;;
;;; Copyright (c) 2026 Olivier Dion <olivier.dion@polymtl.ca>
;;;
;;; Commentary:
;;;
;;; Linux specific stuffs.
;;;
;;; Code:

(define-module (system linux)
  #:export (clone
            unshare))

(define nosys
  (let ((error-string (list (strerror ENOSYS)))
        (errorno (list ENOSYS)))
    (lambda (subr)
      (throw 'system-error subr "~A" error-string errorno))))

;;; Stubs if not on linux.
(define (clone . args)
  (nosys "clone"))

(define (unshare . args)
  (nosys "unshare"))

(define-public CLONE_VM        #x00000100) ; Set if VM shared between processes
(define-public CLONE_FS        #x00000200) ; Set if fs info shared between processes
(define-public CLONE_FILES     #x00000400) ; Set if open files shared between processes
(define-public CLONE_SIGHAND   #x00000800) ; Set if signal handlers shared
(define-public CLONE_PTRACE    #x00002000) ; Set if tracing continues on the child
(define-public CLONE_VFORK     #x00004000) ; Set if the parent wants the child to
(define-public CLONE_PARENT    #x00008000) ; Set if we want to have the same parent as the cloner
(define-public CLONE_THREAD    #x00010000) ; Set to add to same thread group
(define-public CLONE_NEWNS     #x00020000) ; Set to create new namespace
(define-public CLONE_SYSVSEM   #x00040000) ; Set to shared SVID SEM_UNDO semantics
(define-public CLONE_NEWCGROUP #x02000000) ; New cgroup namespace
(define-public CLONE_NEWUTS    #x04000000) ; New utsname group
(define-public CLONE_NEWIPC    #x08000000) ; New ipcs
(define-public CLONE_NEWUSER   #x10000000) ; New user namespace
(define-public CLONE_NEWPID    #x20000000) ; New pid namespace
(define-public CLONE_NEWNET    #x40000000) ; New network namespace
(define-public CLONE_IO        #x80000000) ; Clone I/O context
(define-public CLONE_TIME      #x00000080) ; New time namespace

;;; The extension is only loaded on Linux and will override the stubs.
(eval-when (load eval compile)
  (when (string-contains %host-type "-linux-")
    (load-extension (string-append "libguile-" (effective-version))
                    "scm_init_linux_builtins")))
