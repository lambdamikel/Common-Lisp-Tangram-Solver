;;; -*- Mode: Lisp; Syntax: Ansi-Common-Lisp; Package: CLIM-USER; Base: 10 -*-
;;;
;;; Work-arounds for Genera 8.3 and its CLIM 2.0 (CLIM 66), loaded first by
;;; tangram-genera-sysdcl.lisp.  They come from the Genera ports of GenEd,
;;; VISCO and DLMAPS (github.com/lambdamikel).

(in-package clim-user)

;;; Genera 8.3's ANSI Common Lisp has no LAMBDA macro: the form (lambda (x) ...)
;;; is a call of the undefined function FUTURE-COMMON-LISP:LAMBDA (only the old
;;; LISP:LAMBDA has one).  Give CL:LAMBDA the macro ANSI Common Lisp defines.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (macro-function 'future-common-lisp:lambda)
    (setf (macro-function 'future-common-lisp:lambda)
	  #'(lambda (form env)
	      (declare (ignore env))
	      (list 'function form)))))

;;; When a window is closed while the pointer is over it, CLIM's event
;;; dispatcher keeps receiving pointer-exit events for its top-level sheet,
;;; whose port is gone, and fails in PYREX:PORT-DISPATCH-OVERRIDE with NIL
;;; every time the pointer moves.  Drop events for such sheets.

(defmethod dispatch-event :around ((sheet top-level-sheet) event)
  (declare (ignore event))
  (when (ignore-errors (port sheet))
    (call-next-method)))
