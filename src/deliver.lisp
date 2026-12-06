;;; -*- Mode: LISP; Syntax: Common-Lisp; Package: CL-USER -*-

(in-package :cl-user)

(load-all-patches)

;;; The logical host "tangram" is the directory of this file (src/); the
;;; application goes to builds/linux32/tangram or builds/windows/tangram.exe.

(defun tangram-translations (directory)
  `(("**;*.*" ,(merge-pathnames
                 (make-pathname :directory '(:relative :wild-inferiors)
                                :name :wild :type :wild :version :wild)
                 directory))))

(defparameter *tangram-src*
  (make-pathname :name nil :type nil :version nil :defaults *load-truename*))

(setf (logical-pathname-translations "tangram")
      (tangram-translations *tangram-src*))

(defparameter *tangram-application*
  (merge-pathnames #-:mswindows "../builds/linux32/tangram"
                   #+:mswindows "..\\builds\\windows\\tangram.exe"
                   *tangram-src*))

;;;
;;;
;;;

(require "clim") 

(load "tangram:define-system.lisp")
(load "tangram:tangram-sysdcl.lisp")

  
(defun csys (system &rest args)
  (apply #'compile-system system args)
  (apply #'load-system system args))
  
(csys "tangram" :force-p t)

;;; In the application, "tangram:" is the directory of the application, not
;;; the one it was built in.

(defun tangram-application ()
  (setf (logical-pathname-translations "tangram")
        (tangram-translations
         (make-pathname :name nil :type nil :version nil
                        :defaults (lisp-image-name))))
  (tangram::tangram))

;;; Compiled: functions loaded from source are interpreted, and the application
;;; has no interpreter.
(compile 'tangram-translations)
(compile 'tangram-application)

(deliver 'tangram-application
         *tangram-application*
         4
	:packages-to-keep 
	'(tangram-geometry tangram-persistence-manager cl-user tangram)
	:interface :capi 
	:multiprocessing t
	)

(quit)

