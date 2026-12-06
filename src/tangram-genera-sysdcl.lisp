;;; -*- Mode: Lisp; Syntax: Ansi-Common-Lisp; Package: CL-USER; Base: 10 -*-
;;;
;;; The Tangram solver on a Symbolics Lisp machine: Genera 8.3 with CLIM 2.0.
;;; This takes the place of tangram-sysdcl.lisp: it reads the system
;;; definitions from there, and compiles (when the source is newer) and loads
;;; the same files in the same order.
;;;
;;; Put Tangram on the machine (the distribution of Symbolics-XL1200-Programs,
;;; or genera-upload.sh), then in a Lisp Listener:
;;;
;;;   Load File SYS:CONTRIBUTED;TANGRAM;TANGRAM-GENERA-SYSDCL.LISP
;;;   (fcl-user::load-tangram)
;;;
;;; (or wherever Tangram is, e.g. XL1200:>lispm>tangram>).  The loader takes
;;; Tangram's directory from its own.  Select 7 starts Tangram.

(in-package cl-user)

;;; ANSI CL-USER (FUTURE-COMMON-LISP-USER): "CL-USER" in a Listener can mean
;;; Genera's older COMMON-LISP-USER.
(defparameter *tangram-package* *package*)

;;; Tangram's directory: the one this file is in.  The binaries get the
;;; machine's type (IBIN on Ivory, VBIN on Open Genera).
(defparameter *tangram-directory*
  (let ((here (or *load-truename* (error "Load this file with Load File."))))
    (make-pathname :name nil :type nil :version nil :defaults here)))

;;; The type of the source files, as the file system writes it.
(defparameter *tangram-source-type* (pathname-type *load-truename*))

(defun tangram-subdirectory (names)
  "The directory NAMES (strings) below Tangram's.  Genera's own case (upper)
for the names, which a host's pathnames turn into its customary case."
  (make-pathname :directory (append (pathname-directory *tangram-directory*)
                                    (mapcar #'string-upcase names))
                 :name nil :type nil :version nil :defaults *tangram-directory*))

(defun tangram-physical (name)
  "The physical pathname of NAME (\"tangram:geometry;relations\"), a source
file.  Genera merges a logical pathname without a directory with the default
directory, so the loader translates the names itself."
  (let* ((rest (subseq name (1+ (position #\: name))))
         (parts (loop for start = 0 then (1+ end)
                      for end = (position #\; rest :start start)
                      collect (subseq rest start end)
                      while end)))
    (make-pathname :directory (pathname-directory (tangram-subdirectory (butlast parts)))
                   :name (string-upcase (car (last parts)))
                   :type *tangram-source-type*
                   :version :newest
                   :defaults *tangram-directory*)))

;;; DEFINE-SYSTEM records the components; the system definitions of
;;; tangram-sysdcl.lisp are read and evaluated, nothing else in it.  Read with
;;; Genera's features, they leave out tangram-templates, which is for
;;; LispWorks on Linux.

(defvar *tangram-systems* (make-hash-table))

(defmacro define-system (name (&key default-pathname pretty-name subsystem) components)
  (declare (ignore pretty-name subsystem))
  `(setf (gethash ',name *tangram-systems*) (list ,default-pathname ',components)))

(defun read-system-definitions (file)
  "Evaluate the top-level forms of FILE that start a line with (define-system."
  (let ((text (with-open-file (s file)
                (let ((out (make-string-output-stream)))
                  (loop for line = (read-line s nil nil)
                        while line do (write-line line out))
                  (get-output-stream-string out))))
        (*package* *tangram-package*))
    (loop for start = 0 then (1+ pos)
          for pos = (search "(define-system" text :start2 start)
          while pos
          when (or (zerop pos) (char= (char text (1- pos)) #\Newline))
            do (eval (read-from-string text t nil :start pos)))))

(defun system-files (name &optional (seen (make-hash-table)))
  "The files of system NAME in load order, each system once."
  (unless (gethash name seen)
    (setf (gethash name seen) t)
    (destructuring-bind (default components)
        (or (gethash name *tangram-systems*) (error "No system ~S" name))
      (labels ((walk (c)
                 (cond ((stringp c) (list (concatenate 'string default c)))
                       ((symbolp c) (system-files c seen))
                       ((consp c) (mapcan #'walk (rest c))))))  ; :serial, :parallel
        (walk components)))))

(defun tangram-files ()
  (clrhash *tangram-systems*)
  (read-system-definitions (tangram-physical "tangram:tangram-sysdcl"))
  (cons "tangram:genera-patches"          ; CLIM work-arounds
        (system-files 'tangram)))

(defun load-tangram (&key recompile (from 0) to (files (tangram-files)))
  "Compile what is newer than its binary and load it all.  FROM skips the first
files, to go on after an error, or starts at the file whose name contains FROM;
TO stops before file number TO, or before the file whose name contains TO."
  (let ((si:inhibit-fdefine-warnings :just-warn)
        ;; Genera reads a file without an attribute line (-*- ... -*-) with the
        ;; current readtable and package: make them ANSI Common Lisp's.
        (*readtable* (si:lisp-syntax-readtable (si:find-lisp-syntax :ansi-common-lisp)))
        (*package* *tangram-package*)
        ;; The compiler prints the form in some of its messages: keep them short.
        (*print-level* 6)
        (*print-length* 12))
    (flet ((index (part)
             (if (stringp part)
                 (position part files :test #'(lambda (part name) (search part name :test #'char-equal)))
                 part)))
      (loop for name in (nthcdr (index from) files)
            for i from (index from) below (or (index to) most-positive-fixnum)
            do (let* ((source (tangram-physical name))
                      (binary (compile-file-pathname source)))
                 (format t "~&;;; ~D ~A~%" i name)
                 (when (or recompile
                           (not (probe-file binary))
                           (> (file-write-date source) (file-write-date binary)))
                   (compile-file source))
                 (load binary))))))
