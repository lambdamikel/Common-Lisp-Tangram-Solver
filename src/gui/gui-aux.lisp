;;; -*- Mode: Lisp; Syntax: Ansi-Common-Lisp; Package: TANGRAM; Base: 10 -*-

(in-package tangram)

#+:mcl
(defun file-selector (title directory pattern &key save)
  (declare (ignore title))
  (loop
    (let ((pathname 
           (ccl:catch-cancel
             (if (not save)
               (ccl:choose-file-dialog :directory directory)
               (ccl:choose-new-file-dialog :directory directory)))))
      (cond ((eq pathname :cancel)
             (return nil))
            ((string-equal (pathname-type pathname) pattern)
             (return pathname))
            (t (ccl:message-dialog 
                (format nil "Required File Extension: ~A" pattern)))))))

#+:allegro
(defun file-selector (title directory pattern &key (save nil))
  (with-application-frame (frame)
    (loop
      (let ((file (select-file frame
			       :pattern (concatenate 'string "*." pattern)
			       :title title
			       :directory (namestring 
					   (truename directory)))))
	(if file	    
          (when (and file (not (string= "" file)))
            (cond ((char= (elt file
                               (1- (length file)))
                          #\/)
                   (notify-user frame
                                "You must select a file, not a directory!"
                                :style :error))
                  ((not (string= (subseq file (- (length file) (length pattern)))
                                 pattern))
                   (notify-user frame
                                (format nil "Required File Extension: ~A" pattern)
                                :style :error))
                  (save
                   (when (cl-user:=> (probe-file file)
                                     (notify-user frame
                                                  (format nil "Overwrite ~A?" file) 
                                                  :style :warning))
                     (return file)))
                  ((and (not save)
                        (probe-file file))
                   (return file))
                  (t
                   (notify-user frame
                                (format nil "File ~A does not exist" file)
                                :style :error))))
          (return nil))))))

#+:lispworks
(defun file-selector (title directory pattern &key (save nil))
  (with-application-frame (frame)
    (loop
      (let ((file (select-file frame
			       :pattern (concatenate 'string "*." pattern)
			       :title title
			       :directory (directory-namestring 
                                           (translate-logical-pathname directory)))))
	(if file	    
            (let ((file (namestring file)))
              (when (and file (not (string= "" file)))
                (cond ((char= (elt file
                                   (1- (length file)))
                              #\/)
                       (notify-user frame
                                    "You must select a file, not a directory!"
                                    :style :error))
                      ((not (string= (subseq file (- (length file) (length pattern)))
                                     pattern))
                       (notify-user frame
                                    (format nil "Required File Extension: ~A" pattern)
                                    :style :error))
                      (save
                       (when (cl-user:=> (probe-file file)
                                         (notify-user frame
                                                      (format nil "Overwrite ~A?" file) 
                                                      :style :warning))
                         (return file)))
                      ((and (not save)
                            (probe-file file))
                       (return file))
                      (t
                       (notify-user frame
                                    (format nil "File ~A does not exist" file)
                                    :style :error)))))
          (return nil))))))
  

;;; Genera's CLIM 2.0 has no SELECT-FILE.  Loading offers a menu of the files of
;;; type PATTERN in Tangram's PROBLEMS directory (newest versions), saving asks
;;; for a pathname there.  DIRECTORY is "tangram:", Tangram's top directory,
;;; where the other Lisps' file dialogs start; the problems are below it.

#+genera
(defun file-selector (title directory pattern &key save)
  (declare (ignore directory))
  (with-application-frame (frame)
    (let* ((dir (cl-user::tangram-subdirectory '("problems")))
           (default (make-pathname :name (if save "NEW" :wild)
                                   :type (string-upcase pattern)
                                   :version :newest :defaults dir)))
      (if save
          (let ((file default)
                (stream (frame-standard-input frame)))
            (accepting-values (stream :own-window t :label title)
              (setq file (accept 'pathname :stream stream :prompt "File"
                                           :default file)))
            (when (and file
                       (or (not (probe-file file))
                           (notify-user frame (format nil "Overwrite ~A?" file)
                                        :style :question)))
              file))
          (let ((files (sort (directory default) #'string-lessp
                             :key #'pathname-name)))
            (if files
                (menu-choose (mapcar #'(lambda (file)
                                         (cons (string-capitalize (pathname-name file))
                                               file))
                                     files)
                             :label title)
                (progn
                  (notify-user frame (format nil "No .~A files in ~A" pattern dir)
                               :style :error)
                  nil)))))))

#+:mcl
(defmacro mcl-pane (&body body)
  `(outlining ()
     ,@body))

(defun inverse-highlighter (type record stream state)
  (declare (ignore state type))
  (multiple-value-bind (xoff yoff)
      (convert-from-relative-to-absolute-coordinates 
	stream (output-record-parent record))
    (with-bounding-rectangle* (left top right bottom) record
      (draw-rectangle* stream
		       (+ left xoff) (+ top yoff)
		       (+ right xoff) (+ bottom yoff)
		       :ink +flipping-ink+))))


(defmacro with-centering ((stream) &body body)
  (let ((x (gensym)))
    `(multiple-value-bind (,x)
	 (window-inside-size ,stream)       
       (formatting-table (stream)
	 (formatting-row (stream)
	   (formatting-cell (stream :align-x :center
				    :align-y :center
				    :min-width ,x)
	     ,@body)))
       (terpri stream))))


(defmacro with-border ((stream &key (offset 0)) &body body)
  (let ((or (gensym)))
    `(let ((,or
	    (with-output-to-output-record (,stream)
	      ,@body)))
       (draw-rectangle* ,stream
			(- (bounding-rectangle-min-x ,or) ,offset)
			(- (bounding-rectangle-min-y ,or) ,offset)
			(+ (bounding-rectangle-max-x ,or) ,offset)
			(+ (bounding-rectangle-max-y ,or) ,offset)
			:line-dashes '(1 1)
			:filled nil)
       ,@body)))

(defmacro draw-marker* (stream x y radius &rest args)
  `(let ((x ,x)
	 (y ,y)
	 (r ,radius))
     (clim:draw-rectangle* ,stream
			   (- x r)
			   (- y r)
			   (+ x r)
			   (+ y r) 
			   :line-thickness 1 
			   :filled nil ,@args)
     (clim:draw-line* stream 
		      (- x r)
		      (- y r)
		      (+ x r)
		      (+ y r) 
		      :line-thickness 1
		      ,@args)
     (clim:draw-line* stream 
		      (- x r)
		      (+ y r)
		      (+ x r)
		      (- y r)
		      :line-thickness 1 
		      ,@args)))

(defun get-size-of-graphic (stream fn)
  (let ((or
	 (with-output-to-output-record (stream)
	   (funcall fn))))
    (values
     (bounding-rectangle-width or)
     (bounding-rectangle-height or))))



#+:lispworks
(defmacro with-correct-clipping ((stream) &body body)
  `(multiple-value-bind (window-width window-height)    
       (bounding-rectangle-size (bounding-rectangle (window-viewport ,stream)))
    
     (with-drawing-options (,stream :clipping-region 
                                    (make-bounding-rectangle 0 0 window-width window-height))
       ,@body)))

#-:lispworks
(defmacro with-correct-clipping ((stream) &body body)
  (declare (ignore stream))
  `(progn ,@body))
