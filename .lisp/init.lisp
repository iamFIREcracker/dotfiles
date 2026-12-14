;;; Locally cached FASLs
;;; Disabled for now, as it would end up recompiling and recompiling
;;; the same files over and over again
; (let ((cache-dir (merge-pathnames ".common-lisp/" *default-pathname-defaults*)))
;   (asdf:initialize-output-translations
;     `(:output-translations (t (,cache-dir :implementation))
;       :disable-cache
;       :ignore-inherited-configuration)))


;;; Quicklisp (installed in the current directory)
;;; Disabled for now, as it would end up downloading and redownloading
;;; the same dist over and over again
; #-quicklisp
; (let ((quicklisp-init (merge-pathnames ".quicklisp/setup.lisp" *default-pathname-defaults*)))
;   (if (probe-file quicklisp-init)
;       (load quicklisp-init)
;       (progn
;         (load (merge-pathnames "quicklisp.lisp" *load-truename*))
;         (funcall (find-symbol "INSTALL" (find-package "QUICKLISP-QUICKSTART"))
;                  :path (merge-pathnames ".quicklisp/" *default-pathname-defaults*)))))

;;; Quicklisp
#-quicklisp
(let ((quicklisp-init (merge-pathnames ".cache/quicklisp/setup.lisp"
                                       (user-homedir-pathname))))
  (if (probe-file quicklisp-init)
    (load quicklisp-init)
    (progn
      (load (merge-pathnames "quicklisp.lisp" *load-truename*))
      (funcall (find-symbol "INSTALL" (find-package "QUICKLISP-QUICKSTART"))
               :path (merge-pathnames ".cache/quicklisp/" (user-homedir-pathname))))))


;;; General
#+#:excluded (setf *print-escape* t
                   *print-circle* t
                   *print-level*  nil
                   *print-length* nil
                   *print-pretty* t)

;;; Some terminal niceties
(defun cls ()
  "Clears the screen, and move the cursor to the top.

    Outputs:

    - \033[2J: ANSI sequence to clear the screen
    - \033[H: ANSI sequence to move the cursor to the _home_ position

    It does using some FORMAT magic (e.g. `~:*` to move back in the format argument list)"
  (format t "~A[2J~:*~A[H" #\escape))

;;; Stop symlinking -- https://www.reddit.com/r/Common_Lisp/comments/lx6al4/loading_an_asdf_system_from_current_directory/gplgpww/
(pushnew '*default-pathname-defaults* asdf:*central-registry*)          ; CWD

;;; Enable specific behaviors when running locally
(pushnew :running-locally *features*)

;;; Implementation specific settings

#+sbcl
(progn


  ;; https://github.com/roswell/roswell/blob/82f902bf43e293c94e87ced3d17bf30e890bcff9/lisp/init.lisp#L316
  #+ros.init
  (when (ignore-errors (string-equal (ros:opt "impl") "sbcl-bin" :end1 8))
    (flet ((source (version)
             (let ((path (merge-pathnames (format nil "src/sbcl-~A/" version) (ros:opt "homedir"))))
               (when (probe-file path)
                 (sb-ext:set-sbcl-source-location path)))))
      (let ((ros-impl-version (subseq (ros:opt "impl") (length "sbcl-bin/")))  ; sbcl-bin/2.4.11 -> 2.4.11
            #+nil (arch (string-downcase (machine-type)))
            #+nil (os (string-downcase (software-type)))
            )
        (or (source (lisp-implementation-version))
            ; (source (format nil "~A-~A-~A" ros-impl-version arch os))
            ; (source (format nil "~A-~A" ros-impl-version arch))
            (source ros-impl-version)
            (source "git")))))
  #+#:following-should-point-to-roswell (logical-pathname-translations "SYS")

  ;;; Thanks steve -- https://bitbucket.org/sjl/dotfiles/src/a92fa44e6833545d391b32a3611e8fdeccd0f5a2/sbclrc#lines-6
  (defvar *last-package* nil)
  (defvar *cached-prompt* nil)
  (defun package-prompt (stream)
    (when (not (eq *last-package* *package*))
      (setf *cached-prompt*
            (format nil "~%[SBCL] ~A> "
                    (or (first (package-nicknames *package*))
                        (package-name *package*))))
      (setf *last-package* *package*))
    (terpri)
    (princ *cached-prompt* stream))

  (setf sb-int:*repl-prompt-fun* #'package-prompt)
  (setf sb-debug:*debug-beginner-help-p* nil)

  ;;; [Sbcl-help] How to catch storage-condition without entering to low level debugger?
  ;;; https://groups.google.com/g/sbcl-help-archive/c/qEucl64lMik
  ;(defvar *heap-full-watermark* .50)
  ; (push (lambda ()
  ;         (let* ((size (sb-ext:dynamic-space-size))
  ;                (used (sb-kernel:dynamic-usage)))
  ;           (when (> used (* size *heap-full-watermark*))
  ;             (unless (with-simple-restart (full-gc "Run full GC") (break) t)
  ;               (format t "Running full GC...~%")
  ;               (sb-ext:gc :full t)
  ;               (format t "Done!~%") ))))
  ;       sb-ext:*after-gc-hooks*)
  )
