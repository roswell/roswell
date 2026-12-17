(roswell:include '("util-dump" "util-miser"))
(defpackage :roswell.dump.miser
  (:use :cl :roswell.util.dump))
(in-package :roswell.dump.miser)

(defun dump-level ()
  (let ((value (or (ros:opt "miser.level") "0")))
    (or (position value '("0" "1" "2" "3" "4") :test #'equal)
        (error "miser.level must be an integer from 0 to 4, got ~S." value))))

(defun keep-option (key default)
  (let ((value (ros:opt key)))
    (cond ((null value) default)
          ((member value '("t" "true" "1") :test #'string-equal) t)
          ((member value '("nil" "false" "0") :test #'string-equal) nil)
          (t (error "~A must be t or nil, got ~S." key value)))))

(defun platform-vm (platform)
  (let* ((version (lisp-implementation-version))
         (vm (roswell.util.miser:target-vm platform version)))
    (unless (probe-file vm)
      (uiop:run-program
       (list (ros:opt "argv0") "-L" "sbcl-bin" "+R" "-Q"
             (format nil "miser.platform=~A" platform)
             (format nil "miser.vm-version=~A" version)
             "-e" "(sb-ext:disable-debugger)"
             "-e" "(ros:include \"util-miser\")"
             "-e" "(roswell.util.miser::fetch-vm)" "-q")
       :output :interactive :error-output :interactive))
    (or (probe-file vm) (error "Missing Miser VM at ~A." vm))))

(defun save-options (type)
  (let ((level (dump-level))
        (platform (ros:opt "miser.platform")))
    (when (and platform (eq type :output))
      (error "miser.platform applies only to executables. Use ros build or ros dump executable."))
    (append (list :level level
                  :keep-compiler (keep-option "miser.keep-compiler" (or (eq type :output) (< level 2)))
                  :keep-debugger (keep-option "miser.keep-debugger" (< level 2)))
            (when platform (list :platform (platform-vm platform))))))

(defun reset-dump-state ()
  ;; Miser saves the global bindings of the script that invoked the dumper.
  (setf *package* (find-package :cl-user)
        *features* (remove :ros.script *features*)
        *load-pathname* nil
        *load-truename* nil
        roswell:*argv* nil
        roswell::*ros-opts* nil))

(defun startup-symbols (cmds)
  ;; ROS:RUN looks up command handlers and entry points by name at startup.
  (let ((*read-eval* nil)
        (*package* (find-package :cl-user)))
    (loop for (command argument) in cmds
          collect (find-symbol (string command) :ros)
          when (member command '(:entry :restart))
            collect (read-from-string argument))))

(defun dump-executable (options cmds out script)
  (declare (ignore script))
  (preprocess-before-dump)
  (apply #'miser-exe:save-executable
   out :keep-symbols (when (>= (getf options :level) 3) (startup-symbols cmds))
   :toplevel (lambda ()
               (reset-dump-state)
               (setf *load-pathname* (miser-sys:executable-pathname)
                     *load-truename* *load-pathname*
                     roswell:*argv* (miser-sys:program-arguments))
               (roswell:run cmds))
   options))

(defun miser (type &rest args)
  (case type
    (:query (first args))
    (:executable (apply #'dump-executable (save-options type) args))
    (:output
     (let ((options (save-options type)))
       (unless (getf options :keep-compiler)
         (format *error-output* "A world without a compiler cannot run with ros -m. ~
                                 Use ros -L miser run -- ~S FILE.tape with a compiled tape.~%"
                 (namestring (miser-exe:world-pathname (first args)))))
       (preprocess-before-dump)
       (pushnew #'reset-dump-state miser-sys:*init-hooks*)
       (apply #'miser-exe:save-the-world (first args) :exit t
              :keep-exe t :keep-packages t :keep-all-methods t options)))))
