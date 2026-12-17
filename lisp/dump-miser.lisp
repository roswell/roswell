(roswell:include "util-dump")
(defpackage :roswell.dump.miser
  (:use :cl :roswell.util.dump))
(in-package :roswell.dump.miser)

(defun dump-level ()
  (let ((value (or (ros:opt "miser.level") "0")))
    (or (position value '("0" "1" "2" "3" "4") :test #'equal)
        (error "miser.level must be an integer from 0 to 4, got ~S." value))))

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

(defun dump-executable (level cmds out script)
  (declare (ignore script))
  (preprocess-before-dump)
  (miser-exe:save-executable
   out :level level :keep-symbols (when (>= level 3) (startup-symbols cmds))
   :toplevel (lambda ()
               (reset-dump-state)
               (setf *load-pathname* (miser-sys:executable-pathname)
                     *load-truename* *load-pathname*
                     roswell:*argv* (miser-sys:program-arguments))
               (roswell:run cmds))))

(defun miser (type &rest args)
  (case type
    (:query (first args))
    (:executable (apply #'dump-executable (dump-level) args))
    (:output
     (preprocess-before-dump)
     (pushnew #'reset-dump-state miser-sys:*init-hooks*)
     ;; Resuming a world evaluates ROS:RUN and can reference any saved definition.
     (miser-exe:save-the-world (first args) :level (dump-level) :exit t
                               :keep-compiler t :keep-exe t :keep-packages t
                               :keep-all-methods t))))
