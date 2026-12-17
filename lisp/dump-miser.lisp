(roswell:include "util-dump")
(defpackage :roswell.dump.miser
  (:use :cl :roswell.util.dump))
(in-package :roswell.dump.miser)

(defun reset-dump-state ()
  ;; Miser saves the global bindings of the script that invoked the dumper.
  (setf *package* (find-package :cl-user)
        *features* (remove :ros.script *features*)
        *load-pathname* nil
        *load-truename* nil
        roswell:*argv* nil
        roswell::*ros-opts* nil))

(defun dump-executable (cmds out script)
  (declare (ignore script))
  (preprocess-before-dump)
  (miser-exe:save-executable
   out :toplevel (lambda ()
                   (reset-dump-state)
                   (setf *load-pathname* (miser-sys:executable-pathname)
                         *load-truename* *load-pathname*
                         roswell:*argv* (miser-sys:program-arguments))
                   (roswell:run cmds))))

(defun miser (type &rest args)
  (case type
    (:query (first args))
    (:executable (apply #'dump-executable args))
    (:output
     (preprocess-before-dump)
     (pushnew #'reset-dump-state miser-sys:*init-hooks*)
     (miser-exe:save-the-world (first args) :exit t))))
