(ros:include "util")
(defpackage :roswell.util.miser
  (:use :cl :roswell.util)
  (:export :target-vm))
(in-package :roswell.util.miser)

(defparameter *platforms*
  '("linux-x86_64" "linux-x86_64-musl" "linux-arm64" "linux-arm64-musl"
    "macos-arm64" "windows-x86_64" "windows-arm64"))

(defun target-vm (platform version)
  (unless (member platform *platforms* :test #'equal)
    (error "Unsupported miser.platform ~S. Choose one of ~{~A~^, ~}." platform *platforms*))
  (unless (and (plusp (length version))
               (every (lambda (c) (or (digit-char-p c) (char= c #\.))) version)
               (digit-char-p (char version 0)))
    (error "Cross-compilation requires a released Miser version, got ~S." version))
  (let* ((name (format nil "miser-~A-v~A" platform version))
         (vm (if (uiop:string-prefix-p "windows-" platform) "miser-vm.exe" "miser-vm")))
    (values (merge-pathnames (format nil "archives/~A/~A" name vm) (homedir))
            name vm)))

;; Use Roswell's installer Lisp for ZIP support, even for scripts using +Q.
#+sbcl
(ql:quickload :zip :silent t)

#+sbcl
(defun fetch-vm ()
  (let ((version (opt "miser.vm-version")))
    (multiple-value-bind (target name vm) (target-vm (opt "miser.platform") version)
      (let* ((archive (merge-pathnames (format nil "archives/~A.zip" name) (homedir)))
             (entry-name (format nil "miser/toolkit/~A" vm)))
        (unless (probe-file archive)
          ;; The Unix downloader invokes mv, even when ros was run with PATH=src/.
          #+unix
          (setenv "PATH" (format nil "~A:/bin:/usr/bin" (ros:getenv "PATH")))
          ;; Concurrent builds must not write the same .partial download.
          (uiop:with-temporary-file (:pathname tmp :type "zip"
                                     :directory (uiop:pathname-directory-pathname archive))
            (download (format nil "https://github.com/coalton-lang/miser/releases/download/v~A/~A.zip"
                              version name)
                      tmp)
            (uiop:rename-file-overwriting-target tmp archive)))
        (zip:with-zipfile (zip archive)
          (let ((entry (or (zip:get-zipfile-entry entry-name zip)
                           (error "Missing ~A in ~A." entry-name archive))))
            (ensure-directories-exist target)
            (uiop:with-temporary-file (:pathname tmp :type :unspecific
                                       :directory (uiop:pathname-directory-pathname target))
              (zip:zipfile-entry-contents entry tmp)
              (with-open-file (in tmp :element-type '(unsigned-byte 8))
                (unless (= (zip:zipfile-entry-size entry) (file-length in))
                  (error "Incomplete VM in ~A." archive)))
              (uiop:rename-file-overwriting-target tmp target))))))))
