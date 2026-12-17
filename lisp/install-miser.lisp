(roswell:include "util-install-quicklisp")
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (and (find-package :yason) (find-package :zip))
    (funcall (read-from-string "ql:quickload") '(:yason :zip) :silent t)))

(defpackage :roswell.install.miser
  (:use :cl :roswell.install :roswell.util))
(in-package :roswell.install.miser)

(defvar *releases* nil)

(defun miser-platform ()
  (let ((os (uname))
        (arch (uname-m)))
    (cond
      ((and (equal os "darwin") (equal arch "arm64")) "macos-arm64")
      ((and (equal os "linux") (equal arch "x86-64")) "linux-x86_64-musl")
      ((and (equal os "linux") (equal arch "arm64")) "linux-arm64-musl")
      ((and (equal os "windows") (equal arch "x86-64")) "windows-x86_64")
      ((and (equal os "windows") (equal arch "arm64")) "windows-arm64")
      (t (error "Miser has no release binary for ~A/~A." os arch)))))

(defun miser-releases ()
  (or *releases*
      (let ((platform (miser-platform))
            (file (merge-pathnames "tmp/miser-releases.json" (homedir))))
        (download "https://api.github.com/repos/coalton-lang/miser/releases?per_page=100"
                  file :interval 3600)
        (setf *releases*
              (with-open-file (in file)
                (loop for release in (yason:parse in)
                      for tag = (gethash "tag_name" release)
                      when (and (stringp tag) (> (length tag) 1)
                                (char= (char tag 0) #\v)
                                (every (lambda (c) (or (digit-char-p c) (char= c #\.)))
                                       (subseq tag 1))
                                (not (or (gethash "draft" release) (gethash "prerelease" release))))
                        append (loop for asset in (gethash "assets" release)
                                     for name = (gethash "name" asset)
                                     when (equal name (format nil "miser-~A-~A.zip" platform tag))
                                       collect (list (subseq tag 1) name
                                                     (gethash "browser_download_url" asset)))))))))

(defun miser-versions ()
  (mapcar #'first (miser-releases)))

(defun miser-select (argv)
  (let ((release (assoc (getf argv :version) (miser-releases) :test #'equal)))
    (unless release
      (error "No Miser release binary for version ~A on ~A."
             (or (getf argv :version) "latest") (miser-platform)))
    (set-opt "as" (first release))
    (cons t argv)))

(defun miser-install (argv)
  (destructuring-bind (version name url)
      (assoc (getf argv :version) (miser-releases) :test #'equal)
    (let* ((archive (merge-pathnames (format nil "archives/~A" name) (homedir)))
           (prefix (ensure-directories-exist
                    (merge-pathnames (format nil "impls/~A/~A/miser/" (uname-m) (uname))
                                     (homedir))))
           (destination (merge-pathnames (format nil "~A/" version) prefix)))
      (when (or (opt "download.force") (not (probe-file archive)))
        (download url archive))
      (unless (opt "without-install")
        (uiop:with-temporary-file (:pathname marker :directory prefix :prefix ".miser-")
          (let* ((staging (merge-pathnames (format nil "~A.unpack/" (file-namestring marker)) prefix))
                 (bundle (merge-pathnames "miser/" staging))
                 (backup (merge-pathnames "previous/" staging))
                 (exe (merge-pathnames (if (equal (uname) "windows") "miser.exe" "miser") bundle)))
            (unwind-protect
                 (progn
                   (zip:unzip archive (ensure-directories-exist staging))
                   (unless (probe-file (merge-pathnames "modules/asdf.tape" bundle))
                     (error "Miser release ~A is missing its ASDF module." version))
                   (unless (equal (uname) "windows")
                     (uiop:run-program (list "chmod" "+x" (namestring exe)
                                             (namestring (merge-pathnames "toolkit/miser-vm" bundle)))))
                   (uiop:run-program (list (uiop:native-namestring exe)
                                           "--eval" "(require \"asdf\")"))
                   (when (uiop:directory-exists-p destination)
                     (unless (opt "install.force")
                       (error "Miser ~A was installed while this installation was running." version))
                     (rename-file destination backup))
                   (handler-case (rename-file bundle destination)
                     (error (condition)
                       (when (uiop:directory-exists-p backup)
                         (rename-file backup destination))
                       (error condition))))
              ;; Keep the previous install if rollback itself failed.
              (unless (and (uiop:directory-exists-p backup)
                           (not (uiop:directory-exists-p destination)))
                (uiop:delete-directory-tree staging :validate t :if-does-not-exist :ignore)))))
        (return-from miser-install (cons t argv)))))
  (cons nil argv))

(defun miser (type)
  (case type
    (:help nil)
    (:list 'miser-versions)
    (:install `(,(decide-version 'miser-versions) miser-select start miser-install setup))))
