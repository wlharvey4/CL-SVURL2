;;; cl-svurl-defs.lisp --- Definitions
;;; Time-stamp: <2023-04-12 23:28:15 minilolh>

;;; Commentary:

;;; Code:

(in-package :cl-svurl)

(defparameter *home* (uiop:getenv-absolute-directory "HOME"))
(defparameter *downloads* (uiop:merge-pathnames*
                           (uiop:parse-unix-namestring "Downloads/")
                           *home*))
(defparameter *documents* (uiop:merge-pathnames*
                           (uiop:parse-unix-namestring "Documents/")
                           *home*))

(defparameter *jpg* "*.jpg")

(defparameter *u* (uiop:ensure-pathname
                   (uiop:merge-pathnames*
                     (make-pathname :directory '(:relative "U"))
                     (uiop:temporary-directory))
                   :want-directory t ; has no file component
                   :ensure-directory t ; ends in a directory component
                   :ensure-directories-exist t))
(defparameter *u-name* (uiop:unix-namestring *u*))

(defparameter *txt-tarfile* (uiop:merge-pathnames*
                             (make-pathname :name "txt-files" :type "tar")
                             *documents*))
(defparameter *txt-tarfile-name* (uiop:unix-namestring *txt-tarfile*))
(defparameter *temp-txt-tarfile* (uiop:merge-pathnames*
                                  (make-pathname :name "temp-txt-files" :type "tar")
                                  *documents*))
(defparameter *temp-txt-tarfile-name* (uiop:unix-namestring *temp-txt-tarfile*))

(defparameter *tarfile* (uiop:merge-pathnames*
                         (make-pathname :name "files" :type "tar")
                         *documents*))
(defparameter *tarfile-name* (uiop:unix-namestring *tarfile*))
(defparameter *temp-tarfile* (uiop:merge-pathnames*
                              (make-pathname :name "temp-files" :type "tar")
                              *documents*))
(defparameter *temp-tarfile-name* (uiop:unix-namestring *temp-tarfile*))

(defparameter *txt-files* '("saved" "used" "hosts"))
(defparameter *txt-files-names* (mapcar
                                     (lambda (f)
                                       (uiop:unix-namestring
                                        (make-pathname :name f :type "txt")))
                                     *txt-files*))
(defparameter *txt-files-names-u* (mapcar
                                   (lambda (f)
                                     (uiop:unix-namestring (merge-pathnames f *u*)))
                                   *txt-files-names*))

;;; cl-svurl-defs.lisp ends here
