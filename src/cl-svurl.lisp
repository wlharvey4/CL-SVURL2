;;; cl-svurl.lisp --- SVURL in Common Lisp
;;; Time-stamp: <2023-04-12 21:20:31 minilolh>

;;; Author: WLHarvey4
;;; Created: 2023-03-26
;;; Version: 0.0.2

;;; Commentary:

;;; Code:

(in-package :cl-svurl)

(defun extract-txts ()
  "Extract `-x' the three txt files:
- `saved'
- `used'
- `hosts'"
  (eval `(uiop:run-program '("tar" "-vxf" ,*tarfile-name*
                             "-C" ,*u-name*
                             ,@*txt-files-names*))))
(defun search-url (&key file url)
  "Search FILE for LINE.  Return the index into the file upon a successful match,
or NIL upon failure.  FILE should be one of:
- `saved'
- `used'
- `hosts'"
  (let* ((path (uiop:merge-pathnames* (make-pathname :name file :type "txt") *documents*))
         (text-ls (uiop:read-file-lines path)))
    (position url text-ls :test #'search)))

(defun add-url (&key file url)
  "Add LINE to the end of FILE.  FILE should be one of:
- `saved'
- `used'
` `hosts'"
  (let* ((path (uiop:merge-pathnames* (make-pathname :name file :type "txt") *u*))
         (uri (quri:uri url))
         (base-uri (quri:make-uri :scheme (quri:uri-scheme uri)
                                  :host (quri:uri-host uri)
                                  :path (quri:uri-path uri))))
    (with-open-file (s path
                       :direction :output
                       :if-exists :append
                       :if-does-not-exist :error)
      (write-line (quri:render-uri base-uri) s))))

(defun add-url-maybe (&key file url)
  "Add LINE only if it is not already found in the given FILE."
  (unless (search-url :file file :url url)
    (add-url :file file :url url)))

(defun remove-url-maybe (&key file url)
  "Remove and return a line equal to URL from the FILE if it is found; 
save the FILE without the URL."
  (let ((pos (search-url :file file :url url)))
    (when pos
      (let ((pos1 (1- pos))
            (pos2 (1+pos)))
        (concatenate 'list
                     (unless (zerop pos (subseq file 0 pos1)))
                     (unless (eql (length file) pos) subseq file pos1))))))

;;; cl-svurl.lisp ends here
