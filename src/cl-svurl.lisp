;;; cl-svurl.lisp --- SVURL in Common Lisp
;;; Time-stamp: <2023-04-12 21:20:31 minilolh>

;;; Author: WLHarvey4
;;; Created: 2023-03-26
;;; Version: 0.0.2

;;; Commentary:
;;; Three lists of URLs are kept in their own tar file (*txt-tarfile*):
;;; - saved: URLs to come back to later;
;;; - used:  URLs whose photo has been downloaded and saved, kept so that
;;;          the same photo is not downloaded again;
;;; - hosts: every host seen, for reference.
;;; The exported procedures are:
;;; - svurl URL      => save URL for later, unless it is saved or used
;;; - used-url URL   => move URL from saved to used
;;; - url-status URL => :saved, :used or NIL
;;; URLs are stored in full and must match exactly.

;;; Code:

(in-package :cl-svurl)

(defun check-file (file)
  "Return FILE if it names one of the txt files; otherwise signal an error."
  (if (member file *txt-files* :test #'equal)
      file
      (error "~S is not one of ~{~A~^, ~}." file *txt-files*)))

(defun clean-url (url)
  "Return URL without surrounding spaces.  Signal an error if it is not a
complete http or https address."
  (let* ((url (string-trim '(#\Space #\Tab #\Newline #\Return) url))
         (uri (quri:uri url)))
    (unless (and (member (quri:uri-scheme uri) '("http" "https")
                         :test #'equalp)
                 (plusp (length (quri:uri-host uri)))
                 (notany (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                         url))
      (error "Not a complete web address: ~S" url))
    url))

(defun extract-txts ()
  "Extract `-x' the three txt files into the temporary directory:
- `saved'
- `used'
- `hosts'"
  (init-txt-tar)
  (uiop:run-program (list* "tar" "-xf" *txt-tarfile-name*
                           "-C" *u-name*
                           *txt-files-names*)))

(defun read-lines (file)
  "Return the lines of FILE, which is one of `saved', `used' or `hosts'."
  (check-file file)
  (init-txt-tar)
  (uiop:run-program (list "tar" "-xOf" *txt-tarfile-name*
                          (format nil "~A.txt" file))
                    :output :lines))

(defun write-lines (file lines)
  "Replace the contents of FILE with LINES, leaving the other files alone."
  (check-file file)
  (extract-txts)
  (with-open-file (s (uiop:merge-pathnames*
                      (make-pathname :name file :type "txt") *u*)
                     :direction :output
                     :if-exists :supersede)
    (format s "~{~A~%~}" lines))
  (update-txt-tar))

(defun search-url (&key file url)
  "Search FILE for a line equal to URL.  Return its index upon a
successful match, or NIL upon failure.  FILE should be one of:
- `saved'
- `used'
- `hosts'"
  (position url (read-lines file) :test #'string=))

(defun add-url (&key file url)
  "Add URL to the end of FILE.  FILE should be one of:
- `saved'
- `used'
- `hosts'"
  (write-lines file (append (read-lines file) (list url)))
  url)

(defun add-url-maybe (&key file url)
  "Add URL only if it is not already found in the given FILE.
Return URL if it was added, or NIL if it was already there."
  (unless (search-url :file file :url url)
    (add-url :file file :url url)))

(defun remove-url-maybe (&key file url)
  "Remove URL from FILE if it is found, and save the FILE without it.
Return URL if it was removed, or NIL if it was not there."
  (when (search-url :file file :url url)
    (write-lines file (remove url (read-lines file) :test #'string=))
    url))

(defun add-host (url)
  "Add the host of URL to `hosts' unless it is already there."
  (add-url-maybe :file "hosts"
                 :url (string-downcase (quri:uri-host (quri:uri url)))))

(defun url-status (url)
  "Return :used if URL is in `used', :saved if it is in `saved', or NIL."
  (let ((url (clean-url url)))
    (cond ((search-url :file "used" :url url) :used)
          ((search-url :file "saved" :url url) :saved))))

(defun svurl (url)
  "Save URL to come back to later, and note its host.
Return :added, or :saved or :used if URL was already in one of those
files, in which case nothing is changed."
  (let ((url (clean-url url)))
    (or (url-status url)
        (progn (add-url :file "saved" :url url)
               (add-host url)
               :added))))

(defun used-url (url)
  "Record that the photo at URL has been downloaded: add URL to `used',
remove it from `saved', and note its host.
Return :added, or :used if it was already in `used'."
  (let* ((url (clean-url url))
         (added (add-url-maybe :file "used" :url url)))
    (remove-url-maybe :file "saved" :url url)
    (add-host url)
    (if added :added :used)))

;;; cl-svurl.lisp ends here
