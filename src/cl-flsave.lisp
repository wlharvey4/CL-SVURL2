;;; cl-flsave.lisp
;;; Time-stamp: <2023-04-13 01:15:23 minilolh>

;;; Commentary:
;;; The code here deals with saving certain files in a directory into
;;; a tar file as sequenced files.  There is one exported procedures:
;;; - flsave &key :dir :type :v => executes dedup, rename, tar, delete
;;; functions in order.  The :v option will show output; otherwise
;;; there is a single line output showing how many bytes were written.

;;; Code:

(in-package :cl-svurl)

(defun files-with-type (&key (dir *downloads*) (type *jpg*) (name nil) (name-only nil))
  "Return a list of pathnames or namestrings with the given type
from a directory.
If :name is nil (the default) return pathnames; if t, return namestrings.
If :name-only is nil, return absolute namestrings; if t, return file-name only."
  (let ((files (uiop:directory-files dir type))
	(func (cond
		((when (and name name-only) #'file-namestring))
		((when name #'namestring))
		((when name-only #'pathname-name))
		(t #'identity))))
    (mapcar func files)))

(defun init-txt-tar ()
  "Create the txt tar file, holding empty `saved', `used' and `hosts'
files, unless it already exists."
  (unless (uiop:file-exists-p *txt-tarfile*)
    (uiop:run-program (list* "touch" *txt-files-names-u*))
    (update-txt-tar)))

(defun init-tar ()
  "Create whichever of the two tar files does not exist yet: the txt tar
file, and the one for the files themselves."
  (init-txt-tar)
  (unless (uiop:file-exists-p *tarfile*)
    (uiop:run-program (list "touch" *tarfile-name*))))

(defun update-txt-tar ()
  "Save the txt files from the temporary directory into the txt tar file,
then delete them from the temporary directory."
  (uiop:run-program (list* "tar" "-cf" *temp-txt-tarfile-name*
                           "-C" *u-name*
                           *txt-files-names*))
  (uiop:rename-file-overwriting-target *temp-txt-tarfile-name*
                                       *txt-tarfile-name*)
  (mapc #'uiop:delete-file-if-exists *txt-files-names-u*))

(defun tar-list ()
  "Return a list of the names in the tar file.  Signal an error if the
tar file cannot be read, so that numbering never restarts by mistake."
  (if (zerop (trivial-file-size:file-size-in-octets *tarfile*))
      nil
      (uiop:run-program (list "tar" "-tf" *tarfile-name*) :output :lines)))

(defun next-num ()
  "Determine the next number to use: one more than the highest file number
in the tar file, or 0 if it holds none.  Create the tar files if needed."
  (init-tar)
  (loop for name in (tar-list)
        for num = (parse-integer name :junk-allowed t)
        when num maximize (1+ num) into next
        finally (return (or next 0))))

(defun dedup-files (&key (dir *downloads*) (type *jpg*) (v nil))
  "Remove duplicate files from a directory using lolh-utils:filesz."
  (if v (format t "~2&Deduping ~A.~%" dir))
  (let* ((files (files-with-type :dir dir :type type))
	 (dedup (lolh.utils:filesz-load-and-dedup files)))
    (when (> (length files)
	     (length dedup))
      (loop for f in (nset-difference files dedup :test #'eql)
	    do (delete-file f)
	       (if v (format t "~A deleted...~%" f))))
    (if v (format t "~&Dir ~A has been deduped." dir))))

(defun rename-file-safely (file newfile)
  "Rename FILE to NEWFILE, but never over an existing file."
  (when (uiop:file-exists-p newfile)
    (error "Not renaming ~A: ~A already exists." file newfile))
  (rename-file file newfile)
  newfile)

(defun rename-files (&key (dir *downloads*) (type *jpg*) (v nil))
  "Rename the files in the given directory as numbered files.
Return the list of new pathnames.
The files are first given temporary names, because a file waiting to be
renamed may already have a number that another file is about to get."
  (if v (format t "~2&Renaming files in ~A." dir))
  (let* ((files (files-with-type :dir dir :type type))
         (ext (string-left-trim "*." type))
         (stamp (get-universal-time))
         (first-num (if files (next-num) 0))
         (temps (loop for file in files
                      for n upfrom 0
                      collect (rename-file-safely
                               file
                               (uiop:merge-pathnames*
                                (format nil "flsave-~D-~6,'0D.~A" stamp n ext)
                                dir))))
         (newfiles (loop for temp in temps
                         for file in files
                         for c upfrom first-num
                         for newfile = (uiop:merge-pathnames*
                                        (format nil "~6,'0D.~A" c ext) dir)
                         collect (rename-file-safely temp newfile)
                         do (if v (format t "~&Renamed ~A to ~A~%" file newfile)))))
    (if v (format t "~&Dir ~A has been renamed." dir))
    newfiles))

(defun tar-files (files &key (dir *downloads*) (v nil))
  "Save FILES, which are all in DIR, into the tar file, and check that the
tar file lists every one of them."
  (if v (format t "~2&Tarring files in ~A.~%" dir))
  (let ((names (mapcar #'file-namestring files)))
    (uiop:run-program (list* "tar" (if v "-vrf" "-rf") *tarfile-name*
                             "--totals"
                             "-C" (uiop:native-namestring dir)
                             names)
                      :error-output t)
    (let ((missing (set-difference names (tar-list) :test #'string=)))
      (when missing
        (error "Not in ~A after saving: ~{~A~^, ~}" *tarfile-name* missing))))
  (if v (format t "~&Dir ~A has been tarred." dir)))

(defun delete-files (files &key (v nil))
  "Delete FILES, and only those, once they are in the tar file."
  (dolist (file files)
    (delete-file file)
    (if v (format t "~&~A deleted.~%" file))))

(defun flsave (&key (dir *downloads*) (type *jpg*) (v nil))
  "Execute the four procedures to process the files in the directory:
- dedup
- rename
- tar
- delete
If any of them fails, the later ones do not run, so a file is deleted
only after it has been saved.  Return the number of files saved."
  (let ((dir (uiop:ensure-directory-pathname dir)))
    (if v (format t "~&Saving files in ~A." dir))
    (dedup-files :dir dir :type type :v v)
    (let ((files (rename-files :dir dir :type type :v v)))
      (cond (files
             (tar-files files :dir dir :v v)
             (delete-files files :v v))
            (t (format t "~&No ~A files in ~A.~%" type dir)))
      (length files))))

;;; cl-flsave.lisp ends here
