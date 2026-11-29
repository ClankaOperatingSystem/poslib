;;; pos-index.el --- Find archived files by CID -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Chris Gough

;; Author: Chris Gough
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The index from CID to path, for a scope's archives and those its
;; configurations declare beneath it, found without walking the tree.
;; It is ephemera: kept in the scope's _index/, rebuilt from the sealed
;; archives when it is missing or lacks a CID a ledger enrols, and never
;; itself evidence.  A link no ledger enrols does not rebuild it.
;;
;; - `pos-index-build': rebuild and save a scope's index.
;; - `pos-index-resolve': where the file an ipfs:// link names is.
;; - `pos-index-fetch': a buffer of a file fetched from its keeper.
;; - `pos-index-bytes': the bytes of the file a link names, wherever it is.
;; - `pos-index-keeper-bytes': the bytes of the file a link names, from
;;   a keeper the caller names.
;; - Org follows ipfs: links through it.
;; - `pos-index-file': where a scope keeps its index, relative to the
;;   scope.
;; - `pos-index-follow': visit the archived file an Org ipfs: link
;;   names; PATH is after ipfs:.

;;; Code:

(require 'cl-lib)
(require 'ol)
(require 'pos-bytes)
(require 'pos-cid)
(require 'pos-ledger)
(require 'pos-remote)

;;;; The index

(defconst pos-index-file "_index/cids.json"
  "Where a scope keeps its index, relative to the scope.")

(defun pos-index-build (scope)
  "Rebuild SCOPE's index from its archives, save it, and return it.
An alist of CID and the paths, relative to SCOPE, that have it."
  (let* ((scope (file-name-as-directory (file-truename scope)))
         (table (make-hash-table :test #'equal)))
    (dolist (archive (pos-ledger-declared-roots scope))
      (dolist (pair (if (pos-ledger-kept archive)
                        (pos-ledger-fold-cids archive)
                      (pos-cid-tree archive)))
        (push (file-relative-name
               (expand-file-name (if (equal (car pair) ".") "" (car pair)) archive)
               scope)
              (gethash (cdr pair) table))))
    (let (index)
      (maphash (lambda (cid paths)
                 (push (cons cid (vconcat (sort (mapcar #'directory-file-name paths)
                                                #'string<)))
                       index))
               table)
      (setq index (seq-sort-by #'car #'string< index))
      (let ((file (expand-file-name pos-index-file scope)))
        (make-directory (file-name-directory file) t)
        (pos-bytes-write file (pos-bytes-json `((schema . 1) (cids . ,index)))))
      index)))

(defun pos-index--load (scope)
  "Return SCOPE's saved index, or nil if there is none."
  (let ((file (expand-file-name pos-index-file scope)))
    (when (file-exists-p file)
      (mapcar (lambda (pair) (cons (pos-bytes-key (car pair)) (cdr pair)))
              (alist-get 'cids (pos-bytes-parse (pos-bytes-read file)))))))

;;;; Where a link leads

(defun pos-index--parse (uri)
  "Return (CID . PATH) from URI, ipfs://CID or ipfs://CID/PATH.
PATH ends where an Org search begins, at ::, as a sealed item's link
is written (doc/formats.org, \"Links\")."
  (unless (string-match "\\`\\(?:ipfs:\\)?//\\([^/?#:]+\\)\\(?:/\\([^?#]*\\)\\)?" uri)
    (error "Not an ipfs:// link: %s" uri))
  (let ((cid (match-string 1 uri))
        (path (match-string 2 uri)))
    (cons cid (and path (substring path 0 (string-search "::" path))))))

(defun pos-index--lookup (scope index cid path)
  "Return the existing file INDEX gives for CID and PATH in SCOPE, or nil."
  (seq-some (lambda (base)
              (let ((file (expand-file-name (concat base (when path (concat "/" path)))
                                            scope)))
                (and (file-exists-p file) file)))
            (cdr (assoc cid index))))

(cl-defstruct (pos-index--held (:constructor pos-index--held-make) (:copier nil))
  "A file a keeper has.
The keeper's base URL, the CID the ledger enrols the file under, the
file's NAME, and its BYTES once read."
  url cid name bytes)

(defun pos-index--kept (scope index cid path)
  "Return where a keeper has the file INDEX gives for CID and PATH in SCOPE.
A `pos-index--held', its bytes not yet read; or nil if INDEX gives no
file a keeper keeps.  A directory is not a file: the protocol reads
none."
  (let ((archives (and (assoc cid index) (pos-ledger-declared-roots scope))))
    (seq-some
     (lambda (base)
       (let* ((file (expand-file-name (concat base (when path (concat "/" path))) scope))
              (archive (seq-find
                        (lambda (a) (string-prefix-p (file-name-as-directory a) file))
                        archives))
              (url (and archive (pos-ledger-kept archive)))
              (entry (and url (assoc (file-relative-name file archive)
                                     (pos-history-entries (pos-ledger-history archive))))))
         (and entry
              (pos-index--held-make :url url :cid (alist-get 'cid (cdr entry))
                                    :name (file-name-nondirectory file)))))
     (cdr (assoc cid index)))))

(defun pos-index--stale-p (scope index cid)
  "Return non-nil if INDEX, SCOPE's saved one, may lack what it should have.
It does when there is none, or a ledger beneath SCOPE enrols CID and
INDEX does not have it, as when an item was sealed after the index
was built.  A ledger that records no CIDs, a legacy one, cannot say,
and the index is taken to lack it.  Nothing is hashed."
  (or (null index)
      (and (not (assoc cid index))
           (seq-some (lambda (archive)
                       (condition-case nil
                           (rassoc cid (pos-ledger-fold-cids archive))
                         (pos-ledger-refused t)))
                     (pos-ledger-declared-roots scope)))))

(defun pos-index--current (scope cid)
  "Return SCOPE's index, rebuilt first if it may lack CID's file."
  (let ((saved (pos-index--load scope)))
    (if (pos-index--stale-p scope saved cid) (pos-index-build scope) saved)))

(defun pos-index-resolve (scope uri)
  "Return where the file URI names is, from SCOPE's index.
A file on disk, or for a file a keeper keeps, the URL the keeper has it
at.  The index is rebuilt first only if it may lack it, as
`pos-index--stale-p' says."
  (pcase-let* ((scope (file-name-as-directory (file-truename scope)))
               (`(,cid . ,path) (pos-index--parse uri))
               (kept (lambda (index)
                       (pcase (pos-index--kept scope index cid path)
                         ((cl-struct pos-index--held url (cid file-cid))
                          (concat (string-remove-suffix "/" url) "/ipfs/" file-cid))))))
    (let* ((index (pos-index--current scope cid))
           (found (lambda (index)
                    (or (pos-index--lookup scope index cid path) (funcall kept index)))))
      (or (funcall found index)
          ;; The saved index has the CID at a path no longer there.
          (and (assoc cid index) (funcall found (pos-index-build scope)))
          (error "No archived file for %s under %s" uri scope)))))

(defun pos-index--kept-read (scope uri)
  "Return what a keeper has of the file URI names, from SCOPE's index.
A `pos-index--held' with the bytes the keeper answers with; or nil if
no keeper keeps such a file."
  (pcase-let* ((scope (file-name-as-directory (file-truename scope)))
               (`(,cid . ,path) (pos-index--parse uri)))
    (when-let* ((held (pos-index--kept scope (pos-index--current scope cid) cid path)))
      (setf (pos-index--held-bytes held)
            (pos-remote-read (funcall pos-remote-keeper-function (pos-index--held-url held))
                             (pos-index--held-cid held)))
      held)))

(defun pos-index-fetch (scope uri)
  "Return a buffer holding the file URI names, fetched from its keeper.
SCOPE's index says which keeper has it; nil if none does.  The buffer
is read-only, visits no file, and has the coding and the mode the
file's name and bytes give, as visiting the file would."
  (pcase (pos-index--kept-read scope uri)
    ((cl-struct pos-index--held bytes name)
     (let ((buffer (generate-new-buffer name))
           (file (expand-file-name name scope)))
       (with-current-buffer buffer
         ;; The bytes as they are, then decoded as a file of that name is.
         (insert bytes)
         (decode-coding-inserted-region (point-min) (point-max) file)
         (setq buffer-file-coding-system last-coding-system-used)
         (goto-char (point-min))
         (let ((buffer-file-name file))
           (set-auto-mode))
         (set-buffer-modified-p nil)
         (setq buffer-read-only t))
       buffer))))

;;;; Org's ipfs: links

(defun pos-index--scopes (directory)
  "Return the scopes above DIRECTORY that have archives, nearest first.
On disk, beside a scope's configuration directories or in one, or kept
by a keeper and known by their ledgers."
  (let (scopes (dir (file-name-as-directory (expand-file-name directory))))
    (while dir
      (when (and (not (member (file-name-nondirectory (directory-file-name dir))
                              (cons "archives" pos-path-config-directories)))
                 (or (seq-some (lambda (archives)
                                 (file-directory-p (expand-file-name archives dir)))
                               (pos-path-archive-paths))
                     (pos-ledger-kept-here (directory-file-name dir))))
        (push dir scopes))
      (let ((parent (file-name-directory (directory-file-name dir))))
        (setq dir (unless (equal parent dir) parent))))
    (nreverse scopes)))

(defun pos-index-follow (path &optional _)
  "Visit the archived file an Org ipfs: link names; PATH is after ipfs:.
Each scope above the current file is tried, nearest first.  A file a
keeper keeps is fetched from it and shown read-only."
  (let* ((uri (concat "ipfs:" path))
         (scopes (pos-index--scopes default-directory))
         (file (seq-some (lambda (scope)
                           (let ((found (ignore-errors (pos-index-resolve scope uri))))
                             (and found (file-name-absolute-p found) found)))
                         scopes)))
    (cond (file (find-file file))
          ((seq-some (lambda (scope)
                       (when-let* ((buffer (pos-index-fetch scope uri)))
                         (pop-to-buffer-same-window buffer)
                         buffer))
                     scopes))
          (t (condition-case err (pos-index--refuse-missing uri scopes)
               (pos-ledger-refused (user-error "%s" (nth 2 err))))))))

(defun pos-index--refuse-missing (uri scopes)
  "Refuse URI, which none of SCOPES has.
Refuse `declared' when a configuration beneath them declares a
directory not on disk or an archive not there, naming each and the
check that reports it: the file may be there.  Else refuse `absent'."
  (if-let* ((missing (delete-dups (mapcan (lambda (scope)
                                            (copy-sequence
                                             (pos-ledger-declared-missing scope)))
                                          scopes))))
      (pos-ledger-refuse 'declared
                         "No archived file for %s here; declared and not on disk: %s; \
run archive-integrity check"
                         uri (string-join (sort missing #'string<) ", "))
    (pos-ledger-refuse 'absent "No archived file for %s" uri)))

(defun pos-index-bytes (uri &optional directory)
  "Return the bytes of the archived file URI names, a unibyte string.
URI is ipfs://CID or ipfs://CID/PATH.  Each scope above DIRECTORY, by
default the current one, is tried, nearest first.  A file on disk is
read as it lies.  A file a keeper keeps is read from the keeper and
must have the CID its ledger enrols it under, else `entry'.  Refuse
`absent' if URI is no such link or no scope has such a file, and
`declared' if none has it and a configuration declares what is not on
disk; a directory is not a file."
  (unless (string-match-p "\\`ipfs://[^/?#:]" uri)
    (pos-ledger-refuse 'absent "Not an ipfs:// link: %s" uri))
  (let* ((scopes (pos-index--scopes (or directory default-directory)))
         (file (seq-some (lambda (scope)
                           (let ((found (ignore-errors (pos-index-resolve scope uri))))
                             (and found (file-name-absolute-p found)
                                  (file-regular-p found) found)))
                         scopes)))
    (or (and file (pos-bytes-read file))
        (seq-some (lambda (scope)
                    (pcase (pos-index--kept-read scope uri)
                      ((cl-struct pos-index--held bytes (cid file-cid))
                       (unless (equal file-cid (pos-cid-bytes bytes))
                         (pos-ledger-refuse
                          'entry "The keeper's bytes are not those of %s" file-cid))
                       bytes)))
                  scopes)
        (pos-index--refuse-missing uri scopes))))

;;;; A keeper named by the caller

(defun pos-index-keeper-bytes (uri base)
  "Return the bytes of the file URI names, from the keeper at BASE.
For a reader under no scope that enrols URI.  The keeper's ledger is
read from it whole, each event checked against its name and the event
before it, and folded as a ledger on disk is; the file URI names is
found in what it enrols, and the keeper's bytes must have the CID the
ledger enrols the file under, else `entry'.  Refuse `absent' if URI is
no ipfs:// link or the keeper's ledger enrols no such file; a directory
is not a file."
  (unless (string-match-p "\\`ipfs://[^/?#:]" uri)
    (pos-ledger-refuse 'absent "Not an ipfs:// link: %s" uri))
  (pcase-let* ((`(,cid . ,path) (pos-index--parse uri))
               (keeper (funcall pos-remote-keeper-function base))
               (events (alist-get 'events (pos-remote-describe keeper)))
               (folder (make-temp-file "pos-keeper-ledger" t)))
    (unwind-protect
        (progn
          (dotimes (i events)
            (let ((bytes (pos-remote-event keeper (1+ i))))
              (pos-ledger-write-new
               (expand-file-name
                (pos-ledger-event-file-name (1+ i) (pos-ledger-event-cid bytes))
                folder)
               bytes)))
          (let* ((history (if (zerop events)
                              (pos-ledger-refuse 'absent "The keeper at %s keeps nothing" base)
                            (pos-ledger--folder-history folder)))
                 (entries (pos-history-entries history))
                 (file-cid
                  (seq-some
                   (lambda (pair)
                     (when (equal (cdr pair) cid)
                       (let ((entry (assoc (cond ((member path '(nil "")) (car pair))
                                                 ((equal (car pair) ".") path)
                                                 (t (concat (car pair) "/" path)))
                                           entries)))
                         (and entry (alist-get 'cid (cdr entry))))))
                   (pos-ledger-fold entries (pos-history-empty history)))))
            (unless file-cid
              (pos-ledger-refuse 'absent "The keeper at %s has no archived file for %s"
                                 base uri))
            (let ((bytes (pos-remote-read keeper file-cid)))
              (unless (equal file-cid (pos-cid-bytes bytes))
                (pos-ledger-refuse
                 'entry "The keeper's bytes are not those of %s" file-cid))
              bytes)))
      (delete-directory folder t))))

(org-link-set-parameters "ipfs" :follow #'pos-index-follow)

(provide 'pos-index)
;;; pos-index.el ends here
