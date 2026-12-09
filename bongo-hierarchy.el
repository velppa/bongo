;;; bongo-hierarchy.el --- Create symlink hierarchy for Bongo  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pavel Popov

;; Author: Pavel Popov <hotter-plazas-0x@icloud.com>
;; URL: https://github.com/velppa/bongo/blob/master/bongo-hierarchy.el
;; Version: 0.1-pre
;; Package-Requires: ((emacs "29.1") (bongo "1.1"))
;; Keywords: multimedia

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Create a flat symlink hierarchy from tagged music files for use with Bongo.
;; Uses ffprobe to read metadata tags and creates symlinks named in the format
;; Bongo understands: "Artist - Year - Album - Track - Title.ext"
;;
;; Usage:
;;   M-x bongo-create-hierarchy RET /path/to/music RET

;;; Code:

(require 'cl-lib)
(require 'bongo)

(defgroup bongo-hierarchy nil
  "Create symlink hierarchy for Bongo."
  :group 'multimedia)

(defcustom bongo-hierarchy-target-directory "/Volumes/T7/Music/Bongo"
  "Target directory where symlinks will be created."
  :type 'directory
  :group 'bongo-hierarchy)

(defcustom bongo-hierarchy-extensions '("flac" "mp3")
  "Audio file extensions to process."
  :type '(repeat string)
  :group 'bongo-hierarchy)

(defcustom bongo-hierarchy-ffprobe-program "ffprobe"
  "Path to ffprobe executable."
  :type 'string
  :group 'bongo-hierarchy)

(defun bongo-hierarchy--read-tags (file)
  "Read metadata tags from FILE using ffprobe.
Return an alist with keys: artist, album, year, track, title."
  (let ((output (shell-command-to-string
                 (format "%s -v quiet -print_format json -show_entries format_tags %s"
                         (shell-quote-argument bongo-hierarchy-ffprobe-program)
                         (shell-quote-argument file)))))
    (when (and output (not (string-empty-p output)))
      (let* ((json (json-parse-string output :object-type 'alist
                                      :null-object nil))
             (tags (alist-get 'tags (alist-get 'format json))))
        (when tags
          ;; ffprobe returns symbol keys with mixed casing (ARTIST, track, etc.)
          (let ((get (lambda (key)
                       (or (cl-loop for (k . v) in tags
                                    when (string-equal-ignore-case
                                          key (symbol-name k))
                                    return v)
                           ""))))
            (let ((year-raw (funcall get "date")))
              (when (string-empty-p year-raw)
                (setq year-raw (funcall get "TYER")))
              `((artist . ,(string-trim (funcall get "artist")))
                (album  . ,(string-trim (funcall get "album")))
                (year   . ,(string-trim year-raw))
                (track  . ,(string-trim (funcall get "track")))
                (title  . ,(string-trim (funcall get "title")))))))))))

(defun bongo-hierarchy--format-track (track)
  "Format TRACK number as two-digit string."
  (when (and track (not (string-empty-p track)))
    (let ((n (string-to-number (car (split-string track "/")))))
      (when (> n 0)
        (format "%02d" n)))))

(defun bongo-hierarchy--format-year (year)
  "Extract four-digit YEAR from date string."
  (when (and year (not (string-empty-p year)))
    (if (string-match "\\([0-9]\\{4\\}\\)" year)
        (match-string 1 year)
      nil)))

(defun bongo-hierarchy--escape-separator (str)
  "Replace separator in STR with en-dash to avoid Bongo misparsing."
  (replace-regexp-in-string " - " " \u2013 " str))

(defun bongo-hierarchy--build-name (tags extension)
  "Build Bongo-compatible filename from TAGS alist and EXTENSION.
Format: Artist - Year - Album - Track - Title.ext
Omits empty components.  Literal dash separators in values are replaced with en-dash."
  (let* ((artist (bongo-hierarchy--escape-separator (alist-get 'artist tags)))
         (album  (bongo-hierarchy--escape-separator (alist-get 'album tags)))
         (year   (bongo-hierarchy--format-year (alist-get 'year tags)))
         (track  (bongo-hierarchy--format-track (alist-get 'track tags)))
         (title  (bongo-hierarchy--escape-separator (alist-get 'title tags)))
         (parts  (cl-remove-if #'null
                               (list (unless (string-empty-p artist) artist)
                                     year
                                     (unless (string-empty-p album) album)
                                     track
                                     (unless (string-empty-p title) title)))))
    (when parts
      (concat (mapconcat #'identity parts " - ")
              "." extension))))

(defun bongo-hierarchy--sanitize-filename (name)
  "Replace characters not safe for filenames in NAME."
  (replace-regexp-in-string "[/\000]" "_" name))

(defun bongo-hierarchy--collect-files (directory)
  "Recursively collect audio files from DIRECTORY."
  (let ((pattern (regexp-opt bongo-hierarchy-extensions t)))
    (cl-remove-if-not
     (lambda (f) (string-match-p (concat "\\." pattern "\\'") f))
     (directory-files-recursively directory "."))))

;;;###autoload
(defun bongo-create-hierarchy (source-directory)
  "Create Bongo symlink hierarchy from music files in SOURCE-DIRECTORY.
Symlinks are created in `bongo-hierarchy-target-directory'."
  (interactive "DSource music directory: ")
  (let* ((target bongo-hierarchy-target-directory)
         (files (bongo-hierarchy--collect-files source-directory))
         (total (length files))
         (created 0)
         (skipped 0))
    (unless (file-directory-p target)
      (make-directory target t))
    (dolist (file files)
      (let* ((ext (file-name-extension file))
             (tags (bongo-hierarchy--read-tags file))
             (name (when tags (bongo-hierarchy--build-name tags ext))))
        (if (not name)
            (progn
              (message "Skipping (insufficient tags): %s" file)
              (cl-incf skipped))
          (let* ((safe-name (bongo-hierarchy--sanitize-filename name))
                 (link-path (expand-file-name safe-name target)))
            (if (file-exists-p link-path)
                (progn
                  (message "Skipping (exists): %s" safe-name)
                  (cl-incf skipped))
              (make-symbolic-link file link-path)
              (cl-incf created))))))
    (message "Done. %d/%d links created, %d skipped." created total skipped)))

;;;###autoload
(defun bongo-hierarchy-insert (directory)
  "Insert DIRECTORY into the Bongo library with proper album grouping.
Unlike `bongo-insert-directory', this ensures all albums get proper
section headers by joining in two passes: first by album, then by artist."
  (interactive (list (expand-file-name
                      (read-directory-name "Insert directory: "
                                           bongo-hierarchy-target-directory nil t))))
  (with-current-buffer (or (bongo-library-buffer) (current-buffer))
    (let ((bongo-join-inserted-tracks nil))
      (bongo-insert-directory directory))
    ;; Pass 1: join tracks into album sections.
    (goto-char (point-min))
    (bongo-ignore-movement-errors
      (bongo-snap-to-object-line)
      (while (not (eobp))
        (let ((fields (bongo-potential-external-fields-at-point)))
          (if (memq 'album fields)
              (bongo-join 'skip)
            (or (bongo-next-object-line 'no-error)
                (goto-char (point-max)))))))
    ;; Pass 2: join album sections into artist sections.
    (goto-char (point-min))
    (bongo-ignore-movement-errors
      (bongo-snap-to-object-line)
      (while (not (eobp))
        (let ((fields (bongo-potential-external-fields-at-point)))
          (if (memq 'artist fields)
              (bongo-join 'skip)
            (or (bongo-next-object-line 'no-error)
                (goto-char (point-max)))))))))


(provide 'bongo-hierarchy)
;;; bongo-hierarchy.el ends here
